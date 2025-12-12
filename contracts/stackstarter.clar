
;; Stackstarter version 2 (Clarity 4 Overhaul)
;; Updated by Antigravity
;; Now using timestamps instead of block heights.

;; Constants
(define-constant contract-owner tx-sender)

;; Error constants
(define-constant err-not-owner (err u100))
(define-constant err-campaign-not-found (err u101))
(define-constant err-campaign-inactive (err u102))
(define-constant err-campaign-active (err u103))
(define-constant err-goal-reached (err u104))
(define-constant err-goal-not-reached (err u105))
(define-constant err-already-funded (err u106))
(define-constant err-insufficient-amount (err u107))
(define-constant err-transfer-failed (err u108))
(define-constant err-no-investment (err u109))
(define-constant err-asset-restriction (err u110))

;; Data variables
(define-data-var campaign-nonce uint u0)
(define-data-var total-funded-campaigns uint u0)
(define-data-var global-invested-amount uint u0)

;; Data maps
(define-map campaigns 
    uint 
    {
        name: (buff 64),
        fundraiser: principal,
        goal: uint,
        deadline: uint, ;; Timestamp in seconds
        created-at: uint ;; Timestamp in seconds
    }
)

(define-map campaign-info
    uint
    {
        description: (buff 280),
        link: (buff 150)
    }
)

(define-map campaign-status
    uint
    {
        total-invested: uint,
        investor-count: uint,
        funded: bool,
        target-reached: bool
    }
)

(define-map campaign-tiers
    { campaign-id: uint, tier-id: uint }
    {
        name: (buff 32),
        description: (buff 200),
        cost: uint,
        count: uint
    }
)

(define-map tier-nonce uint uint)

(define-map investments
    { campaign-id: uint, tier-id: uint, investor: principal }
    { amount: uint }
)

;; Read-only functions

(define-read-only (get-campaign (id uint))
    (map-get? campaigns id)
)

(define-read-only (get-campaign-status (id uint))
    (map-get? campaign-status id)
)

(define-read-only (get-active-campaigns (id uint))
    (match (map-get? campaigns id)
        campaign 
        (match (map-get? campaign-status id)
            status
            (and 
                (< stacks-block-time (get deadline campaign))
                (not (get target-reached status))
            )
            false
        )
        false
    )
)

;; Public functions

(define-public (create-campaign (name (buff 64)) (description (buff 280)) (link (buff 150)) (goal uint) (duration-seconds uint))
    (let (
        (id (+ (var-get campaign-nonce) u1))
        (timestamp stacks-block-time)
    )
        (map-set campaigns id {
            name: name,
            fundraiser: tx-sender,
            goal: goal,
            deadline: (+ timestamp duration-seconds),
            created-at: timestamp
        })
        (map-set campaign-info id {
            description: description,
            link: link
        })
        (map-set campaign-status id {
            total-invested: u0,
            investor-count: u0,
            funded: false,
            target-reached: false
        })
        (var-set campaign-nonce id)
        (ok id)
    )
)

(define-public (add-tier (campaign-id uint) (name (buff 32)) (description (buff 200)) (cost uint))
    (let (
        (campaign (unwrap! (map-get? campaigns campaign-id) err-campaign-not-found))
        (current-tier-nonce (default-to u0 (map-get? tier-nonce campaign-id)))
        (new-tier-id (+ current-tier-nonce u1))
    )
        (asserts! (is-eq (get fundraiser campaign) tx-sender) err-not-owner)
        (map-set campaign-tiers { campaign-id: campaign-id, tier-id: new-tier-id } {
            name: name,
            description: description,
            cost: cost,
            count: u0
        })
        (map-set tier-nonce campaign-id new-tier-id)
        (ok new-tier-id)
    )
)

(define-public (invest (campaign-id uint) (tier-id uint) (amount uint))
    (let (
        (campaign (unwrap! (map-get? campaigns campaign-id) err-campaign-not-found))
        (status (unwrap! (map-get? campaign-status campaign-id) err-campaign-not-found))
        (tier (unwrap! (map-get? campaign-tiers { campaign-id: campaign-id, tier-id: tier-id }) err-campaign-not-found))
        (current-investment (default-to { amount: u0 } (map-get? investments { campaign-id: campaign-id, tier-id: tier-id, investor: tx-sender })))
        (total-invested-amount (+ (get total-invested status) amount))
    )
        (asserts! (< stacks-block-time (get deadline campaign)) err-campaign-inactive)
        (asserts! (>= amount (get cost tier)) err-insufficient-amount)
        (asserts! (not (get target-reached status)) err-already-funded)

        (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))

        (map-set investments { campaign-id: campaign-id, tier-id: tier-id, investor: tx-sender }
            { amount: (+ (get amount current-investment) amount) }
        )
        
        (and (is-eq (get amount current-investment) u0)
             (map-set campaign-tiers { campaign-id: campaign-id, tier-id: tier-id }
                (merge tier { count: (+ (get count tier) u1) })
             )
        )
        (if (>= total-invested-amount (get goal campaign))
            (begin 
                (map-set campaign-status campaign-id (merge status {
                    total-invested: total-invested-amount,
                    target-reached: true
                }))
                (ok true)
            )
            (begin
                (map-set campaign-status campaign-id (merge status {
                    total-invested: total-invested-amount
                }))
                (ok false)
            )
        )
    )
)

(define-public (refund (campaign-id uint) (tier-id uint))
    (let (
        (campaign (unwrap! (map-get? campaigns campaign-id) err-campaign-not-found))
        (investment (unwrap! (map-get? investments { campaign-id: campaign-id, tier-id: tier-id, investor: tx-sender }) err-no-investment))
        (status (unwrap! (map-get? campaign-status campaign-id) err-campaign-not-found))
        (investor tx-sender)
    )
        (asserts! (not (get target-reached status)) err-already-funded)
        
        (try! (as-contract (stx-transfer? (get amount investment) tx-sender investor)))

        (map-delete investments { campaign-id: campaign-id, tier-id: tier-id, investor: tx-sender })
        (ok true)
    )
)

(define-public (collect (campaign-id uint))
    (let (
        (campaign (unwrap! (map-get? campaigns campaign-id) err-campaign-not-found))
        (status (unwrap! (map-get? campaign-status campaign-id) err-campaign-not-found))
        (fundraiser (get fundraiser campaign))
    )
        (asserts! (is-eq fundraiser tx-sender) err-not-owner)
        (asserts! (get target-reached status) err-goal-not-reached)
        (asserts! (not (get funded status)) err-already-funded)

        (try! (as-contract (stx-transfer? (get total-invested status) tx-sender fundraiser)))

        (map-set campaign-status campaign-id (merge status { funded: true }))
        (var-set total-funded-campaigns (+ (var-get total-funded-campaigns) u1))
        (ok true)
    )
)
