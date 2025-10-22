;; FluxBuild Protocol - Decentralized Data Infrastructure

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-insufficient-stake (err u103))
(define-constant err-unauthorized (err u104))
(define-constant err-invalid-params (err u105))

;; Minimum stake required for data providers (1000 tokens)
(define-constant min-stake-amount u1000000000)

;; Data Variables
(define-data-var next-provider-id uint u1)
(define-data-var next-transformation-id uint u1)
(define-data-var protocol-fee-percentage uint u250) ;; 2.5% in basis points

;; Data Provider Registry
(define-map data-providers
    uint
    {
        owner: principal,
        stake-amount: uint,
        accuracy-score: uint,
        total-requests: uint,
        active: bool
    }
)

(define-map provider-by-address principal uint)

;; Data Transformation Registry
(define-map transformations
    uint
    {
        creator: principal,
        name: (string-ascii 64),
        price-per-call: uint,
        total-calls: uint,
        active: bool
    }
)

;; Data Request Tracking
(define-map data-requests
    uint
    {
        requester: principal,
        provider-id: uint,
        transformation-id: uint,
        amount-paid: uint,
        timestamp: uint,
        completed: bool
    }
)

(define-data-var next-request-id uint u1)

;; Provider Staking
(define-map provider-stakes
    principal
    uint
)

;; Read-only functions

(define-read-only (get-provider (provider-id uint))
    (map-get? data-providers provider-id)
)

(define-read-only (get-provider-by-address (address principal))
    (match (map-get? provider-by-address address)
        provider-id (map-get? data-providers provider-id)
        none
    )
)

(define-read-only (get-transformation (transformation-id uint))
    (map-get? transformations transformation-id)
)

(define-read-only (get-data-request (request-id uint))
    (map-get? data-requests request-id)
)

(define-read-only (get-provider-stake (address principal))
    (default-to u0 (map-get? provider-stakes address))
)

(define-read-only (get-protocol-fee-percentage)
    (ok (var-get protocol-fee-percentage))
)

(define-read-only (calculate-fee (amount uint))
    (ok (/ (* amount (var-get protocol-fee-percentage)) u10000))
)

;; Public functions

;; Register as a data provider with stake
(define-public (register-provider (stake-amount uint))
    (let
        (
            (provider-id (var-get next-provider-id))
            (sender tx-sender)
        )
        (asserts! (>= stake-amount min-stake-amount) err-insufficient-stake)
        (asserts! (is-none (map-get? provider-by-address sender)) err-already-exists)
        
        ;; Store provider information
        (map-set data-providers provider-id {
            owner: sender,
            stake-amount: stake-amount,
            accuracy-score: u100,
            total-requests: u0,
            active: true
        })
        
        (map-set provider-by-address sender provider-id)
        (map-set provider-stakes sender stake-amount)
        
        ;; Increment provider ID
        (var-set next-provider-id (+ provider-id u1))
        
        (ok provider-id)
    )
)

;; Register a data transformation
(define-public (register-transformation (name (string-ascii 64)) (price-per-call uint))
    (let
        (
            (transformation-id (var-get next-transformation-id))
            (sender tx-sender)
        )
        (asserts! (> price-per-call u0) err-invalid-params)
        
        (map-set transformations transformation-id {
            creator: sender,
            name: name,
            price-per-call: price-per-call,
            total-calls: u0,
            active: true
        })
        
        (var-set next-transformation-id (+ transformation-id u1))
        
        (ok transformation-id)
    )
)

;; Request data processing
(define-public (request-data (provider-id uint) (transformation-id uint) (payment uint))
    (let
        (
            (request-id (var-get next-request-id))
            (sender tx-sender)
            (provider-info (unwrap! (map-get? data-providers provider-id) err-not-found))
            (transformation-info (unwrap! (map-get? transformations transformation-id) err-not-found))
            (protocol-fee (unwrap! (calculate-fee payment) err-invalid-params))
        )
        (asserts! (get active provider-info) err-not-found)
        (asserts! (get active transformation-info) err-not-found)
        (asserts! (>= payment (get price-per-call transformation-info)) err-invalid-params)
        
        ;; Record the request
        (map-set data-requests request-id {
            requester: sender,
            provider-id: provider-id,
            transformation-id: transformation-id,
            amount-paid: payment,
            timestamp: block-height,
            completed: false
        })
        
        ;; Update transformation call count
        (map-set transformations transformation-id
            (merge transformation-info {
                total-calls: (+ (get total-calls transformation-info) u1)
            })
        )
        
        ;; Update provider request count
        (map-set data-providers provider-id
            (merge provider-info {
                total-requests: (+ (get total-requests provider-info) u1)
            })
        )
        
        (var-set next-request-id (+ request-id u1))
        
        (ok request-id)
    )
)

;; Complete a data request (called by provider)
(define-public (complete-request (request-id uint))
    (let
        (
            (request-info (unwrap! (map-get? data-requests request-id) err-not-found))
            (provider-id (get provider-id request-info))
            (provider-info (unwrap! (map-get? data-providers provider-id) err-not-found))
        )
        (asserts! (is-eq tx-sender (get owner provider-info)) err-unauthorized)
        (asserts! (not (get completed request-info)) err-invalid-params)
        
        ;; Mark request as completed
        (map-set data-requests request-id
            (merge request-info { completed: true })
        )
        
        (ok true)
    )
)

;; Update provider accuracy score (oracle/admin function)
(define-public (update-accuracy-score (provider-id uint) (new-score uint))
    (let
        (
            (provider-info (unwrap! (map-get? data-providers provider-id) err-not-found))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (<= new-score u100) err-invalid-params)
        
        (map-set data-providers provider-id
            (merge provider-info { accuracy-score: new-score })
        )
        
        (ok true)
    )
)

;; Increase provider stake
(define-public (increase-stake (additional-amount uint))
    (let
        (
            (sender tx-sender)
            (provider-id (unwrap! (map-get? provider-by-address sender) err-not-found))
            (provider-info (unwrap! (map-get? data-providers provider-id) err-not-found))
            (current-stake (get stake-amount provider-info))
            (new-stake (+ current-stake additional-amount))
        )
        (map-set data-providers provider-id
            (merge provider-info { stake-amount: new-stake })
        )
        
        (map-set provider-stakes sender new-stake)
        
        (ok new-stake)
    )
)

;; Deactivate provider
(define-public (deactivate-provider)
    (let
        (
            (sender tx-sender)
            (provider-id (unwrap! (map-get? provider-by-address sender) err-not-found))
            (provider-info (unwrap! (map-get? data-providers provider-id) err-not-found))
        )
        (asserts! (is-eq sender (get owner provider-info)) err-unauthorized)
        
        (map-set data-providers provider-id
            (merge provider-info { active: false })
        )
        
        (ok true)
    )
)

;; Deactivate transformation
(define-public (deactivate-transformation (transformation-id uint))
    (let
        (
            (transformation-info (unwrap! (map-get? transformations transformation-id) err-not-found))
        )
        (asserts! (is-eq tx-sender (get creator transformation-info)) err-unauthorized)
        
        (map-set transformations transformation-id
            (merge transformation-info { active: false })
        )
        
        (ok true)
    )
)

;; Update protocol fee (owner only)
(define-public (set-protocol-fee (new-fee uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (<= new-fee u1000) err-invalid-params) ;; Max 10%
        (var-set protocol-fee-percentage new-fee)
        (ok true)
    )
)