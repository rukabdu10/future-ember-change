;; FairChain - Fair Trade Verification Smart Contract
;; A blockchain-powered platform for fair trade verification and benefit distribution

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-invalid-amount (err u104))
(define-constant err-insufficient-balance (err u105))

;; Data Variables
(define-data-var platform-fee-percent uint u2) ;; 2% platform fee

;; Data Maps
(define-map products
    { product-id: (string-ascii 64) }
    {
        producer: principal,
        name: (string-ascii 100),
        category: (string-ascii 50),
        impact-score: uint,
        price: uint,
        premium-amount: uint,
        total-sales: uint,
        verified: bool,
        timestamp: uint
    }
)

(define-map producers
    { producer: principal }
    {
        name: (string-ascii 100),
        location: (string-ascii 100),
        total-products: uint,
        total-earnings: uint,
        reputation-score: uint,
        verified: bool
    }
)

(define-map verifications
    { product-id: (string-ascii 64), verifier: principal }
    {
        verification-type: (string-ascii 20),
        verified: bool,
        timestamp: uint,
        notes: (string-ascii 200)
    }
)

(define-map product-transactions
    { transaction-id: (string-ascii 64) }
    {
        product-id: (string-ascii 64),
        buyer: principal,
        producer: principal,
        amount: uint,
        premium-paid: uint,
        timestamp: uint
    }
)

(define-map community-votes
    { product-id: (string-ascii 64), voter: principal }
    {
        vote: bool,
        timestamp: uint
    }
)

(define-map producer-balances
    { producer: principal }
    { balance: uint }
)

;; Read-only functions

(define-read-only (get-product (product-id (string-ascii 64)))
    (map-get? products { product-id: product-id })
)

(define-read-only (get-producer (producer principal))
    (map-get? producers { producer: producer })
)

(define-read-only (get-verification (product-id (string-ascii 64)) (verifier principal))
    (map-get? verifications { product-id: product-id, verifier: verifier })
)

(define-read-only (get-producer-balance (producer principal))
    (default-to { balance: u0 } (map-get? producer-balances { producer: producer }))
)

(define-read-only (get-platform-fee)
    (var-get platform-fee-percent)
)

;; Public functions

;; Register a new producer
(define-public (register-producer (name (string-ascii 100)) (location (string-ascii 100)))
    (let
        (
            (existing-producer (map-get? producers { producer: tx-sender }))
        )
        (asserts! (is-none existing-producer) err-already-exists)
        (ok (map-set producers
            { producer: tx-sender }
            {
                name: name,
                location: location,
                total-products: u0,
                total-earnings: u0,
                reputation-score: u100,
                verified: false
            }
        ))
    )
)

;; Register a new product
(define-public (register-product 
    (product-id (string-ascii 64))
    (name (string-ascii 100))
    (category (string-ascii 50))
    (price uint)
    (premium-amount uint))
    (let
        (
            (producer-data (unwrap! (map-get? producers { producer: tx-sender }) err-not-found))
            (existing-product (map-get? products { product-id: product-id }))
        )
        (asserts! (is-none existing-product) err-already-exists)
        (asserts! (> price u0) err-invalid-amount)
        
        ;; Register product
        (map-set products
            { product-id: product-id }
            {
                producer: tx-sender,
                name: name,
                category: category,
                impact-score: u0,
                price: price,
                premium-amount: premium-amount,
                total-sales: u0,
                verified: false,
                timestamp: block-height
            }
        )
        
        ;; Update producer stats
        (map-set producers
            { producer: tx-sender }
            (merge producer-data { total-products: (+ (get total-products producer-data) u1) })
        )
        
        (ok true)
    )
)

;; Add verification to a product
(define-public (add-verification 
    (product-id (string-ascii 64))
    (verification-type (string-ascii 20))
    (verified bool)
    (notes (string-ascii 200)))
    (let
        (
            (product-data (unwrap! (map-get? products { product-id: product-id }) err-not-found))
        )
        ;; Record verification
        (map-set verifications
            { product-id: product-id, verifier: tx-sender }
            {
                verification-type: verification-type,
                verified: verified,
                timestamp: block-height,
                notes: notes
            }
        )
        
        ;; If verified by auditor, update product status
        (if verified
            (map-set products
                { product-id: product-id }
                (merge product-data { verified: true })
            )
            true
        )
        
        (ok true)
    )
)

;; Update impact score
(define-public (update-impact-score (product-id (string-ascii 64)) (new-score uint))
    (let
        (
            (product-data (unwrap! (map-get? products { product-id: product-id }) err-not-found))
        )
        (asserts! (is-eq tx-sender (get producer product-data)) err-unauthorized)
        (asserts! (<= new-score u1000) err-invalid-amount) ;; Max score of 1000
        
        (ok (map-set products
            { product-id: product-id }
            (merge product-data { impact-score: new-score })
        ))
    )
)

;; Community vote on product
(define-public (vote-product (product-id (string-ascii 64)) (vote bool))
    (let
        (
            (product-data (unwrap! (map-get? products { product-id: product-id }) err-not-found))
        )
        (ok (map-set community-votes
            { product-id: product-id, voter: tx-sender }
            {
                vote: vote,
                timestamp: block-height
            }
        ))
    )
)

;; Process purchase and distribute benefits
(define-public (purchase-product 
    (transaction-id (string-ascii 64))
    (product-id (string-ascii 64))
    (amount uint))
    (let
        (
            (product-data (unwrap! (map-get? products { product-id: product-id }) err-not-found))
            (producer (get producer product-data))
            (producer-data (unwrap! (map-get? producers { producer: producer }) err-not-found))
            (total-amount (* amount (get price product-data)))
            (premium (get premium-amount product-data))
            (platform-fee (/ (* total-amount (var-get platform-fee-percent)) u100))
            (producer-payment (- (+ total-amount premium) platform-fee))
            (current-balance (get balance (get-producer-balance producer)))
        )
        (asserts! (> amount u0) err-invalid-amount)
        
        ;; Record transaction
        (map-set product-transactions
            { transaction-id: transaction-id }
            {
                product-id: product-id,
                buyer: tx-sender,
                producer: producer,
                amount: total-amount,
                premium-paid: premium,
                timestamp: block-height
            }
        )
        
        ;; Update producer balance
        (map-set producer-balances
            { producer: producer }
            { balance: (+ current-balance producer-payment) }
        )
        
        ;; Update product sales
        (map-set products
            { product-id: product-id }
            (merge product-data { total-sales: (+ (get total-sales product-data) amount) })
        )
        
        ;; Update producer earnings
        (map-set producers
            { producer: producer }
            (merge producer-data { total-earnings: (+ (get total-earnings producer-data) producer-payment) })
        )
        
        (ok { payment: producer-payment, platform-fee: platform-fee })
    )
)

;; Producer withdraws earnings
(define-public (withdraw-earnings (amount uint))
    (let
        (
            (current-balance (get balance (get-producer-balance tx-sender)))
        )
        (asserts! (>= current-balance amount) err-insufficient-balance)
        (asserts! (> amount u0) err-invalid-amount)
        
        ;; Update balance
        (map-set producer-balances
            { producer: tx-sender }
            { balance: (- current-balance amount) }
        )
        
        (ok amount)
    )
)

;; Admin functions

(define-public (set-platform-fee (new-fee uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (<= new-fee u10) err-invalid-amount) ;; Max 10% fee
        (ok (var-set platform-fee-percent new-fee))
    )
)

(define-public (verify-producer (producer principal))
    (let
        (
            (producer-data (unwrap! (map-get? producers { producer: producer }) err-not-found))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        (ok (map-set producers
            { producer: producer }
            (merge producer-data { verified: true })
        ))
    )
)