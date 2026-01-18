;; title: VendorScore
;; version: 1.0.0
;; summary: Marketplace reputation oracle for vendor scoring
;; description: Tracks seller transaction history, dispute resolution, and customer satisfaction with escrow-based score locking

;; ============================================
;; CONSTANTS
;; ============================================

;; Contract owner
(define-constant CONTRACT-OWNER tx-sender)

;; Error codes
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-VENDOR-NOT-FOUND (err u101))
(define-constant ERR-TRANSACTION-NOT-FOUND (err u102))
(define-constant ERR-DISPUTE-NOT-FOUND (err u103))
(define-constant ERR-INVALID-RATING (err u104))
(define-constant ERR-ALREADY-RATED (err u105))
(define-constant ERR-DISPUTE-ALREADY-EXISTS (err u106))
(define-constant ERR-DISPUTE-ALREADY-RESOLVED (err u107))
(define-constant ERR-INSUFFICIENT-ESCROW (err u108))
(define-constant ERR-ESCROW-LOCKED (err u109))
(define-constant ERR-INVALID-STATUS (err u110))
(define-constant ERR-CANNOT-RATE-OWN (err u111))
(define-constant ERR-VENDOR-ALREADY-EXISTS (err u112))
(define-constant ERR-ZERO-AMOUNT (err u113))

;; Transaction status
(define-constant STATUS-PENDING u0)
(define-constant STATUS-COMPLETED u1)
(define-constant STATUS-DISPUTED u2)
(define-constant STATUS-REFUNDED u3)

;; Dispute resolution outcomes
(define-constant RESOLUTION-PENDING u0)
(define-constant RESOLUTION-VENDOR-FAVOR u1)
(define-constant RESOLUTION-BUYER-FAVOR u2)
(define-constant RESOLUTION-SPLIT u3)

;; Score constraints
(define-constant MIN-RATING u1)
(define-constant MAX-RATING u5)
(define-constant SCORE-MULTIPLIER u100) ;; For precision in calculations

;; ============================================
;; DATA VARIABLES
;; ============================================

(define-data-var transaction-nonce uint u0)
(define-data-var dispute-nonce uint u0)
(define-data-var total-vendors uint u0)
(define-data-var arbitrator principal CONTRACT-OWNER)

;; ============================================
;; DATA MAPS
;; ============================================

;; Vendor profile and reputation data
(define-map vendors
    principal
    {
        name: (string-ascii 64),
        registered-at: uint,
        total-transactions: uint,
        successful-transactions: uint,
        total-rating-sum: uint,
        rating-count: uint,
        dispute-count: uint,
        disputes-won: uint,
        escrow-balance: uint,
        score-locked: bool,
        is-active: bool
    }
)

;; Transaction records
(define-map transactions
    uint
    {
        vendor: principal,
        buyer: principal,
        amount: uint,
        status: uint,
        created-at: uint,
        completed-at: uint,
        rating: uint,
        is-rated: bool
    }
)

;; Dispute records
(define-map disputes
    uint
    {
        transaction-id: uint,
        vendor: principal,
        buyer: principal,
        reason: (string-ascii 256),
        vendor-response: (string-ascii 256),
        resolution: uint,
        escrow-amount: uint,
        created-at: uint,
        resolved-at: uint,
        is-resolved: bool
    }
)

;; Track if a buyer has rated a specific transaction
(define-map transaction-ratings
    { transaction-id: uint, rater: principal }
    bool
)

;; Buyer transaction history with vendors
(define-map buyer-vendor-history
    { buyer: principal, vendor: principal }
    { transaction-count: uint, total-spent: uint }
)

;; ============================================
;; PRIVATE FUNCTIONS
;; ============================================

;; Calculate vendor reputation score (0-500 scale, representing 0.00-5.00)
(define-private (calculate-reputation-score (vendor-data {
        name: (string-ascii 64),
        registered-at: uint,
        total-transactions: uint,
        successful-transactions: uint,
        total-rating-sum: uint,
        rating-count: uint,
        dispute-count: uint,
        disputes-won: uint,
        escrow-balance: uint,
        score-locked: bool,
        is-active: bool
    }))
    (let
        (
            (rating-score (if (> (get rating-count vendor-data) u0)
                (/ (* (get total-rating-sum vendor-data) SCORE-MULTIPLIER) (get rating-count vendor-data))
                u0))
            (success-rate (if (> (get total-transactions vendor-data) u0)
                (/ (* (get successful-transactions vendor-data) SCORE-MULTIPLIER) (get total-transactions vendor-data))
                u0))
            (dispute-penalty (if (> (get dispute-count vendor-data) u0)
                (/ (* (- (get dispute-count vendor-data) (get disputes-won vendor-data)) u50) (get dispute-count vendor-data))
                u0))
        )
        ;; Weighted score: 60% rating + 30% success rate + 10% dispute history
        (let
            (
                (weighted-rating (/ (* rating-score u60) u100))
                (weighted-success (/ (* success-rate u30) u100))
                (base-score (+ weighted-rating weighted-success))
            )
            (if (> base-score dispute-penalty)
                (- base-score dispute-penalty)
                u0)
        )
    )
)

;; Get next transaction ID
(define-private (get-next-transaction-id)
    (let ((current-id (var-get transaction-nonce)))
        (var-set transaction-nonce (+ current-id u1))
        current-id
    )
)

;; Get next dispute ID
(define-private (get-next-dispute-id)
    (let ((current-id (var-get dispute-nonce)))
        (var-set dispute-nonce (+ current-id u1))
        current-id
    )
)

;; ============================================
;; PUBLIC FUNCTIONS - VENDOR MANAGEMENT
;; ============================================

;; Register as a new vendor
(define-public (register-vendor (name (string-ascii 64)))
    (let ((vendor tx-sender))
        (asserts! (is-none (map-get? vendors vendor)) ERR-VENDOR-ALREADY-EXISTS)
        (map-set vendors vendor {
            name: name,
            registered-at: stacks-block-height,
            total-transactions: u0,
            successful-transactions: u0,
            total-rating-sum: u0,
            rating-count: u0,
            dispute-count: u0,
            disputes-won: u0,
            escrow-balance: u0,
            score-locked: false,
            is-active: true
        })
        (var-set total-vendors (+ (var-get total-vendors) u1))
        (ok true)
    )
)

;; Deposit escrow to lock score (vendor stakes tokens)
(define-public (deposit-escrow (amount uint))
    (let (
            (vendor tx-sender)
            (vendor-data (unwrap! (map-get? vendors vendor) ERR-VENDOR-NOT-FOUND))
        )
        (asserts! (> amount u0) ERR-ZERO-AMOUNT)
        (try! (stx-transfer? amount vendor (as-contract tx-sender)))
        (map-set vendors vendor (merge vendor-data {
            escrow-balance: (+ (get escrow-balance vendor-data) amount),
            score-locked: true
        }))
        (ok true)
    )
)

;; Withdraw escrow (only if not locked due to active disputes)
(define-public (withdraw-escrow (amount uint))
    (let (
            (vendor tx-sender)
            (vendor-data (unwrap! (map-get? vendors vendor) ERR-VENDOR-NOT-FOUND))
        )
        (asserts! (> amount u0) ERR-ZERO-AMOUNT)
        (asserts! (not (get score-locked vendor-data)) ERR-ESCROW-LOCKED)
        (asserts! (>= (get escrow-balance vendor-data) amount) ERR-INSUFFICIENT-ESCROW)
        (try! (as-contract (stx-transfer? amount tx-sender vendor)))
        (map-set vendors vendor (merge vendor-data {
            escrow-balance: (- (get escrow-balance vendor-data) amount)
        }))
        (ok true)
    )
)

;; Deactivate vendor account
(define-public (deactivate-vendor)
    (let (
            (vendor tx-sender)
            (vendor-data (unwrap! (map-get? vendors vendor) ERR-VENDOR-NOT-FOUND))
        )
        (asserts! (not (get score-locked vendor-data)) ERR-ESCROW-LOCKED)
        (map-set vendors vendor (merge vendor-data { is-active: false }))
        (ok true)
    )
)

;; Reactivate vendor account
(define-public (reactivate-vendor)
    (let (
            (vendor tx-sender)
            (vendor-data (unwrap! (map-get? vendors vendor) ERR-VENDOR-NOT-FOUND))
        )
        (map-set vendors vendor (merge vendor-data { is-active: true }))
        (ok true)
    )
)

;; ============================================
;; PUBLIC FUNCTIONS - TRANSACTIONS
;; ============================================

;; Record a new transaction between buyer and vendor
(define-public (create-transaction (vendor principal) (amount uint))
    (let (
            (buyer tx-sender)
            (transaction-id (get-next-transaction-id))
            (vendor-data (unwrap! (map-get? vendors vendor) ERR-VENDOR-NOT-FOUND))
            (history (default-to { transaction-count: u0, total-spent: u0 }
                (map-get? buyer-vendor-history { buyer: buyer, vendor: vendor })))
        )
        (asserts! (not (is-eq buyer vendor)) ERR-CANNOT-RATE-OWN)
        (asserts! (> amount u0) ERR-ZERO-AMOUNT)
        (asserts! (get is-active vendor-data) ERR-INVALID-STATUS)

        ;; Record transaction
        (map-set transactions transaction-id {
            vendor: vendor,
            buyer: buyer,
            amount: amount,
            status: STATUS-PENDING,
            created-at: stacks-block-height,
            completed-at: u0,
            rating: u0,
            is-rated: false
        })

        ;; Update vendor stats
        (map-set vendors vendor (merge vendor-data {
            total-transactions: (+ (get total-transactions vendor-data) u1)
        }))

        ;; Update buyer-vendor history
        (map-set buyer-vendor-history { buyer: buyer, vendor: vendor } {
            transaction-count: (+ (get transaction-count history) u1),
            total-spent: (+ (get total-spent history) amount)
        })

        (ok transaction-id)
    )
)

;; Complete a transaction (buyer confirms receipt)
(define-public (complete-transaction (transaction-id uint))
    (let (
            (tx-data (unwrap! (map-get? transactions transaction-id) ERR-TRANSACTION-NOT-FOUND))
            (vendor-data (unwrap! (map-get? vendors (get vendor tx-data)) ERR-VENDOR-NOT-FOUND))
        )
        (asserts! (is-eq tx-sender (get buyer tx-data)) ERR-NOT-AUTHORIZED)
        (asserts! (is-eq (get status tx-data) STATUS-PENDING) ERR-INVALID-STATUS)

        ;; Update transaction
        (map-set transactions transaction-id (merge tx-data {
            status: STATUS-COMPLETED,
            completed-at: stacks-block-height
        }))

        ;; Update vendor successful transactions
        (map-set vendors (get vendor tx-data) (merge vendor-data {
            successful-transactions: (+ (get successful-transactions vendor-data) u1)
        }))

        (ok true)
    )
)

;; Rate a completed transaction
(define-public (rate-transaction (transaction-id uint) (rating uint))
    (let (
            (rater tx-sender)
            (tx-data (unwrap! (map-get? transactions transaction-id) ERR-TRANSACTION-NOT-FOUND))
            (vendor-data (unwrap! (map-get? vendors (get vendor tx-data)) ERR-VENDOR-NOT-FOUND))
        )
        (asserts! (is-eq rater (get buyer tx-data)) ERR-NOT-AUTHORIZED)
        (asserts! (is-eq (get status tx-data) STATUS-COMPLETED) ERR-INVALID-STATUS)
        (asserts! (not (get is-rated tx-data)) ERR-ALREADY-RATED)
        (asserts! (and (>= rating MIN-RATING) (<= rating MAX-RATING)) ERR-INVALID-RATING)

        ;; Update transaction with rating
        (map-set transactions transaction-id (merge tx-data {
            rating: rating,
            is-rated: true
        }))

        ;; Update vendor rating stats
        (map-set vendors (get vendor tx-data) (merge vendor-data {
            total-rating-sum: (+ (get total-rating-sum vendor-data) rating),
            rating-count: (+ (get rating-count vendor-data) u1)
        }))

        ;; Mark as rated
        (map-set transaction-ratings { transaction-id: transaction-id, rater: rater } true)

        (ok true)
    )
)

;; ============================================
;; PUBLIC FUNCTIONS - DISPUTE RESOLUTION
;; ============================================

;; Open a dispute for a transaction
(define-public (open-dispute (transaction-id uint) (reason (string-ascii 256)))
    (let (
            (buyer tx-sender)
            (dispute-id (get-next-dispute-id))
            (tx-data (unwrap! (map-get? transactions transaction-id) ERR-TRANSACTION-NOT-FOUND))
            (vendor-data (unwrap! (map-get? vendors (get vendor tx-data)) ERR-VENDOR-NOT-FOUND))
        )
        (asserts! (is-eq buyer (get buyer tx-data)) ERR-NOT-AUTHORIZED)
        (asserts! (or (is-eq (get status tx-data) STATUS-PENDING)
                      (is-eq (get status tx-data) STATUS-COMPLETED)) ERR-INVALID-STATUS)

        ;; Create dispute
        (map-set disputes dispute-id {
            transaction-id: transaction-id,
            vendor: (get vendor tx-data),
            buyer: buyer,
            reason: reason,
            vendor-response: "",
            resolution: RESOLUTION-PENDING,
            escrow-amount: (get amount tx-data),
            created-at: stacks-block-height,
            resolved-at: u0,
            is-resolved: false
        })

        ;; Update transaction status
        (map-set transactions transaction-id (merge tx-data {
            status: STATUS-DISPUTED
        }))

        ;; Lock vendor score and increment dispute count
        (map-set vendors (get vendor tx-data) (merge vendor-data {
            dispute-count: (+ (get dispute-count vendor-data) u1),
            score-locked: true
        }))

        (ok dispute-id)
    )
)

;; Vendor responds to dispute
(define-public (respond-to-dispute (dispute-id uint) (response (string-ascii 256)))
    (let (
            (vendor tx-sender)
            (dispute-data (unwrap! (map-get? disputes dispute-id) ERR-DISPUTE-NOT-FOUND))
        )
        (asserts! (is-eq vendor (get vendor dispute-data)) ERR-NOT-AUTHORIZED)
        (asserts! (not (get is-resolved dispute-data)) ERR-DISPUTE-ALREADY-RESOLVED)

        (map-set disputes dispute-id (merge dispute-data {
            vendor-response: response
        }))

        (ok true)
    )
)

;; Arbitrator resolves dispute
(define-public (resolve-dispute (dispute-id uint) (resolution uint))
    (let (
            (dispute-data (unwrap! (map-get? disputes dispute-id) ERR-DISPUTE-NOT-FOUND))
            (vendor-data (unwrap! (map-get? vendors (get vendor dispute-data)) ERR-VENDOR-NOT-FOUND))
            (tx-data (unwrap! (map-get? transactions (get transaction-id dispute-data)) ERR-TRANSACTION-NOT-FOUND))
        )
        (asserts! (is-eq tx-sender (var-get arbitrator)) ERR-NOT-AUTHORIZED)
        (asserts! (not (get is-resolved dispute-data)) ERR-DISPUTE-ALREADY-RESOLVED)
        (asserts! (or (is-eq resolution RESOLUTION-VENDOR-FAVOR)
                      (is-eq resolution RESOLUTION-BUYER-FAVOR)
                      (is-eq resolution RESOLUTION-SPLIT)) ERR-INVALID-STATUS)

        ;; Update dispute
        (map-set disputes dispute-id (merge dispute-data {
            resolution: resolution,
            resolved-at: stacks-block-height,
            is-resolved: true
        }))

        ;; Update transaction based on resolution
        (if (is-eq resolution RESOLUTION-BUYER-FAVOR)
            (map-set transactions (get transaction-id dispute-data) (merge tx-data {
                status: STATUS-REFUNDED
            }))
            (map-set transactions (get transaction-id dispute-data) (merge tx-data {
                status: STATUS-COMPLETED
            }))
        )

        ;; Update vendor stats based on resolution
        (if (is-eq resolution RESOLUTION-VENDOR-FAVOR)
            (map-set vendors (get vendor dispute-data) (merge vendor-data {
                disputes-won: (+ (get disputes-won vendor-data) u1),
                score-locked: false
            }))
            (map-set vendors (get vendor dispute-data) (merge vendor-data {
                score-locked: false
            }))
        )

        (ok true)
    )
)

;; ============================================
;; PUBLIC FUNCTIONS - ADMIN
;; ============================================

;; Set new arbitrator (only contract owner)
(define-public (set-arbitrator (new-arbitrator principal))
    (begin
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
        (var-set arbitrator new-arbitrator)
        (ok true)
    )
)

;; ============================================
;; READ-ONLY FUNCTIONS
;; ============================================

;; Get vendor profile
(define-read-only (get-vendor (vendor principal))
    (map-get? vendors vendor)
)

;; Get vendor reputation score
(define-read-only (get-vendor-score (vendor principal))
    (match (map-get? vendors vendor)
        vendor-data (ok (calculate-reputation-score vendor-data))
        ERR-VENDOR-NOT-FOUND
    )
)

;; Get vendor average rating (returns rating * 100 for precision)
(define-read-only (get-vendor-average-rating (vendor principal))
    (match (map-get? vendors vendor)
        vendor-data
            (if (> (get rating-count vendor-data) u0)
                (ok (/ (* (get total-rating-sum vendor-data) SCORE-MULTIPLIER) (get rating-count vendor-data)))
                (ok u0))
        ERR-VENDOR-NOT-FOUND
    )
)

;; Get transaction details
(define-read-only (get-transaction (transaction-id uint))
    (map-get? transactions transaction-id)
)

;; Get dispute details
(define-read-only (get-dispute (dispute-id uint))
    (map-get? disputes dispute-id)
)

;; Get buyer-vendor history
(define-read-only (get-buyer-vendor-history (buyer principal) (vendor principal))
    (map-get? buyer-vendor-history { buyer: buyer, vendor: vendor })
)

;; Check if vendor is trustworthy (score above threshold)
(define-read-only (is-vendor-trustworthy (vendor principal) (min-score uint))
    (match (map-get? vendors vendor)
        vendor-data
            (let ((score (calculate-reputation-score vendor-data)))
                (ok (and (get is-active vendor-data) (>= score min-score))))
        ERR-VENDOR-NOT-FOUND
    )
)

;; Get total number of vendors
(define-read-only (get-total-vendors)
    (var-get total-vendors)
)

;; Get total number of transactions
(define-read-only (get-total-transactions)
    (var-get transaction-nonce)
)

;; Get total number of disputes
(define-read-only (get-total-disputes)
    (var-get dispute-nonce)
)

;; Get current arbitrator
(define-read-only (get-arbitrator)
    (var-get arbitrator)
)

;; Check if a transaction has been rated by a specific user
(define-read-only (has-rated-transaction (transaction-id uint) (rater principal))
    (default-to false (map-get? transaction-ratings { transaction-id: transaction-id, rater: rater }))
)

;; Get vendor dispute rate (percentage * 100)
(define-read-only (get-vendor-dispute-rate (vendor principal))
    (match (map-get? vendors vendor)
        vendor-data
            (if (> (get total-transactions vendor-data) u0)
                (ok (/ (* (get dispute-count vendor-data) u10000) (get total-transactions vendor-data)))
                (ok u0))
        ERR-VENDOR-NOT-FOUND
    )
)

;; Get vendor success rate (percentage * 100)
(define-read-only (get-vendor-success-rate (vendor principal))
    (match (map-get? vendors vendor)
        vendor-data
            (if (> (get total-transactions vendor-data) u0)
                (ok (/ (* (get successful-transactions vendor-data) u10000) (get total-transactions vendor-data)))
                (ok u0))
        ERR-VENDOR-NOT-FOUND
    )
)
