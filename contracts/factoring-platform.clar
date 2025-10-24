;; Transportation Factoring Platform
;; A smart contract for managing invoice factoring operations

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-amount (err u104))
(define-constant err-insufficient-funds (err u105))

(define-data-var platform-fee-rate uint u250)

(define-map invoices
    { invoice-id: uint }
    {
        carrier: principal,
        amount: uint,
        advance-rate: uint,
        status: (string-ascii 20),
        funded-amount: uint,
        created-at: uint
    }
)

(define-map credit-scores
    { carrier: principal }
    { score: uint, updated-at: uint }
)

(define-map carrier-balances
    { carrier: principal }
    { balance: uint }
)

(define-data-var next-invoice-id uint u1)

(define-read-only (get-invoice (invoice-id uint))
    (map-get? invoices { invoice-id: invoice-id })
)

(define-read-only (get-credit-score (carrier principal))
    (map-get? credit-scores { carrier: carrier })
)

(define-read-only (get-carrier-balance (carrier principal))
    (default-to { balance: u0 } (map-get? carrier-balances { carrier: carrier }))
)

(define-read-only (get-platform-fee-rate)
    (ok (var-get platform-fee-rate))
)

(define-public (submit-invoice (amount uint) (advance-rate uint))
    (let
        (
            (invoice-id (var-get next-invoice-id))
            (carrier tx-sender)
        )
        (asserts! (> amount u0) err-invalid-amount)
        (asserts! (<= advance-rate u9000) err-invalid-amount)
        (map-set invoices
            { invoice-id: invoice-id }
            {
                carrier: carrier,
                amount: amount,
                advance-rate: advance-rate,
                status: "pending",
                funded-amount: u0,
                created-at: burn-block-height
            }
        )
        (var-set next-invoice-id (+ invoice-id u1))
        (ok invoice-id)
    )
)

(define-public (fund-invoice (invoice-id uint))
    (let
        (
            (invoice (unwrap! (map-get? invoices { invoice-id: invoice-id }) err-not-found))
            (advance-amount (/ (* (get amount invoice) (get advance-rate invoice)) u10000))
            (carrier (get carrier invoice))
        )
        (asserts! (is-eq (get status invoice) "pending") err-unauthorized)
        (asserts! (>= (stx-get-balance tx-sender) advance-amount) err-insufficient-funds)
        (try! (stx-transfer? advance-amount tx-sender carrier))
        (map-set invoices
            { invoice-id: invoice-id }
            (merge invoice { status: "funded", funded-amount: advance-amount })
        )
        (ok advance-amount)
    )
)

(define-public (repay-invoice (invoice-id uint))
    (let
        (
            (invoice (unwrap! (map-get? invoices { invoice-id: invoice-id }) err-not-found))
            (repay-amount (get amount invoice))
            (fee (/ (* repay-amount (var-get platform-fee-rate)) u10000))
            (total-repay (+ repay-amount fee))
        )
        (asserts! (is-eq (get carrier invoice) tx-sender) err-unauthorized)
        (asserts! (is-eq (get status invoice) "funded") err-unauthorized)
        (try! (stx-transfer? total-repay tx-sender contract-owner))
        (map-set invoices
            { invoice-id: invoice-id }
            (merge invoice { status: "repaid" })
        )
        (ok total-repay)
    )
)

(define-public (update-credit-score (carrier principal) (score uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (<= score u1000) err-invalid-amount)
        (ok (map-set credit-scores
            { carrier: carrier }
            { score: score, updated-at: burn-block-height }
        ))
    )
)

(define-public (set-platform-fee-rate (new-rate uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (<= new-rate u1000) err-invalid-amount)
        (ok (var-set platform-fee-rate new-rate))
    )
)


;; title: factoring-platform
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

