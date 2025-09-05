;; delayguard-insurance.clar
;; A parametric insurance contract for flight delays.

;; --- Constants and Errors
(define-constant ORACLE tx-sender)
(define-constant ERR_NOT_ORACLE (err u101))
(define-constant ERR_POLICY_NOT_FOUND (err u102))
(define-constant ERR_POLICY_NOT_DELAYED (err u103))
(define-constant ERR_ALREADY_PAID (err u104))
(define-constant PREMIUM_AMOUNT u5000000) ;; 5 STX
(define-constant PAYOUT_AMOUNT u25000000) ;; 25 STX

(define-constant STATUS_ACTIVE u0)
(define-constant STATUS_DELAYED u1)
(define-constant STATUS_PAID u2)

;; --- Data Storage
(define-data-var last-policy-id uint u0)
(define-map policies uint {
  flight-id: (string-ascii 10),
  passenger: principal,
  status: uint
})

;; --- Public Functions

;; @desc A passenger purchases insurance for a flight.
;; @param flight-id: The ID of the flight to insure.
(define-public (purchase-policy (flight-id (string-ascii 10)))
  (let ((policy-id (+ u1 (var-get last-policy-id))))
    (try! (stx-transfer? PREMIUM_AMOUNT tx-sender (as-contract tx-sender)))
    (map-set policies policy-id {
      flight-id: flight-id,
      passenger: tx-sender,
      status: STATUS_ACTIVE
    })
    (var-set last-policy-id policy-id)
    (ok policy-id)
  )
)

;; @desc The oracle reports that a flight has been delayed, updating the policy status.
;; @param policy-id: The ID of the policy to update.
(define-public (report-delay (policy-id uint))
  (begin
    (asserts! (is-eq tx-sender ORACLE) ERR_NOT_ORACLE)
    (let ((policy (unwrap! (map-get? policies policy-id) ERR_POLICY_NOT_FOUND)))
      (map-set policies policy-id (merge policy { status: STATUS_DELAYED }))
      (ok true)
    )
  )
)

;; @desc A passenger claims their payout for a delayed flight.
;; @param policy-id: The ID of the policy to claim.
(define-public (claim-payout (policy-id uint))
  (let ((policy (unwrap! (map-get? policies policy-id) ERR_POLICY_NOT_FOUND)))
    (asserts! (is-eq (get passenger policy) tx-sender) ERR_NOT_ORACLE) ;; Re-use error for brevity
    (asserts! (is-eq (get status policy) STATUS_DELAYED) ERR_POLICY_NOT_DELAYED)
    (try! (as-contract (stx-transfer? PAYOUT_AMOUNT tx-sender (get passenger policy))))
    (map-set policies policy-id (merge policy { status: STATUS_PAID }))
    (ok true)
  )
)

;; --- Read-Only Functions
(define-read-only (get-policy-details (policy-id uint))
  (map-get? policies policy-id)
)