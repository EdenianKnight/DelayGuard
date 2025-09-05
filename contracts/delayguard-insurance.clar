;; delayguard-insurance.clar
;; A comprehensive parametric insurance contract for flight delays with enhanced security and features.

;; --- Constants and Errors ---
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_NOT_ORACLE (err u101))
(define-constant ERR_POLICY_NOT_FOUND (err u102))
(define-constant ERR_POLICY_NOT_DELAYED (err u103))
(define-constant ERR_ALREADY_PAID (err u104))
(define-constant ERR_POLICY_EXPIRED (err u105))
(define-constant ERR_INVALID_FLIGHT_ID (err u106))
(define-constant ERR_INSUFFICIENT_FUNDS (err u107))
(define-constant ERR_POLICY_NOT_ACTIVE (err u108))
(define-constant ERR_INVALID_DELAY_TIME (err u109))
(define-constant ERR_ORACLE_ALREADY_EXISTS (err u110))
(define-constant ERR_ORACLE_NOT_FOUND (err u111))
(define-constant ERR_INVALID_PREMIUM (err u112))
(define-constant ERR_CONTRACT_PAUSED (err u113))

;; Premium and payout amounts (in microSTX)
(define-constant PREMIUM_AMOUNT u5000000) ;; 5 STX
(define-constant PAYOUT_AMOUNT u25000000) ;; 25 STX
(define-constant MIN_DELAY_MINUTES u30) ;; Minimum delay for payout eligibility

;; Policy status constants
(define-constant STATUS_ACTIVE u0)
(define-constant STATUS_DELAYED u1)
(define-constant STATUS_PAID u2)
(define-constant STATUS_EXPIRED u3)
(define-constant STATUS_CANCELLED u4)

;; Time constants (in blocks, assuming ~10 minutes per block)
(define-constant POLICY_VALIDITY_BLOCKS u8640) ;; ~60 days
(define-constant CLAIM_WINDOW_BLOCKS u1440) ;; ~10 days after delay report

;; --- Data Variables ---
(define-data-var last-policy-id uint u0)
(define-data-var contract-paused bool false)
(define-data-var total-premium-collected uint u0)
(define-data-var total-payouts-made uint u0)
(define-data-var oracle-count uint u0)

;; --- Data Maps ---
(define-map policies uint {
  flight-id: (string-ascii 20),
  passenger: principal,
  status: uint,
  purchase-block: uint,
  delay-reported-block: (optional uint),
  delay-minutes: (optional uint),
  premium-paid: uint,
  payout-amount: uint
})

(define-map authorized-oracles principal bool)

(define-map flight-policies (string-ascii 20) (list 100 uint))

(define-map policy-claims uint {
  claimed: bool,
  claim-block: (optional uint),
  claim-amount: uint
})

(define-map passenger-policies principal (list 50 uint))

;; --- Authorization Functions ---

;; @desc Add a new oracle (only contract owner can call this)
;; @param oracle: The principal to authorize as an oracle
(define-public (add-oracle (oracle principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (asserts! (is-none (map-get? authorized-oracles oracle)) ERR_ORACLE_ALREADY_EXISTS)
    (map-set authorized-oracles oracle true)
    (var-set oracle-count (+ (var-get oracle-count) u1))
    (ok true)
  )
)

;; @desc Remove an oracle (only contract owner can call this)
;; @param oracle: The principal to remove from oracle authorization
(define-public (remove-oracle (oracle principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (asserts! (is-some (map-get? authorized-oracles oracle)) ERR_ORACLE_NOT_FOUND)
    (map-delete authorized-oracles oracle)
    (var-set oracle-count (- (var-get oracle-count) u1))
    (ok true)
  )
)

;; @desc Pause/unpause the contract (emergency function)
;; @param paused: Boolean to set pause state
(define-public (set-contract-paused (paused bool))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (var-set contract-paused paused)
    (ok paused)
  )
)

;; --- Core Functions ---

;; @desc A passenger purchases insurance for a flight
;; @param flight-id: The ID of the flight to insure (validated format)
(define-public (purchase-policy (flight-id (string-ascii 20)))
  (let (
    (policy-id (+ u1 (var-get last-policy-id)))
    (current-block block-height)
    (validated-flight-id (validate-flight-id flight-id))
    (existing-policies (default-to (list) (map-get? flight-policies flight-id)))
    (passenger-policy-list (default-to (list) (map-get? passenger-policies tx-sender)))
  )
    (asserts! (not (var-get contract-paused)) ERR_CONTRACT_PAUSED)
    (asserts! validated-flight-id ERR_INVALID_FLIGHT_ID)
    
    ;; Transfer premium from passenger to contract
    (try! (stx-transfer? PREMIUM_AMOUNT tx-sender (as-contract tx-sender)))
    
    ;; Create new policy
    (map-set policies policy-id {
      flight-id: flight-id,
      passenger: tx-sender,
      status: STATUS_ACTIVE,
      purchase-block: current-block,
      delay-reported-block: none,
      delay-minutes: none,
      premium-paid: PREMIUM_AMOUNT,
      payout-amount: PAYOUT_AMOUNT
    })
    
    ;; Initialize claim record
    (map-set policy-claims policy-id {
      claimed: false,
      claim-block: none,
      claim-amount: u0
    })
    
    ;; Update tracking maps
    (map-set flight-policies flight-id (unwrap! (as-max-len? (append existing-policies policy-id) u100) ERR_INSUFFICIENT_FUNDS))
    (map-set passenger-policies tx-sender (unwrap! (as-max-len? (append passenger-policy-list policy-id) u50) ERR_INSUFFICIENT_FUNDS))
    
    ;; Update counters
    (var-set last-policy-id policy-id)
    (var-set total-premium-collected (+ (var-get total-premium-collected) PREMIUM_AMOUNT))
    
    (ok policy-id)
  )
)

;; @desc Oracle reports that a flight has been delayed
;; @param policy-id: The ID of the policy to update
;; @param delay-minutes: Number of minutes the flight was delayed
(define-public (report-delay (policy-id uint) (delay-minutes uint))
  (let (
    (policy (unwrap! (map-get? policies policy-id) ERR_POLICY_NOT_FOUND))
    (current-block block-height)
  )
    (asserts! (not (var-get contract-paused)) ERR_CONTRACT_PAUSED)
    (asserts! (default-to false (map-get? authorized-oracles tx-sender)) ERR_NOT_ORACLE)
    (asserts! (is-eq (get status policy) STATUS_ACTIVE) ERR_POLICY_NOT_ACTIVE)
    (asserts! (>= delay-minutes MIN_DELAY_MINUTES) ERR_INVALID_DELAY_TIME)
    (asserts! (< (get purchase-block policy) (+ current-block POLICY_VALIDITY_BLOCKS)) ERR_POLICY_EXPIRED)
    
    ;; Update policy with delay information
    (map-set policies policy-id (merge policy { 
      status: STATUS_DELAYED,
      delay-reported-block: (some current-block),
      delay-minutes: (some delay-minutes)
    }))
    
    (ok true)
  )
)

;; @desc A passenger claims their payout for a delayed flight
;; @param policy-id: The ID of the policy to claim
(define-public (claim-payout (policy-id uint))
  (let (
    (policy (unwrap! (map-get? policies policy-id) ERR_POLICY_NOT_FOUND))
    (claim-record (unwrap! (map-get? policy-claims policy-id) ERR_POLICY_NOT_FOUND))
    (current-block block-height)
    (delay-block (unwrap! (get delay-reported-block policy) ERR_POLICY_NOT_DELAYED))
    (payout-amount (get payout-amount policy))
  )
    (asserts! (not (var-get contract-paused)) ERR_CONTRACT_PAUSED)
    (asserts! (is-eq (get passenger policy) tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get status policy) STATUS_DELAYED) ERR_POLICY_NOT_DELAYED)
    (asserts! (not (get claimed claim-record)) ERR_ALREADY_PAID)
    (asserts! (<= current-block (+ delay-block CLAIM_WINDOW_BLOCKS)) ERR_POLICY_EXPIRED)
    
    ;; Transfer payout to passenger
    (try! (as-contract (stx-transfer? payout-amount tx-sender (get passenger policy))))
    
    ;; Update policy and claim records
    (map-set policies policy-id (merge policy { status: STATUS_PAID }))
    (map-set policy-claims policy-id (merge claim-record { 
      claimed: true,
      claim-block: (some current-block),
      claim-amount: payout-amount
    }))
    
    ;; Update total payouts
    (var-set total-payouts-made (+ (var-get total-payouts-made) payout-amount))
    
    (ok payout-amount)
  )
)

;; @desc Cancel a policy before any delay is reported (partial refund)
;; @param policy-id: The ID of the policy to cancel
(define-public (cancel-policy (policy-id uint))
  (let (
    (policy (unwrap! (map-get? policies policy-id) ERR_POLICY_NOT_FOUND))
    (refund-amount (/ PREMIUM_AMOUNT u2)) ;; 50% refund
  )
    (asserts! (not (var-get contract-paused)) ERR_CONTRACT_PAUSED)
    (asserts! (is-eq (get passenger policy) tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get status policy) STATUS_ACTIVE) ERR_POLICY_NOT_ACTIVE)
    
    ;; Transfer partial refund
    (try! (as-contract (stx-transfer? refund-amount tx-sender (get passenger policy))))
    
    ;; Update policy status
    (map-set policies policy-id (merge policy { status: STATUS_CANCELLED }))
    
    (ok refund-amount)
  )
)

;; --- Administrative Functions ---

;; @desc Withdraw contract balance (only owner, for operational costs)
;; @param amount: Amount to withdraw
;; @param recipient: Where to send the funds
(define-public (withdraw-funds (amount uint) (recipient principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (try! (as-contract (stx-transfer? amount tx-sender recipient)))
    (ok amount)
  )
)

;; @desc Mark expired policies (cleanup function)
;; @param policy-id: The policy to mark as expired
(define-public (mark-policy-expired (policy-id uint))
  (let (
    (policy (unwrap! (map-get? policies policy-id) ERR_POLICY_NOT_FOUND))
    (current-block block-height)
  )
    (asserts! (default-to false (map-get? authorized-oracles tx-sender)) ERR_NOT_ORACLE)
    (asserts! (>= current-block (+ (get purchase-block policy) POLICY_VALIDITY_BLOCKS)) ERR_POLICY_NOT_EXPIRED)
    (asserts! (is-eq (get status policy) STATUS_ACTIVE) ERR_POLICY_NOT_ACTIVE)
    
    (map-set policies policy-id (merge policy { status: STATUS_EXPIRED }))
    (ok true)
  )
)

;; --- Read-Only Functions ---

;; @desc Get detailed policy information
;; @param policy-id: The policy ID to query
(define-read-only (get-policy-details (policy-id uint))
  (map-get? policies policy-id)
)

;; @desc Get claim information for a policy
;; @param policy-id: The policy ID to query
(define-read-only (get-claim-details (policy-id uint))
  (map-get? policy-claims policy-id)
)

;; @desc Get all policies for a specific flight
;; @param flight-id: The flight ID to query
(define-read-only (get-flight-policies (flight-id (string-ascii 20)))
  (map-get? flight-policies flight-id)
)

;; @desc Get all policies for a passenger
;; @param passenger: The passenger principal to query
(define-read-only (get-passenger-policies (passenger principal))
  (map-get? passenger-policies passenger)
)

;; @desc Check if a principal is an authorized oracle
;; @param oracle: The principal to check
(define-read-only (is-authorized-oracle (oracle principal))
  (default-to false (map-get? authorized-oracles oracle))
)

;; @desc Get contract statistics
(define-read-only (get-contract-stats)
  {
    total-policies: (var-get last-policy-id),
    total-premium-collected: (var-get total-premium-collected),
    total-payouts-made: (var-get total-payouts-made),
    active-oracles: (var-get oracle-count),
    contract-paused: (var-get contract-paused),
    contract-balance: (stx-get-balance (as-contract tx-sender))
  }
)

;; @desc Get current contract configuration
(define-read-only (get-contract-config)
  {
    premium-amount: PREMIUM_AMOUNT,
    payout-amount: PAYOUT_AMOUNT,
    min-delay-minutes: MIN_DELAY_MINUTES,
    policy-validity-blocks: POLICY_VALIDITY_BLOCKS,
    claim-window-blocks: CLAIM_WINDOW_BLOCKS
  }
)

;; --- Private Helper Functions ---

;; @desc Validate flight ID format (basic validation)
;; @param flight-id: Flight ID to validate
(define-private (validate-flight-id (flight-id (string-ascii 20)))
  (let ((flight-id-len (len flight-id)))
    (and 
      (>= flight-id-len u3) ;; Minimum length
      (<= flight-id-len u20) ;; Maximum length
    )
  )
)

;; @desc Check if policy is eligible for payout
;; @param policy-id: Policy ID to check
(define-read-only (is-policy-eligible-for-payout (policy-id uint))
  (match (map-get? policies policy-id)
    policy (and 
      (is-eq (get status policy) STATUS_DELAYED)
      (match (get delay-reported-block policy)
        delay-block (<= block-height (+ delay-block CLAIM_WINDOW_BLOCKS))
        false
      )
    )
    false
  )
)

;; --- Initialization ---
;; The contract owner is automatically set as the first oracle
(map-set authorized-oracles CONTRACT_OWNER true)
(var-set oracle-count u1)