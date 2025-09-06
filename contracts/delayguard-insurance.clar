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
(define-constant ERR_POLICY_CANCELLED (err u114))
(define-constant ERR_CLAIM_WINDOW_CLOSED (err u115))
(define-constant ERR_INVALID_INPUT (err u116))

;; Premium and payout amounts (in microSTX)
(define-constant PREMIUM_AMOUNT u5000000) ;; 5 STX
(define-constant PAYOUT_AMOUNT u25000000) ;; 25 STX
(define-constant MIN_DELAY_MINUTES u30) ;; Minimum delay for payout eligibility
(define-constant MAX_DELAY_MINUTES u1440) ;; Maximum delay (24 hours)
(define-constant PARTIAL_REFUND_RATE u50) ;; 50% refund on cancellation
(define-constant MAX_FLIGHT_ID_LENGTH u20)
(define-constant MIN_FLIGHT_ID_LENGTH u3)

;; Policy status constants
(define-constant STATUS_ACTIVE u0)
(define-constant STATUS_DELAYED u1)
(define-constant STATUS_PAID u2)
(define-constant STATUS_EXPIRED u3)
(define-constant STATUS_CANCELLED u4)

;; --- Data Variables ---
(define-data-var last-policy-id uint u0)
(define-data-var contract-paused bool false)
(define-data-var total-premium-collected uint u0)
(define-data-var total-payouts-made uint u0)
(define-data-var oracle-count uint u0)
(define-data-var contract-reserve uint u0)

;; --- Data Maps ---
(define-map policies uint {
  flight-id: (string-ascii 20),
  passenger: principal,
  status: uint,
  delay-minutes: (optional uint),
  premium-paid: uint,
  payout-amount: uint,
  oracle-reporter: (optional principal)
})

(define-map authorized-oracles principal {
  active: bool,
  reports-count: uint,
  added-by: principal
})

(define-map flight-policies (string-ascii 20) (list 100 uint))

(define-map policy-claims uint {
  claimed: bool,
  claim-amount: uint,
  processed-by: (optional principal)
})

(define-map passenger-policies principal (list 50 uint))

(define-map oracle-reports principal {
  total-reports: uint,
  successful-reports: uint,
  last-report-policy: (optional uint)
})

;; Flight status tracking
(define-map flight-status (string-ascii 20) {
  total-policies: uint,
  delayed-policies: uint,
  paid-policies: uint,
  total-premium: uint,
  total-payouts: uint
})

;; --- Private Helper Functions ---

;; @desc Validate flight ID format with comprehensive checks
;; @param flight-id: Flight ID to validate
(define-private (validate-flight-id (flight-id (string-ascii 20)))
  (let ((flight-id-len (len flight-id)))
    (and 
      (>= flight-id-len MIN_FLIGHT_ID_LENGTH) ;; Minimum length
      (<= flight-id-len MAX_FLIGHT_ID_LENGTH) ;; Maximum length
      (> flight-id-len u0) ;; Not empty
      ;; Additional validation can be added here
    )
  )
)

;; @desc Validate delay minutes input
;; @param delay-minutes: Delay minutes to validate
(define-private (validate-delay-minutes (delay-minutes uint))
  (and 
    (>= delay-minutes MIN_DELAY_MINUTES)
    (<= delay-minutes MAX_DELAY_MINUTES)
    (> delay-minutes u0)
  )
)

;; @desc Validate policy ID
;; @param policy-id: Policy ID to validate
(define-private (validate-policy-id (policy-id uint))
  (and 
    (> policy-id u0)
    (<= policy-id (var-get last-policy-id))
  )
)

;; @desc Safe list append with validation
;; @param existing-list: Current list
;; @param new-item: Item to append
;; @param max-len: Maximum allowed length
(define-private (safe-list-append (existing-list (list 100 uint)) (new-item uint) (max-len uint))
  (let ((current-len (len existing-list)))
    (if (< current-len max-len)
      (some (unwrap-panic (as-max-len? (append existing-list new-item) u100)))
      none
    )
  )
)

;; @desc Safe passenger list append with validation
;; @param existing-list: Current list
;; @param new-item: Item to append
(define-private (safe-passenger-list-append (existing-list (list 50 uint)) (new-item uint))
  (let ((current-len (len existing-list)))
    (if (< current-len u50)
      (some (unwrap-panic (as-max-len? (append existing-list new-item) u50)))
      none
    )
  )
)

;; @desc Create sanitized flight ID after validation
;; @param raw-flight-id: Raw input to sanitize
(define-private (sanitize-flight-id (raw-flight-id (string-ascii 20)))
  (if (validate-flight-id raw-flight-id)
    (some raw-flight-id)
    none
  )
)

;; @desc Create sanitized policy ID after validation
;; @param raw-policy-id: Raw input to sanitize
(define-private (sanitize-policy-id (raw-policy-id uint))
  (if (validate-policy-id raw-policy-id)
    (some raw-policy-id)
    none
  )
)

;; @desc Process a single delay report (used in bulk operations)
;; @param policy-id: Policy ID to process
(define-private (process-single-delay (policy-id uint))
  (match (sanitize-policy-id policy-id)
    clean-id (match (map-get? policies clean-id)
      policy (if (is-eq (get status policy) STATUS_ACTIVE)
        (begin
          (map-set policies clean-id (merge policy { 
            status: STATUS_DELAYED,
            oracle-reporter: (some tx-sender)
          }))
          clean-id
        )
        u0
      )
      u0
    )
    u0
  )
)

;; @desc Expire a single policy (used in bulk operations)
;; @param policy-id: Policy ID to expire
(define-private (expire-single-policy (policy-id uint))
  (match (sanitize-policy-id policy-id)
    clean-id (match (map-get? policies clean-id)
      policy (if (is-eq (get status policy) STATUS_ACTIVE)
        (begin
          (map-set policies clean-id (merge policy { status: STATUS_EXPIRED }))
          clean-id
        )
        u0
      )
      u0
    )
    u0
  )
)

;; @desc Calculate refund amount based on policy terms
;; @param premium: Original premium amount
;; @param rate: Refund rate percentage
(define-private (calculate-refund (premium uint) (rate uint))
  (/ (* premium rate) u100)
)

;; --- Authorization Functions ---

;; @desc Add a new oracle (only contract owner can call this)
;; @param oracle: The principal to authorize as an oracle
(define-public (add-oracle (oracle principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (asserts! (not (var-get contract-paused)) ERR_CONTRACT_PAUSED)
    (asserts! (is-none (map-get? authorized-oracles oracle)) ERR_ORACLE_ALREADY_EXISTS)
    
    (map-set authorized-oracles oracle {
      active: true,
      reports-count: u0,
      added-by: tx-sender
    })
    
    (map-set oracle-reports oracle {
      total-reports: u0,
      successful-reports: u0,
      last-report-policy: none
    })
    
    (var-set oracle-count (+ (var-get oracle-count) u1))
    (ok true)
  )
)

;; @desc Remove an oracle (only contract owner can call this)
;; @param oracle: The principal to remove from oracle authorization
(define-public (remove-oracle (oracle principal))
  (let (
    (oracle-info (unwrap! (map-get? authorized-oracles oracle) ERR_ORACLE_NOT_FOUND))
  )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (asserts! (not (var-get contract-paused)) ERR_CONTRACT_PAUSED)
    
    (map-set authorized-oracles oracle (merge oracle-info { active: false }))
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
;; @param raw-flight-id: The ID of the flight to insure (will be validated)
(define-public (purchase-policy (raw-flight-id (string-ascii 20)))
  (match (sanitize-flight-id raw-flight-id)
    flight-id (begin
      (asserts! (not (var-get contract-paused)) ERR_CONTRACT_PAUSED)
      
      (let (
        (policy-id (+ u1 (var-get last-policy-id)))
        (existing-policies (default-to (list) (map-get? flight-policies flight-id)))
        (passenger-policy-list (default-to (list) (map-get? passenger-policies tx-sender)))
        (current-flight-status (default-to 
          { total-policies: u0, delayed-policies: u0, paid-policies: u0, total-premium: u0, total-payouts: u0 }
          (map-get? flight-status flight-id)
        ))
        (new-flight-policies (safe-list-append existing-policies policy-id u100))
        (new-passenger-policies (safe-passenger-list-append passenger-policy-list policy-id))
      )
        (asserts! (is-some new-flight-policies) ERR_INSUFFICIENT_FUNDS)
        (asserts! (is-some new-passenger-policies) ERR_INSUFFICIENT_FUNDS)
        
        ;; Transfer premium from passenger to contract
        (try! (stx-transfer? PREMIUM_AMOUNT tx-sender (as-contract tx-sender)))
        
        ;; Create new policy
        (map-set policies policy-id {
          flight-id: flight-id,
          passenger: tx-sender,
          status: STATUS_ACTIVE,
          delay-minutes: none,
          premium-paid: PREMIUM_AMOUNT,
          payout-amount: PAYOUT_AMOUNT,
          oracle-reporter: none
        })
        
        ;; Initialize claim record
        (map-set policy-claims policy-id {
          claimed: false,
          claim-amount: u0,
          processed-by: none
        })
        
        ;; Update tracking maps with validated lists
        (map-set flight-policies flight-id (unwrap-panic new-flight-policies))
        (map-set passenger-policies tx-sender (unwrap-panic new-passenger-policies))
        
        ;; Update flight status
        (map-set flight-status flight-id (merge current-flight-status {
          total-policies: (+ (get total-policies current-flight-status) u1),
          total-premium: (+ (get total-premium current-flight-status) PREMIUM_AMOUNT)
        }))
        
        ;; Update global counters
        (var-set last-policy-id policy-id)
        (var-set total-premium-collected (+ (var-get total-premium-collected) PREMIUM_AMOUNT))
        (var-set contract-reserve (+ (var-get contract-reserve) PREMIUM_AMOUNT))
        
        (ok policy-id)
      )
    )
    ERR_INVALID_FLIGHT_ID
  )
)

;; @desc Oracle reports that a flight has been delayed
;; @param raw-policy-id: The ID of the policy to update
;; @param delay-minutes: Number of minutes the flight was delayed
(define-public (report-delay (raw-policy-id uint) (delay-minutes uint))
  (match (sanitize-policy-id raw-policy-id)
    policy-id (begin
      (asserts! (not (var-get contract-paused)) ERR_CONTRACT_PAUSED)
      (asserts! (validate-delay-minutes delay-minutes) ERR_INVALID_DELAY_TIME)
      
      (let (
        (policy (unwrap! (map-get? policies policy-id) ERR_POLICY_NOT_FOUND))
        (oracle-info (unwrap! (map-get? authorized-oracles tx-sender) ERR_NOT_ORACLE))
        (oracle-stats (default-to 
          { total-reports: u0, successful-reports: u0, last-report-policy: none }
          (map-get? oracle-reports tx-sender)
        ))
        (current-flight-status (unwrap! (map-get? flight-status (get flight-id policy)) ERR_POLICY_NOT_FOUND))
      )
        (asserts! (get active oracle-info) ERR_NOT_ORACLE)
        (asserts! (is-eq (get status policy) STATUS_ACTIVE) ERR_POLICY_NOT_ACTIVE)
        
        ;; Update policy with delay information
        (map-set policies policy-id (merge policy { 
          status: STATUS_DELAYED,
          delay-minutes: (some delay-minutes),
          oracle-reporter: (some tx-sender)
        }))
        
        ;; Update oracle statistics
        (map-set authorized-oracles tx-sender (merge oracle-info {
          reports-count: (+ (get reports-count oracle-info) u1)
        }))
        
        (map-set oracle-reports tx-sender (merge oracle-stats {
          total-reports: (+ (get total-reports oracle-stats) u1),
          successful-reports: (+ (get successful-reports oracle-stats) u1),
          last-report-policy: (some policy-id)
        }))
        
        ;; Update flight status
        (map-set flight-status (get flight-id policy) (merge current-flight-status {
          delayed-policies: (+ (get delayed-policies current-flight-status) u1)
        }))
        
        (ok true)
      )
    )
    ERR_INVALID_INPUT
  )
)

;; @desc A passenger claims their payout for a delayed flight
;; @param raw-policy-id: The ID of the policy to claim
(define-public (claim-payout (raw-policy-id uint))
  (match (sanitize-policy-id raw-policy-id)
    policy-id (begin
      (asserts! (not (var-get contract-paused)) ERR_CONTRACT_PAUSED)
      
      (let (
        (policy (unwrap! (map-get? policies policy-id) ERR_POLICY_NOT_FOUND))
        (claim-record (unwrap! (map-get? policy-claims policy-id) ERR_POLICY_NOT_FOUND))
        (payout-amount (get payout-amount policy))
        (current-flight-status (unwrap! (map-get? flight-status (get flight-id policy)) ERR_POLICY_NOT_FOUND))
      )
        (asserts! (is-eq (get passenger policy) tx-sender) ERR_NOT_AUTHORIZED)
        (asserts! (is-eq (get status policy) STATUS_DELAYED) ERR_POLICY_NOT_DELAYED)
        (asserts! (not (get claimed claim-record)) ERR_ALREADY_PAID)
        
        ;; Check contract has sufficient funds
        (asserts! (>= (stx-get-balance (as-contract tx-sender)) payout-amount) ERR_INSUFFICIENT_FUNDS)
        
        ;; Transfer payout to passenger
        (try! (as-contract (stx-transfer? payout-amount tx-sender (get passenger policy))))
        
        ;; Update policy and claim records
        (map-set policies policy-id (merge policy { status: STATUS_PAID }))
        (map-set policy-claims policy-id (merge claim-record { 
          claimed: true,
          claim-amount: payout-amount,
          processed-by: (some tx-sender)
        }))
        
        ;; Update flight status
        (map-set flight-status (get flight-id policy) (merge current-flight-status {
          paid-policies: (+ (get paid-policies current-flight-status) u1),
          total-payouts: (+ (get total-payouts current-flight-status) payout-amount)
        }))
        
        ;; Update global totals
        (var-set total-payouts-made (+ (var-get total-payouts-made) payout-amount))
        (var-set contract-reserve (- (var-get contract-reserve) payout-amount))
        
        (ok payout-amount)
      )
    )
    ERR_INVALID_INPUT
  )
)

;; @desc Cancel a policy before any delay is reported (partial refund)
;; @param raw-policy-id: The ID of the policy to cancel
(define-public (cancel-policy (raw-policy-id uint))
  (match (sanitize-policy-id raw-policy-id)
    policy-id (begin
      (asserts! (not (var-get contract-paused)) ERR_CONTRACT_PAUSED)
      
      (let (
        (policy (unwrap! (map-get? policies policy-id) ERR_POLICY_NOT_FOUND))
        (refund-amount (calculate-refund PREMIUM_AMOUNT PARTIAL_REFUND_RATE))
        (current-flight-status (unwrap! (map-get? flight-status (get flight-id policy)) ERR_POLICY_NOT_FOUND))
      )
        (asserts! (is-eq (get passenger policy) tx-sender) ERR_NOT_AUTHORIZED)
        (asserts! (is-eq (get status policy) STATUS_ACTIVE) ERR_POLICY_NOT_ACTIVE)
        
        ;; Transfer partial refund
        (try! (as-contract (stx-transfer? refund-amount tx-sender (get passenger policy))))
        
        ;; Update policy status
        (map-set policies policy-id (merge policy { status: STATUS_CANCELLED }))
        
        ;; Update flight status
        (map-set flight-status (get flight-id policy) (merge current-flight-status {
          total-policies: (- (get total-policies current-flight-status) u1),
          total-premium: (- (get total-premium current-flight-status) PREMIUM_AMOUNT)
        }))
        
        ;; Update global reserve
        (var-set contract-reserve (- (var-get contract-reserve) refund-amount))
        
        (ok refund-amount)
      )
    )
    ERR_INVALID_INPUT
  )
)

;; @desc Bulk process delayed flights for efficiency
;; @param policy-ids: List of policy IDs to mark as delayed
;; @param delay-minutes: Number of minutes the flights were delayed
(define-public (bulk-report-delays (policy-ids (list 20 uint)) (delay-minutes uint))
  (let (
    (oracle-info (unwrap! (map-get? authorized-oracles tx-sender) ERR_NOT_ORACLE))
  )
    (asserts! (not (var-get contract-paused)) ERR_CONTRACT_PAUSED)
    (asserts! (validate-delay-minutes delay-minutes) ERR_INVALID_DELAY_TIME)
    (asserts! (get active oracle-info) ERR_NOT_ORACLE)
    
    (ok (map process-single-delay policy-ids))
  )
)

;; @desc Expire policies that are no longer valid (admin function)
;; @param policy-ids: List of policy IDs to expire
(define-public (expire-policies (policy-ids (list 50 uint)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (asserts! (not (var-get contract-paused)) ERR_CONTRACT_PAUSED)
    
    (ok (map expire-single-policy policy-ids))
  )
)

;; --- Administrative Functions ---

;; @desc Withdraw contract balance (only owner, for operational costs)
;; @param amount: Amount to withdraw
;; @param recipient: Where to send the funds
(define-public (withdraw-funds (amount uint) (recipient principal))
  (let (
    (contract-balance (stx-get-balance (as-contract tx-sender)))
    (reserve-amount (var-get contract-reserve))
  )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (asserts! (not (var-get contract-paused)) ERR_CONTRACT_PAUSED)
    (asserts! (> amount u0) ERR_INVALID_INPUT)
    (asserts! (<= amount (- contract-balance reserve-amount)) ERR_INSUFFICIENT_FUNDS)
    
    (try! (as-contract (stx-transfer? amount tx-sender recipient)))
    (ok amount)
  )
)

;; @desc Emergency withdraw (only in paused state)
;; @param amount: Amount to withdraw
;; @param recipient: Where to send the funds
(define-public (emergency-withdraw (amount uint) (recipient principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (asserts! (var-get contract-paused) ERR_POLICY_NOT_ACTIVE)
    (asserts! (> amount u0) ERR_INVALID_INPUT)
    
    (try! (as-contract (stx-transfer? amount tx-sender recipient)))
    (ok amount)
  )
)

;; --- Read-Only Functions ---

;; @desc Get detailed policy information
;; @param raw-policy-id: The policy ID to query
(define-read-only (get-policy-details (raw-policy-id uint))
  (match (sanitize-policy-id raw-policy-id)
    policy-id (ok (map-get? policies policy-id))
    (ok none)
  )
)

;; @desc Get claim information for a policy
;; @param raw-policy-id: The policy ID to query
(define-read-only (get-claim-details (raw-policy-id uint))
  (match (sanitize-policy-id raw-policy-id)
    policy-id (ok (map-get? policy-claims policy-id))
    (ok none)
  )
)

;; @desc Get all policies for a specific flight
;; @param raw-flight-id: The flight ID to query
(define-read-only (get-flight-policies (raw-flight-id (string-ascii 20)))
  (match (sanitize-flight-id raw-flight-id)
    flight-id (ok (map-get? flight-policies flight-id))
    (ok none)
  )
)

;; @desc Get flight status and statistics
;; @param raw-flight-id: The flight ID to query
(define-read-only (get-flight-status (raw-flight-id (string-ascii 20)))
  (match (sanitize-flight-id raw-flight-id)
    flight-id (ok (map-get? flight-status flight-id))
    (ok none)
  )
)

;; @desc Get all policies for a passenger
;; @param passenger: The passenger principal to query
(define-read-only (get-passenger-policies (passenger principal))
  (ok (map-get? passenger-policies passenger))
)

;; @desc Check if a principal is an authorized oracle
;; @param oracle: The principal to check
(define-read-only (is-authorized-oracle (oracle principal))
  (match (map-get? authorized-oracles oracle)
    oracle-info (get active oracle-info)
    false
  )
)

;; @desc Get oracle information and statistics
;; @param oracle: The oracle principal to query
(define-read-only (get-oracle-info (oracle principal))
  (ok (map-get? authorized-oracles oracle))
)

;; @desc Get oracle reporting statistics
;; @param oracle: The oracle principal to query
(define-read-only (get-oracle-stats (oracle principal))
  (ok (map-get? oracle-reports oracle))
)

;; @desc Get contract statistics
(define-read-only (get-contract-stats)
  {
    total-policies: (var-get last-policy-id),
    total-premium-collected: (var-get total-premium-collected),
    total-payouts-made: (var-get total-payouts-made),
    active-oracles: (var-get oracle-count),
    contract-paused: (var-get contract-paused),
    contract-balance: (stx-get-balance (as-contract tx-sender)),
    contract-reserve: (var-get contract-reserve),
    available-funds: (- (stx-get-balance (as-contract tx-sender)) (var-get contract-reserve))
  }
)

;; @desc Get current contract configuration
(define-read-only (get-contract-config)
  {
    premium-amount: PREMIUM_AMOUNT,
    payout-amount: PAYOUT_AMOUNT,
    min-delay-minutes: MIN_DELAY_MINUTES,
    max-delay-minutes: MAX_DELAY_MINUTES,
    partial-refund-rate: PARTIAL_REFUND_RATE,
    contract-owner: CONTRACT_OWNER
  }
)

;; @desc Check if policy is eligible for payout
;; @param raw-policy-id: Policy ID to check
(define-read-only (is-policy-eligible-for-payout (raw-policy-id uint))
  (match (sanitize-policy-id raw-policy-id)
    policy-id (match (map-get? policies policy-id)
      policy (ok (and 
        (is-eq (get status policy) STATUS_DELAYED)
        (is-some (get delay-minutes policy))
      ))
      (ok false)
    )
    (ok false)
  )
)

;; @desc Get policies by status (simplified implementation)
;; @param status: Status code to filter by
(define-read-only (get-policies-by-status (status uint))
  (ok status) ;; Simplified implementation - would need iteration in full version
)

;; --- Initialization ---
;; The contract owner is automatically set as the first oracle
(map-set authorized-oracles CONTRACT_OWNER {
  active: true,
  reports-count: u0,
  added-by: CONTRACT_OWNER
})

(map-set oracle-reports CONTRACT_OWNER {
  total-reports: u0,
  successful-reports: u0,
  last-report-policy: none
})

(var-set oracle-count u1)