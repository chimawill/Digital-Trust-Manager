;; Decentralized AI Model Trust Registry
;; A comprehensive smart contract for establishing trust and verification of AI models
;; through a decentralized network of authorized validators, providing transparency,
;; reputation tracking, and quality assurance for AI systems deployed on the blockchain.

;; CONSTANTS AND ERROR DEFINITIONS
;; Contract Configuration
(define-constant initial-contract-deployer tx-sender)
(define-constant default-verification-cost u1000000) ;; 1 STX in microSTX
(define-constant maximum-reputation-score u100)
(define-constant minimum-verification-score u0)

;; Status Constants
(define-constant status-awaiting-assignment "pending")
(define-constant status-verification-active "in-progress") 
(define-constant status-verification-complete "completed")
(define-constant status-verification-declined "rejected")

;; Error Constants - All uppercase with hyphens
(define-constant ERR-UNAUTHORIZED-ACCESS (err u100))
(define-constant ERR-AI-MODEL-NOT-FOUND (err u101))
(define-constant ERR-VERIFICATION-REQUEST-NOT-FOUND (err u102))
(define-constant ERR-INVALID-VERIFICATION-STATUS (err u103))
(define-constant ERR-INSUFFICIENT-PAYMENT-AMOUNT (err u104))
(define-constant ERR-VALIDATOR-NOT-AUTHORIZED (err u105))
(define-constant ERR-AI-MODEL-ALREADY-REGISTERED (err u106))
(define-constant ERR-VERIFICATION-SCORE-OUT-OF-RANGE (err u107))
(define-constant ERR-VALIDATOR-ALREADY-ASSIGNED (err u108))
(define-constant ERR-INVALID-MODEL-PARAMETERS (err u109))
(define-constant ERR-PAYMENT-TRANSFER-FAILED (err u110))

;; STATE VARIABLES
(define-data-var current-registry-administrator principal initial-contract-deployer)
(define-data-var verification-service-fee uint default-verification-cost)
(define-data-var next-available-model-identifier uint u1)
(define-data-var next-available-verification-identifier uint u1)
(define-data-var total-registered-models uint u0)
(define-data-var total-completed-verifications uint u0)

;; DATA STRUCTURES
;; AI Model Registry Structure
(define-map registered-ai-models
  uint
  {
    model-owner-address: principal,
    model-content-hash: (buff 32),
    model-display-name: (string-ascii 64),
    model-technical-description: (string-utf8 256),
    model-version-identifier: (string-ascii 16),
    registration-block-height: uint,
    total-verification-attempts: uint,
    calculated-trust-score: uint,
    last-verification-timestamp: uint,
    is-currently-active: bool
  }
)

;; Verification Request Structure
(define-map verification-request-registry
  uint
  {
    target-model-identifier: uint,
    verification-requester-address: principal,
    assigned-validator-address: (optional principal),
    current-request-status: (string-ascii 16),
    verification-methodology: (string-ascii 32),
    request-submission-timestamp: uint,
    verification-completion-timestamp: (optional uint),
    verification-result-hash: (optional (buff 32)),
    assigned-quality-score: (optional uint),
    verification-cost-paid: uint
  }
)

;; Authorized Validator Registry
(define-map authorized-validation-network principal
  {
    validator-authorization-status: bool,
    validator-joining-timestamp: uint,
    validator-specialization-area: (string-ascii 32)
  }
)

;; Validator Performance Metrics
(define-map validator-performance-metrics
  principal
  {
    total-verifications-completed: uint,
    successful-verifications-count: uint,
    validator-reliability-score: uint,
    average-verification-duration: uint,
    last-verification-activity: uint
  }
)

;; Model-Verification Relationship Mapping
(define-map model-verification-associations
  { model-id: uint, verification-id: uint }
  {
    verification-completed: bool,
    verification-timestamp: uint,
    verification-validator: principal
  }
)

;; Model Owner Statistics
(define-map model-owner-statistics
  principal
  {
    total-models-registered: uint,
    total-verifications-requested: uint,
    average-model-trust-score: uint
  }
)

;; CORE PUBLIC FUNCTIONS
;; Register New AI Model in the Trust Registry
(define-public (register-new-ai-model
  (model-content-hash (buff 32))
  (model-display-name (string-ascii 64))
  (model-technical-description (string-utf8 256))
  (model-version-identifier (string-ascii 16)))
  (let
    (
      (new-model-identifier (var-get next-available-model-identifier))
      (current-block-height stacks-block-height)
      (model-owner-principal tx-sender)
    )
    ;; Validation checks
    (asserts! (> (len model-display-name) u0) ERR-INVALID-MODEL-PARAMETERS)
    (asserts! (> (len model-technical-description) u0) ERR-INVALID-MODEL-PARAMETERS)
    (asserts! (> (len model-version-identifier) u0) ERR-INVALID-MODEL-PARAMETERS)
    (asserts! (> (len model-content-hash) u0) ERR-INVALID-MODEL-PARAMETERS)
    (asserts! (is-none (map-get? registered-ai-models new-model-identifier)) ERR-AI-MODEL-ALREADY-REGISTERED)
    
    ;; Register the new AI model
    (map-set registered-ai-models new-model-identifier
      {
        model-owner-address: model-owner-principal,
        model-content-hash: model-content-hash,
        model-display-name: model-display-name,
        model-technical-description: model-technical-description,
        model-version-identifier: model-version-identifier,
        registration-block-height: current-block-height,
        total-verification-attempts: u0,
        calculated-trust-score: u0,
        last-verification-timestamp: u0,
        is-currently-active: true
      }
    )
    
    ;; Update owner statistics
    (update-model-owner-statistics model-owner-principal true false u0)
    
    ;; Update global counters
    (var-set next-available-model-identifier (+ new-model-identifier u1))
    (var-set total-registered-models (+ (var-get total-registered-models) u1))
    
    (ok new-model-identifier)
  )
)

;; Submit Verification Request with Payment
(define-public (submit-model-verification-request
  (target-model-identifier uint)
  (verification-methodology (string-ascii 32)))
  (let
    (
      (new-verification-identifier (var-get next-available-verification-identifier))
      (required-service-fee (var-get verification-service-fee))
      (request-timestamp stacks-block-height)
      (requesting-principal tx-sender)
    )
    ;; Validate model exists
    (asserts! (is-some (map-get? registered-ai-models target-model-identifier)) ERR-AI-MODEL-NOT-FOUND)
    (asserts! (> (len verification-methodology) u0) ERR-INVALID-MODEL-PARAMETERS)
    
    ;; Process payment for verification service
    (try! (stx-transfer? required-service-fee requesting-principal (as-contract tx-sender)))
    
    ;; Create verification request entry
    (map-set verification-request-registry new-verification-identifier
      {
        target-model-identifier: target-model-identifier,
        verification-requester-address: requesting-principal,
        assigned-validator-address: none,
        current-request-status: status-awaiting-assignment,
        verification-methodology: verification-methodology,
        request-submission-timestamp: request-timestamp,
        verification-completion-timestamp: none,
        verification-result-hash: none,
        assigned-quality-score: none,
        verification-cost-paid: required-service-fee
      }
    )
    
    ;; Update statistics
    (update-model-owner-statistics requesting-principal false true u0)
    (var-set next-available-verification-identifier (+ new-verification-identifier u1))
    
    (ok new-verification-identifier)
  )
)

;; Validator Self-Assignment to Verification Request
(define-public (assign-validator-to-verification-request (target-verification-identifier uint))
  (let
    (
      (verification-details (unwrap! (map-get? verification-request-registry target-verification-identifier) ERR-VERIFICATION-REQUEST-NOT-FOUND))
      (validator-principal tx-sender)
      (assignment-timestamp stacks-block-height)
    )
    ;; Authorization and status checks
    (asserts! (get-validator-authorization-status validator-principal) ERR-VALIDATOR-NOT-AUTHORIZED)
    (asserts! (is-eq (get current-request-status verification-details) status-awaiting-assignment) ERR-INVALID-VERIFICATION-STATUS)
    (asserts! (is-none (get assigned-validator-address verification-details)) ERR-VALIDATOR-ALREADY-ASSIGNED)
    
    ;; Assign validator to verification request
    (map-set verification-request-registry target-verification-identifier
      (merge verification-details {
        assigned-validator-address: (some validator-principal),
        current-request-status: status-verification-active
      })
    )
    
    ;; Update validator activity timestamp
    (update-validator-last-activity validator-principal)
    
    (ok true)
  )
)

;; Complete Verification Process with Results
(define-public (finalize-verification-with-results
  (target-verification-identifier uint)
  (verification-result-hash (buff 32))
  (assigned-quality-score uint))
  (let
    (
      (verification-details (unwrap! (map-get? verification-request-registry target-verification-identifier) ERR-VERIFICATION-REQUEST-NOT-FOUND))
      (target-model-identifier (get target-model-identifier verification-details))
      (model-details (unwrap! (map-get? registered-ai-models target-model-identifier) ERR-AI-MODEL-NOT-FOUND))
      (validator-principal tx-sender)
      (completion-timestamp stacks-block-height)
    )
    ;; Validation checks
    (asserts! (is-eq (some validator-principal) (get assigned-validator-address verification-details)) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (is-eq (get current-request-status verification-details) status-verification-active) ERR-INVALID-VERIFICATION-STATUS)
    (asserts! (and (<= assigned-quality-score maximum-reputation-score) (>= assigned-quality-score minimum-verification-score)) ERR-VERIFICATION-SCORE-OUT-OF-RANGE)
    
    ;; Update verification request with completion details
    (map-set verification-request-registry target-verification-identifier
      (merge verification-details {
        current-request-status: status-verification-complete,
        verification-completion-timestamp: (some completion-timestamp),
        verification-result-hash: (some verification-result-hash),
        assigned-quality-score: (some assigned-quality-score)
      })
    )
    
    ;; Update model trust metrics
    (try! (update-model-trust-metrics target-model-identifier assigned-quality-score))
    
    ;; Record verification association
    (map-set model-verification-associations 
      { model-id: target-model-identifier, verification-id: target-verification-identifier }
      {
        verification-completed: true,
        verification-timestamp: completion-timestamp,
        verification-validator: validator-principal
      }
    )
    
    ;; Update validator performance metrics
    (update-validator-performance-tracking validator-principal true)
    
    ;; Update global statistics
    (var-set total-completed-verifications (+ (var-get total-completed-verifications) u1))
    
    (ok true)
  )
)

;; Decline Verification Request with Refund
(define-public (decline-verification-request-with-refund 
  (target-verification-identifier uint) 
  (decline-reason (string-utf8 256)))
  (let
    (
      (verification-details (unwrap! (map-get? verification-request-registry target-verification-identifier) ERR-VERIFICATION-REQUEST-NOT-FOUND))
      (validator-principal tx-sender)
      (refund-recipient (get verification-requester-address verification-details))
      (refund-amount (get verification-cost-paid verification-details))
      (decline-timestamp stacks-block-height)
    )
    ;; Authorization checks
    (asserts! (is-eq (some validator-principal) (get assigned-validator-address verification-details)) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (is-eq (get current-request-status verification-details) status-verification-active) ERR-INVALID-VERIFICATION-STATUS)
    
    ;; Update verification status
    (map-set verification-request-registry target-verification-identifier
      (merge verification-details {
        current-request-status: status-verification-declined,
        verification-completion-timestamp: (some decline-timestamp)
      })
    )
    
    ;; Process refund to requester
    (try! (as-contract (stx-transfer? refund-amount tx-sender refund-recipient)))
    
    ;; Update validator performance tracking
    (update-validator-performance-tracking validator-principal false)
    
    (ok true)
  )
)

;; ADMINISTRATIVE FUNCTIONS
;; Add New Authorized Validator
(define-public (authorize-new-validator 
  (validator-address principal) 
  (specialization-area (string-ascii 32)))
  (begin
    (asserts! (is-eq tx-sender (var-get current-registry-administrator)) ERR-UNAUTHORIZED-ACCESS)
    ;; Validate input parameters
    (asserts! (not (is-eq validator-address (var-get current-registry-administrator))) ERR-INVALID-MODEL-PARAMETERS)
    (asserts! (> (len specialization-area) u0) ERR-INVALID-MODEL-PARAMETERS)
    
    (map-set authorized-validation-network validator-address
      {
        validator-authorization-status: true,
        validator-joining-timestamp: stacks-block-height,
        validator-specialization-area: specialization-area
      }
    )
    (initialize-validator-performance-metrics validator-address)
    (ok true)
  )
)

;; Revoke Validator Authorization
(define-public (revoke-validator-authorization (validator-address principal))
  (begin
    (asserts! (is-eq tx-sender (var-get current-registry-administrator)) ERR-UNAUTHORIZED-ACCESS)
    ;; Validate that validator exists and is not the administrator
    (asserts! (is-some (map-get? authorized-validation-network validator-address)) ERR-VALIDATOR-NOT-AUTHORIZED)
    (asserts! (not (is-eq validator-address (var-get current-registry-administrator))) ERR-INVALID-MODEL-PARAMETERS)
    
    (map-delete authorized-validation-network validator-address)
    (ok true)
  )
)

;; Update Verification Service Fee
(define-public (update-verification-service-fee (new-fee-amount uint))
  (begin
    (asserts! (is-eq tx-sender (var-get current-registry-administrator)) ERR-UNAUTHORIZED-ACCESS)
    ;; Validate fee amount is reasonable (not zero and not excessively high)
    (asserts! (> new-fee-amount u0) ERR-INVALID-MODEL-PARAMETERS)
    (asserts! (<= new-fee-amount u100000000) ERR-INVALID-MODEL-PARAMETERS) ;; Max 100 STX
    
    (var-set verification-service-fee new-fee-amount)
    (ok true)
  )
)

;; Transfer Registry Administration Rights
(define-public (transfer-registry-administration (new-administrator-address principal))
  (begin
    (asserts! (is-eq tx-sender (var-get current-registry-administrator)) ERR-UNAUTHORIZED-ACCESS)
    ;; Validate new administrator is not the same as current and not a contract address
    (asserts! (not (is-eq new-administrator-address (var-get current-registry-administrator))) ERR-INVALID-MODEL-PARAMETERS)
    (asserts! (not (is-eq new-administrator-address (as-contract tx-sender))) ERR-INVALID-MODEL-PARAMETERS)
    
    (var-set current-registry-administrator new-administrator-address)
    (ok true)
  )
)

;; Deactivate AI Model
(define-public (deactivate-registered-model (target-model-identifier uint))
  (let
    (
      (model-details (unwrap! (map-get? registered-ai-models target-model-identifier) ERR-AI-MODEL-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (get model-owner-address model-details)) ERR-UNAUTHORIZED-ACCESS)
    (map-set registered-ai-models target-model-identifier
      (merge model-details { is-currently-active: false })
    )
    (ok true)
  )
)

;; READ-ONLY QUERY FUNCTIONS
(define-read-only (get-registered-model-details (model-identifier uint))
  (map-get? registered-ai-models model-identifier)
)

(define-read-only (get-verification-request-details (verification-identifier uint))
  (map-get? verification-request-registry verification-identifier)
)

(define-read-only (get-validator-authorization-status (validator-address principal))
  (match (map-get? authorized-validation-network validator-address)
    validator-data (get validator-authorization-status validator-data)
    false
  )
)

(define-read-only (get-validator-performance-data (validator-address principal))
  (map-get? validator-performance-metrics validator-address)
)

(define-read-only (get-current-verification-fee)
  (var-get verification-service-fee)
)

(define-read-only (get-registry-administrator)
  (var-get current-registry-administrator)
)

(define-read-only (get-total-registered-models)
  (var-get total-registered-models)
)

(define-read-only (get-total-completed-verifications)
  (var-get total-completed-verifications)
)

(define-read-only (get-next-model-identifier)
  (var-get next-available-model-identifier)
)

(define-read-only (get-next-verification-identifier)
  (var-get next-available-verification-identifier)
)

(define-read-only (check-model-verification-association 
  (model-identifier uint) 
  (verification-identifier uint))
  (map-get? model-verification-associations 
    { model-id: model-identifier, verification-id: verification-identifier })
)

(define-read-only (get-model-owner-statistics (owner-address principal))
  (map-get? model-owner-statistics owner-address)
)

;; PRIVATE HELPER FUNCTIONS
(define-private (calculate-updated-trust-score 
  (current-score uint) 
  (verification-count uint) 
  (new-verification-score uint))
  (if (is-eq verification-count u0)
    new-verification-score
    (/ (+ (* current-score verification-count) new-verification-score) 
       (+ verification-count u1))
  )
)

(define-private (update-model-trust-metrics 
  (model-identifier uint) 
  (verification-score uint))
  (let
    (
      (current-model-data (unwrap! (map-get? registered-ai-models model-identifier) ERR-AI-MODEL-NOT-FOUND))
      (current-verification-count (get total-verification-attempts current-model-data))
      (updated-trust-score (calculate-updated-trust-score 
        (get calculated-trust-score current-model-data)
        current-verification-count 
        verification-score))
    )
    (map-set registered-ai-models model-identifier
      (merge current-model-data {
        total-verification-attempts: (+ current-verification-count u1),
        calculated-trust-score: updated-trust-score,
        last-verification-timestamp: stacks-block-height
      })
    )
    (ok true)
  )
)

(define-private (update-validator-performance-tracking 
  (validator-address principal) 
  (verification-successful bool))
  (let
    (
      (current-metrics (default-to 
        { total-verifications-completed: u0, successful-verifications-count: u0, 
          validator-reliability-score: u0, average-verification-duration: u0, 
          last-verification-activity: u0 } 
        (map-get? validator-performance-metrics validator-address)))
      (updated-total (+ (get total-verifications-completed current-metrics) u1))
      (updated-successful (if verification-successful 
        (+ (get successful-verifications-count current-metrics) u1) 
        (get successful-verifications-count current-metrics)))
      (updated-reliability (if (> updated-total u0) 
        (/ (* updated-successful maximum-reputation-score) updated-total) 
        u0))
    )
    (map-set validator-performance-metrics validator-address
      {
        total-verifications-completed: updated-total,
        successful-verifications-count: updated-successful,
        validator-reliability-score: updated-reliability,
        average-verification-duration: (get average-verification-duration current-metrics),
        last-verification-activity: stacks-block-height
      }
    )
  )
)

(define-private (initialize-validator-performance-metrics (validator-address principal))
  (map-set validator-performance-metrics validator-address
    {
      total-verifications-completed: u0,
      successful-verifications-count: u0,
      validator-reliability-score: u0,
      average-verification-duration: u0,
      last-verification-activity: stacks-block-height
    }
  )
)

(define-private (update-validator-last-activity (validator-address principal))
  (let
    (
      (current-metrics (default-to 
        { total-verifications-completed: u0, successful-verifications-count: u0, 
          validator-reliability-score: u0, average-verification-duration: u0, 
          last-verification-activity: u0 } 
        (map-get? validator-performance-metrics validator-address)))
    )
    (map-set validator-performance-metrics validator-address
      (merge current-metrics { last-verification-activity: stacks-block-height })
    )
  )
)

(define-private (update-model-owner-statistics 
  (owner-address principal) 
  (new-model-registered bool) 
  (new-verification-requested bool) 
  (model-trust-score uint))
  (let
    (
      (current-stats (default-to 
        { total-models-registered: u0, total-verifications-requested: u0, 
          average-model-trust-score: u0 } 
        (map-get? model-owner-statistics owner-address)))
      (updated-models (if new-model-registered 
        (+ (get total-models-registered current-stats) u1) 
        (get total-models-registered current-stats)))
      (updated-verifications (if new-verification-requested 
        (+ (get total-verifications-requested current-stats) u1) 
        (get total-verifications-requested current-stats)))
    )
    (map-set model-owner-statistics owner-address
      {
        total-models-registered: updated-models,
        total-verifications-requested: updated-verifications,
        average-model-trust-score: (get average-model-trust-score current-stats)
      }
    )
  )
)