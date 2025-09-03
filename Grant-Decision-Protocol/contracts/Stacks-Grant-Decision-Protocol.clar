;; Decentralized Research Funding Protocol (DRFP)
;; A comprehensive smart contract system for managing scientific research grant applications,
;; peer review processes, and automated fund distribution with transparent governance
;; and reputation-based reviewer management.

;; ERROR DEFINITIONS & VALIDATION RULES

;; Access Control Errors
(define-constant ERR-UNAUTHORIZED-ACCESS (err u200))
(define-constant ERR-INSUFFICIENT-PRIVILEGES (err u201))
(define-constant ERR-REVIEWER-NOT-AUTHORIZED (err u202))

;; Data Validation Errors
(define-constant ERR-GRANT-NOT-FOUND (err u300))
(define-constant ERR-INVALID-FUNDING-AMOUNT (err u301))
(define-constant ERR-INVALID-REVIEW-SCORE (err u302))
(define-constant ERR-GRANT-ALREADY-EXISTS (err u303))
(define-constant ERR-REVIEW-ALREADY-SUBMITTED (err u304))
(define-constant ERR-INVALID-INPUT-DATA (err u305))

;; Business Logic Errors
(define-constant ERR-APPLICATION-DEADLINE-EXCEEDED (err u400))
(define-constant ERR-INSUFFICIENT-CONTRACT-BALANCE (err u401))
(define-constant ERR-INVALID-GRANT-STATUS-TRANSITION (err u402))
(define-constant ERR-GRANT-NOT-ELIGIBLE-FOR-DISTRIBUTION (err u403))
(define-constant ERR-FUNDS-ALREADY-DISTRIBUTED (err u404))
(define-constant ERR-MINIMUM-REVIEWS-NOT-REACHED (err u405))

;; Application Status Constants
(define-constant application-status-submitted u10)
(define-constant application-status-under-peer-review u20)
(define-constant application-status-funding-approved u30)
(define-constant application-status-funding-rejected u40)
(define-constant application-status-funds-distributed u50)

;; Financial Constraints
(define-constant minimum-grant-request-amount u1000000)    ;; 1 STX minimum
(define-constant maximum-grant-request-amount u500000000000) ;; 500,000 STX maximum
(define-constant platform-fee-percentage u2)               ;; 2% platform fee

;; Review System Parameters
(define-constant minimum-review-score u0)
(define-constant maximum-review-score u100)
(define-constant required-approval-threshold u75)
(define-constant minimum-required-reviews u3)
(define-constant maximum-review-period-blocks u4320)       ;; ~30 days

;; Governance Settings
(define-constant protocol-administrator tx-sender)
(define-constant initial-reviewer-reputation u50)
(define-constant maximum-reviewer-reputation u100)

;; CORE DATA STRUCTURE SCHEMAS
;; Research Grant Application Registry
(define-map research-grant-applications
  { application-identifier: uint }
  {
    principal-investigator: principal,
    research-project-title: (string-ascii 250),
    detailed-project-description: (string-ascii 1500),
    requested-funding-amount: uint,
    current-application-status: uint,
    block-height-at-submission: uint,
    application-deadline-block: uint,
    accumulated-review-scores: uint,
    total-reviews-received: uint,
    actual-distributed-amount: uint,
    platform-fee-collected: uint
  }
)

;; Peer Reviewer Credential System
(define-map authorized-peer-reviewers
  { reviewer-principal: principal }
  {
    active-reviewer-status: bool,
    completed-review-count: uint,
    current-reputation-score: uint,
    specialization-areas: (string-ascii 200),
    reviewer-since-block: uint
  }
)

;; Individual Review Submissions
(define-map submitted-peer-reviews
  { application-identifier: uint, reviewing-principal: principal }
  {
    numerical-quality-score: uint,
    detailed-review-feedback: (string-ascii 750),
    review-submission-block: uint,
    reviewer-expertise-confidence: uint
  }
)

;; Protocol Treasury Management
(define-data-var total-treasury-balance uint u0)
(define-data-var cumulative-distributed-funds uint u0)
(define-data-var next-application-identifier uint u1000)
(define-data-var total-platform-fees-collected uint u0)

;; INTERNAL UTILITY FUNCTIONS
;; Administrative Access Verification
(define-private (verify-administrator-privileges)
  (is-eq tx-sender protocol-administrator)
)

;; Grant Application Existence Check
(define-private (application-exists-in-registry (application-id uint))
  (is-some (map-get? research-grant-applications { application-identifier: application-id }))
)

;; Reviewer Authorization Verification
(define-private (verify-reviewer-authorization (reviewer-address principal))
  (match (map-get? authorized-peer-reviewers { reviewer-principal: reviewer-address })
    reviewer-credentials (get active-reviewer-status reviewer-credentials)
    false
  )
)

;; Review Score Statistical Analysis
(define-private (calculate-weighted-average-score (total-accumulated-score uint) (review-count uint))
  (if (> review-count u0)
    (/ total-accumulated-score review-count)
    u0
  )
)

;; Deadline Validation Logic
(define-private (has-application-deadline-passed (deadline-block-height uint))
  (> stacks-block-height deadline-block-height)
)

;; Platform Fee Calculation
(define-private (compute-platform-fee (funding-amount uint))
  (/ (* funding-amount platform-fee-percentage) u100)
)

;; Net Distribution Amount After Fees
(define-private (calculate-net-distribution-amount (gross-amount uint))
  (- gross-amount (compute-platform-fee gross-amount))
)

;; Reviewer Reputation Update Logic
(define-private (update-reviewer-reputation-score (current-reputation uint) (performance-bonus uint))
  (let ((new-reputation (+ current-reputation performance-bonus)))
    (if (<= new-reputation maximum-reviewer-reputation)
      new-reputation
      maximum-reviewer-reputation
    )
  )
)

;; Input validation functions to address warnings
(define-private (validate-application-id (app-id uint))
  (and (> app-id u0) (<= app-id u999999999))
)

(define-private (validate-principal-input (addr principal))
  (not (is-eq addr 'SP000000000000000000002Q6VF78))  ;; Not burn address
)

(define-private (validate-string-input (input-str (string-ascii 250)))
  (> (len input-str) u0)
)

(define-private (validate-long-string-input (input-str (string-ascii 1500)))
  (> (len input-str) u0)
)

(define-private (validate-medium-string-input (input-str (string-ascii 750)))
  (> (len input-str) u0)
)

(define-private (validate-expertise-string-input (input-str (string-ascii 200)))
  (> (len input-str) u0)
)

;; ADMINISTRATIVE PROTOCOL FUNCTIONS
;; Treasury Funding Management
(define-public (deposit-funds-to-treasury (deposit-amount uint))
  (begin
    (asserts! (verify-administrator-privileges) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (> deposit-amount u0) ERR-INVALID-FUNDING-AMOUNT)
    
    (try! (stx-transfer? deposit-amount tx-sender (as-contract tx-sender)))
    (var-set total-treasury-balance (+ (var-get total-treasury-balance) deposit-amount))
    (ok deposit-amount)
  )
)

;; Reviewer Credential Management
(define-public (manage-reviewer-authorization 
  (reviewer-address principal) 
  (authorization-status bool)
  (expertise-areas (string-ascii 200)))
  (let
    (
      (validated-address reviewer-address)
      (validated-expertise expertise-areas)
    )
    (asserts! (verify-administrator-privileges) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (validate-principal-input validated-address) ERR-INVALID-INPUT-DATA)
    (asserts! (validate-expertise-string-input validated-expertise) ERR-INVALID-INPUT-DATA)
    
    (match (map-get? authorized-peer-reviewers { reviewer-principal: validated-address })
      existing-reviewer-data
        (begin
          (map-set authorized-peer-reviewers { reviewer-principal: validated-address }
            (merge existing-reviewer-data { 
              active-reviewer-status: authorization-status,
              specialization-areas: validated-expertise
            }))
          (ok "reviewer-credentials-updated")
        )
      (begin
        (map-set authorized-peer-reviewers { reviewer-principal: validated-address }
          {
            active-reviewer-status: authorization-status,
            completed-review-count: u0,
            current-reputation-score: initial-reviewer-reputation,
            specialization-areas: validated-expertise,
            reviewer-since-block: stacks-block-height
          })
        (ok "new-reviewer-registered")
      )
    )
  )
)

;; Emergency Treasury Withdrawal
(define-public (emergency-treasury-withdrawal (withdrawal-amount uint))
  (let
    (
      (available-treasury-balance (- (var-get total-treasury-balance) (var-get cumulative-distributed-funds)))
    )
    (asserts! (verify-administrator-privileges) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (<= withdrawal-amount available-treasury-balance) ERR-INSUFFICIENT-CONTRACT-BALANCE)
    
    (try! (as-contract (stx-transfer? withdrawal-amount tx-sender protocol-administrator)))
    (var-set total-treasury-balance (- (var-get total-treasury-balance) withdrawal-amount))
    (ok withdrawal-amount)
  )
)

;; GRANT APPLICATION LIFECYCLE
;; Research Grant Application Submission
(define-public (submit-research-grant-application 
  (project-title (string-ascii 250))
  (project-description (string-ascii 1500))
  (funding-request-amount uint)
  (review-deadline-in-blocks uint))
  (let 
    (
      (new-application-id (var-get next-application-identifier))
      (application-deadline-block (+ stacks-block-height review-deadline-in-blocks))
      (validated-title project-title)
      (validated-description project-description)
    )
    (asserts! (validate-string-input validated-title) ERR-INVALID-INPUT-DATA)
    (asserts! (validate-long-string-input validated-description) ERR-INVALID-INPUT-DATA)
    (asserts! (> funding-request-amount u0) ERR-INVALID-FUNDING-AMOUNT)
    (asserts! (>= funding-request-amount minimum-grant-request-amount) ERR-INVALID-FUNDING-AMOUNT)
    (asserts! (<= funding-request-amount maximum-grant-request-amount) ERR-INVALID-FUNDING-AMOUNT)
    (asserts! (> review-deadline-in-blocks u0) ERR-APPLICATION-DEADLINE-EXCEEDED)
    (asserts! (<= review-deadline-in-blocks maximum-review-period-blocks) ERR-APPLICATION-DEADLINE-EXCEEDED)
    
    (map-set research-grant-applications { application-identifier: new-application-id }
      {
        principal-investigator: tx-sender,
        research-project-title: validated-title,
        detailed-project-description: validated-description,
        requested-funding-amount: funding-request-amount,
        current-application-status: application-status-submitted,
        block-height-at-submission: stacks-block-height,
        application-deadline-block: application-deadline-block,
        accumulated-review-scores: u0,
        total-reviews-received: u0,
        actual-distributed-amount: u0,
        platform-fee-collected: u0
      }
    )
    
    (var-set next-application-identifier (+ new-application-id u1))
    (ok new-application-id)
  )
)

;; Peer Review Submission Process
(define-public (submit-comprehensive-peer-review 
  (application-id uint)
  (quality-assessment-score uint)
  (detailed-feedback (string-ascii 750))
  (expertise-confidence-level uint))
  (let
    (
      (validated-app-id application-id)
      (validated-feedback detailed-feedback)
      (grant-application-data (unwrap! (map-get? research-grant-applications { application-identifier: validated-app-id }) ERR-GRANT-NOT-FOUND))
      (existing-review-check (map-get? submitted-peer-reviews { application-identifier: validated-app-id, reviewing-principal: tx-sender }))
    )
    (asserts! (validate-application-id validated-app-id) ERR-INVALID-INPUT-DATA)
    (asserts! (validate-medium-string-input validated-feedback) ERR-INVALID-INPUT-DATA)
    (asserts! (verify-reviewer-authorization tx-sender) ERR-REVIEWER-NOT-AUTHORIZED)
    (asserts! (>= quality-assessment-score minimum-review-score) ERR-INVALID-REVIEW-SCORE)
    (asserts! (<= quality-assessment-score maximum-review-score) ERR-INVALID-REVIEW-SCORE)
    (asserts! (>= expertise-confidence-level u1) ERR-INVALID-REVIEW-SCORE)
    (asserts! (<= expertise-confidence-level u5) ERR-INVALID-REVIEW-SCORE)
    (asserts! (is-none existing-review-check) ERR-REVIEW-ALREADY-SUBMITTED)
    (asserts! (not (has-application-deadline-passed (get application-deadline-block grant-application-data))) ERR-APPLICATION-DEADLINE-EXCEEDED)
    (asserts! (is-eq (get current-application-status grant-application-data) application-status-submitted) ERR-INVALID-GRANT-STATUS-TRANSITION)
    
    ;; Record the peer review
    (map-set submitted-peer-reviews { application-identifier: validated-app-id, reviewing-principal: tx-sender }
      {
        numerical-quality-score: quality-assessment-score,
        detailed-review-feedback: validated-feedback,
        review-submission-block: stacks-block-height,
        reviewer-expertise-confidence: expertise-confidence-level
      }
    )
    
    ;; Update grant application with review data
    (map-set research-grant-applications { application-identifier: validated-app-id }
      (merge grant-application-data
        {
          accumulated-review-scores: (+ (get accumulated-review-scores grant-application-data) quality-assessment-score),
          total-reviews-received: (+ (get total-reviews-received grant-application-data) u1),
          current-application-status: application-status-under-peer-review
        }
      )
    )
    
    ;; Update reviewer statistics and reputation
    (match (map-get? authorized-peer-reviewers { reviewer-principal: tx-sender })
      reviewer-credentials
        (map-set authorized-peer-reviewers { reviewer-principal: tx-sender }
          (merge reviewer-credentials
            {
              completed-review-count: (+ (get completed-review-count reviewer-credentials) u1),
              current-reputation-score: (update-reviewer-reputation-score 
                (get current-reputation-score reviewer-credentials) 
                expertise-confidence-level)
            }
          ))
      false ;; Should not reach here due to authorization check
    )
    
    (ok "peer-review-successfully-submitted")
  )
)

;; Grant Application Decision Finalization
(define-public (finalize-grant-funding-decision (application-id uint) (funding-approved bool))
  (let
    (
      (validated-app-id application-id)
      (application-data (unwrap! (map-get? research-grant-applications { application-identifier: validated-app-id }) ERR-GRANT-NOT-FOUND))
      (weighted-average-score (calculate-weighted-average-score 
        (get accumulated-review-scores application-data) 
        (get total-reviews-received application-data)))
      (final-application-status (if funding-approved application-status-funding-approved application-status-funding-rejected))
    )
    (asserts! (validate-application-id validated-app-id) ERR-INVALID-INPUT-DATA)
    (asserts! (verify-administrator-privileges) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (is-eq (get current-application-status application-data) application-status-under-peer-review) ERR-INVALID-GRANT-STATUS-TRANSITION)
    (asserts! (>= (get total-reviews-received application-data) minimum-required-reviews) ERR-MINIMUM-REVIEWS-NOT-REACHED)
    
    ;; Validate approval criteria
    (if funding-approved
      (asserts! (>= weighted-average-score required-approval-threshold) ERR-INVALID-REVIEW-SCORE)
      true
    )
    
    (map-set research-grant-applications { application-identifier: validated-app-id }
      (merge application-data { current-application-status: final-application-status })
    )
    
    (ok final-application-status)
  )
)

;; Approved Grant Fund Distribution
(define-public (distribute-approved-grant-funds (application-id uint))
  (let
    (
      (validated-app-id application-id)
      (application-data (unwrap! (map-get? research-grant-applications { application-identifier: validated-app-id }) ERR-GRANT-NOT-FOUND))
      (requested-amount (get requested-funding-amount application-data))
      (platform-fee (compute-platform-fee requested-amount))
      (net-distribution-amount (calculate-net-distribution-amount requested-amount))
      (available-treasury-funds (- (var-get total-treasury-balance) (var-get cumulative-distributed-funds)))
    )
    (asserts! (validate-application-id validated-app-id) ERR-INVALID-INPUT-DATA)
    (asserts! (verify-administrator-privileges) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (is-eq (get current-application-status application-data) application-status-funding-approved) ERR-GRANT-NOT-ELIGIBLE-FOR-DISTRIBUTION)
    (asserts! (is-eq (get actual-distributed-amount application-data) u0) ERR-FUNDS-ALREADY-DISTRIBUTED)
    (asserts! (>= available-treasury-funds requested-amount) ERR-INSUFFICIENT-CONTRACT-BALANCE)
    
    ;; Transfer net amount to principal investigator
    (try! (as-contract (stx-transfer? net-distribution-amount tx-sender (get principal-investigator application-data))))
    
    ;; Update application record with distribution details
    (map-set research-grant-applications { application-identifier: validated-app-id }
      (merge application-data 
        {
          current-application-status: application-status-funds-distributed,
          actual-distributed-amount: net-distribution-amount,
          platform-fee-collected: platform-fee
        }
      )
    )
    
    ;; Update global treasury tracking
    (var-set cumulative-distributed-funds (+ (var-get cumulative-distributed-funds) requested-amount))
    (var-set total-platform-fees-collected (+ (var-get total-platform-fees-collected) platform-fee))
    
    (ok net-distribution-amount)
  )
)

;; PUBLIC DATA ACCESS QUERIES
;; Comprehensive Grant Application Details
(define-read-only (get-grant-application-details (application-id uint))
  (map-get? research-grant-applications { application-identifier: application-id })
)

;; Reviewer Profile Information
(define-read-only (get-reviewer-profile (reviewer-address principal))
  (map-get? authorized-peer-reviewers { reviewer-principal: reviewer-address })
)

;; Specific Review Content Access
(define-read-only (get-submitted-review-details (application-id uint) (reviewer-address principal))
  (map-get? submitted-peer-reviews { application-identifier: application-id, reviewing-principal: reviewer-address })
)

;; Protocol Treasury Financial Summary
(define-read-only (get-treasury-financial-summary)
  {
    total-treasury-balance: (var-get total-treasury-balance),
    cumulative-distributed-funds: (var-get cumulative-distributed-funds),
    available-treasury-funds: (- (var-get total-treasury-balance) (var-get cumulative-distributed-funds)),
    total-platform-fees-collected: (var-get total-platform-fees-collected)
  }
)

;; Grant Application Performance Analytics
(define-read-only (get-application-performance-metrics (application-id uint))
  (match (map-get? research-grant-applications { application-identifier: application-id })
    application-data 
      (ok {
        weighted-average-score: (calculate-weighted-average-score 
          (get accumulated-review-scores application-data) 
          (get total-reviews-received application-data)),
        review-completion-percentage: (if (>= (get total-reviews-received application-data) minimum-required-reviews)
          u100
          (/ (* (get total-reviews-received application-data) u100) minimum-required-reviews)),
        funding-efficiency-ratio: (if (> (get requested-funding-amount application-data) u0)
          (/ (* (get actual-distributed-amount application-data) u100) (get requested-funding-amount application-data))
          u0)
      })
    ERR-GRANT-NOT-FOUND
  )
)

;; System Configuration Parameters
(define-read-only (get-protocol-configuration-parameters)
  {
    protocol-administrator: protocol-administrator,
    minimum-grant-request-amount: minimum-grant-request-amount,
    maximum-grant-request-amount: maximum-grant-request-amount,
    required-approval-threshold: required-approval-threshold,
    minimum-required-reviews: minimum-required-reviews,
    platform-fee-percentage: platform-fee-percentage,
    maximum-review-period-blocks: maximum-review-period-blocks,
    application-status-codes: {
      submitted: application-status-submitted,
      under-review: application-status-under-peer-review,
      approved: application-status-funding-approved,
      rejected: application-status-funding-rejected,
      distributed: application-status-funds-distributed
    }
  }
)

;; Next Available Application Identifier
(define-read-only (get-next-available-application-identifier)
  (var-get next-application-identifier)
)

;; Administrative Access Verification Query
(define-read-only (verify-administrative-access (user-address principal))
  (is-eq user-address protocol-administrator)
)