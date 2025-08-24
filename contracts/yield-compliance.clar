;; Lightweight Yield Compliance
;; A decentralized smart contract for tracking and verifying yield performance across investment portfolios.
;; Provides transparent, auditable, and compliance-friendly tracking of financial performance metrics.

;; =======================================
;; Constants and Error Codes
;; =======================================
;; Central contract administrator
(define-constant contract-admin tx-sender)

;; Yield Compliance Error Codes
(define-constant err-not-authorized (err u100))
(define-constant err-invalid-portfolio (err u101))
(define-constant err-performance-record-exists (err u102))
(define-constant err-performance-record-not-found (err u103))
(define-constant err-compliance-verification-failed (err u104))
(define-constant err-insufficient-collateral (err u105))
(define-constant err-invalid-performance-metric (err u106))
(define-constant err-reporting-period-invalid (err u107))
(define-constant err-auditor-not-approved (err u108))

;; Compliance Visibility Settings
(define-constant visibility-public u1)
(define-constant visibility-restricted u2)

;; =======================================
;; Data Maps and Variables
;; =======================================

;; Maps portfolio performance tracking
(define-map yield-portfolios
  {
    investor: principal,
    portfolio-id: uint
  }
  {
    name: (string-ascii 100),
    description: (string-utf8 500),
    total-value: uint,
    initial-investment: uint,
    current-yield: uint,
    compliance-status: bool,
    last-audited: uint,
    auditor: (optional principal),
    visibility: uint
  }
)

;; Maps performance records for detailed tracking
(define-map performance-records
  {
    investor: principal,
    portfolio-id: uint,
    record-id: uint
  }
  {
    reporting-period: uint,
    yield-percentage: uint,
    verified: bool,
    verification-timestamp: (optional uint),
    verified-by: (optional principal)
  }
)

;; Tracks portfolio count for each investor
(define-map investor-portfolio-count principal uint)

;; =======================================
;; Private Functions
;; =======================================

;; Get the next portfolio ID for an investor
(define-private (get-next-portfolio-id (investor principal))
  (default-to u1 (map-get? investor-portfolio-count investor))
)

;; Update the portfolio count for an investor
(define-private (update-investor-portfolio-count (investor principal))
  (let
    (
      (current-count (get-next-portfolio-id investor))
    )
    (map-set investor-portfolio-count investor (+ current-count u1))
    current-count
  )
)

;; Check if user is authorized to modify a portfolio
(define-private (is-portfolio-owner (investor principal) (portfolio-id uint))
  (is-eq tx-sender investor)
)

;; Check if user is an approved auditor for a portfolio
(define-private (is-portfolio-auditor (auditor principal) (portfolio-id uint))
  (let
    (
      (portfolio-data (unwrap! (map-get? yield-portfolios {investor: tx-sender, portfolio-id: portfolio-id}) false))
      (portfolio-auditor (get auditor portfolio-data))
    )
    (and
      (is-some portfolio-auditor)
      (is-eq auditor (unwrap! portfolio-auditor false))
    )
  )
)

;; Validate portfolio visibility setting
(define-private (validate-visibility (visibility-setting uint))
  (or 
    (is-eq visibility-setting visibility-public)
    (is-eq visibility-setting visibility-restricted)
  )
)

;; =======================================
;; Read-Only Functions
;; =======================================

;; Get goal details
(define-read-only (get-goal (user principal) (goal-id uint))
  (let
    (
      (goal-data (map-get? goals {user: user, goal-id: goal-id}))
    )
    (if (is-some goal-data)
      (let
        (
          (unwrapped-data (unwrap-panic goal-data))
          (privacy (get privacy unwrapped-data))
        )
        (if (or 
              (is-eq privacy privacy-public)
              (is-eq tx-sender user)
              (is-eq tx-sender (default-to contract-owner (get witness unwrapped-data)))
            )
          (ok unwrapped-data)
          (err err-not-authorized)
        )
      )
      (err err-no-such-goal)
    )
  )
)

;; Get milestone details
(define-read-only (get-milestone (user principal) (goal-id uint) (milestone-id uint))
  (let
    (
      (goal-data (map-get? goals {user: user, goal-id: goal-id}))
    )
    (if (is-some goal-data)
      (let
        (
          (unwrapped-goal (unwrap-panic goal-data))
          (privacy (get privacy unwrapped-goal))
          (milestone-data (map-get? milestones {user: user, goal-id: goal-id, milestone-id: milestone-id}))
        )
        (if (and
              (is-some milestone-data)
              (or 
                (is-eq privacy privacy-public)
                (is-eq tx-sender user)
                (is-eq tx-sender (default-to contract-owner (get witness unwrapped-goal)))
              )
            )
          (ok (unwrap-panic milestone-data))
          (if (is-none milestone-data)
            (err err-no-such-milestone)
            (err err-not-authorized)
          )
        )
      )
      (err err-no-such-goal)
    )
  )
)

;; Helper function to compose goal IDs
(define-private (compose-goal-id (user principal) (id uint))
  {user: user, goal-id: id}
)

;; Filter function to check if goal is accessible
(define-private (is-accessible-goal (goal-map {user: principal, goal-id: uint}))
  (let
    (
      (user (get user goal-map))
      (goal-id (get goal-id goal-map))
      (goal-data (map-get? goals {user: user, goal-id: goal-id}))
    )
    (if (is-some goal-data)
      (let
        (
          (unwrapped-data (unwrap-panic goal-data))
          (privacy (get privacy unwrapped-data))
        )
        (or 
          (is-eq privacy privacy-public)
          (is-eq tx-sender user)
          (is-eq tx-sender (default-to contract-owner (get witness unwrapped-data)))
        )
      )
      false
    )
  )
)

;; =======================================
;; Public Functions
;; =======================================

;; Create a new yield portfolio
(define-public (create-portfolio 
  (name (string-ascii 100))
  (description (string-utf8 500))
  (initial-investment uint)
  (visibility uint)
  (auditor (optional principal))
)
  (let
    (
      (investor tx-sender)
      (portfolio-id (update-investor-portfolio-count investor))
    )
    ;; Validate inputs
    (asserts! (validate-visibility visibility) (err err-invalid-performance-metric))
    
    ;; Create portfolio
    (map-set yield-portfolios
      {investor: investor, portfolio-id: portfolio-id}
      {
        name: name,
        description: description,
        total-value: initial-investment,
        initial-investment: initial-investment,
        current-yield: u0,
        compliance-status: true,
        last-audited: block-height,
        auditor: auditor,
        visibility: visibility
      }
    )
    
    (ok portfolio-id)
  )
)

;; Update portfolio visibility settings
(define-public (update-portfolio-visibility (portfolio-id uint) (visibility uint))
  (let
    (
      (investor tx-sender)
      (portfolio-data (unwrap! (map-get? yield-portfolios {investor: investor, portfolio-id: portfolio-id}) (err err-invalid-portfolio)))
    )
    ;; Validate
    (asserts! (is-portfolio-owner investor portfolio-id) (err err-not-authorized))
    (asserts! (validate-visibility visibility) (err err-invalid-performance-metric))
    
    ;; Update visibility
    (map-set yield-portfolios
      {investor: investor, portfolio-id: portfolio-id}
      (merge portfolio-data {visibility: visibility})
    )
    
    (ok true)
  )
)

;; Update portfolio auditor
(define-public (update-portfolio-auditor (portfolio-id uint) (auditor (optional principal)))
  (let
    (
      (investor tx-sender)
      (portfolio-data (unwrap! (map-get? yield-portfolios {investor: investor, portfolio-id: portfolio-id}) (err err-invalid-portfolio)))
    )
    ;; Validate
    (asserts! (is-portfolio-owner investor portfolio-id) (err err-not-authorized))
    
    ;; Update auditor
    (map-set yield-portfolios
      {investor: investor, portfolio-id: portfolio-id}
      (merge portfolio-data {auditor: auditor})
    )
    
    (ok true)
  )
)