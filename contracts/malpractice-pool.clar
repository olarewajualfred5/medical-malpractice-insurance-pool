;; Malpractice Pool Smart Contract
;; Decentralized Medical Malpractice Insurance Platform
;; Community-governed claims and outcome-based pricing

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED u100)
(define-constant ERR_INVALID_AMOUNT u101)
(define-constant ERR_INSUFFICIENT_FUNDS u102)
(define-constant ERR_CLAIM_NOT_FOUND u103)
(define-constant ERR_PROVIDER_NOT_FOUND u104)
(define-constant ERR_INVALID_SPECIALTY u105)
(define-constant ERR_CLAIM_EXPIRED u106)
(define-constant ERR_ALREADY_VOTED u107)
(define-constant ERR_VOTING_PERIOD_ENDED u108)

;; Medical Specialties
(define-constant SPECIALTY_GENERAL u1)
(define-constant SPECIALTY_SURGERY u2)
(define-constant SPECIALTY_CARDIOLOGY u3)
(define-constant SPECIALTY_NEUROLOGY u4)
(define-constant SPECIALTY_PEDIATRICS u5)
(define-constant SPECIALTY_OBSTETRICS u6)
(define-constant SPECIALTY_ANESTHESIOLOGY u7)
(define-constant SPECIALTY_RADIOLOGY u8)

;; Claim Status
(define-constant STATUS_SUBMITTED u1)
(define-constant STATUS_UNDER_REVIEW u2)
(define-constant STATUS_APPROVED u3)
(define-constant STATUS_DENIED u4)
(define-constant STATUS_PAID u5)

;; Risk Levels
(define-constant RISK_LOW u1)
(define-constant RISK_MEDIUM u2)
(define-constant RISK_HIGH u3)
(define-constant RISK_VERY_HIGH u4)

;; Data Variables
(define-data-var next-provider-id uint u1)
(define-data-var next-claim-id uint u1)
(define-data-var total-pool-funds uint u0)
(define-data-var total-claims-paid uint u0)
(define-data-var base-premium-rate uint u10000) ;; $100.00 base rate

;; Healthcare Provider Profiles
(define-map healthcare-providers
  { provider-id: uint }
  {
    provider-address: principal,
    medical-license: (string-ascii 50),
    specialty: uint,
    years-experience: uint,
    risk-score: uint,
    premium-rate: uint,
    total-premiums-paid: uint,
    claims-history: (list 10 uint),
    outcome-score: uint, ;; 1-100 based on patient outcomes
    is-active: bool,
    registration-date: uint
  }
)

;; Premium Contributions
(define-map premium-contributions
  { provider-id: uint, period: uint }
  {
    amount: uint,
    payment-date: uint,
    specialty-pool: uint,
    risk-adjustment: uint,
    outcome-bonus: int ;; can be negative for poor outcomes
  }
)

;; Malpractice Claims
(define-map malpractice-claims
  { claim-id: uint }
  {
    claimant: principal,
    provider-id: uint,
    incident-date: uint,
    claim-amount: uint,
    claim-description: (string-ascii 500),
    medical-evidence: (string-ascii 200),
    status: uint,
    submission-date: uint,
    review-deadline: uint,
    votes-for: uint,
    votes-against: uint,
    total-votes: uint,
    payout-amount: (optional uint),
    settlement-date: (optional uint)
  }
)

;; Claims Review Voting
(define-map claim-votes
  { claim-id: uint, voter: principal }
  {
    vote: bool, ;; true = approve, false = deny
    vote-weight: uint,
    vote-date: uint,
    rationale: (string-ascii 200)
  }
)

;; Specialty Pools (separate funds for different medical specialties)
(define-map specialty-pools
  { specialty: uint }
  {
    total-funds: uint,
    active-providers: uint,
    total-claims: uint,
    claims-paid: uint,
    average-premium: uint,
    risk-multiplier: uint ;; basis points above/below base rate
  }
)

;; Risk Assessment Data
(define-map provider-risk-data
  { provider-id: uint }
  {
    malpractice-history: uint, ;; number of previous claims
    patient-volume: uint,
    complexity-score: uint, ;; based on procedures performed
    outcome-metrics: {
      patient-satisfaction: uint,
      complication-rate: uint,
      mortality-rate: uint,
      readmission-rate: uint
    },
    peer-review-score: uint,
    continuing-education: uint,
    last-updated: uint
  }
)

;; Governance Proposals
(define-map governance-proposals
  { proposal-id: uint }
  {
    proposer: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    proposal-type: uint, ;; 1=premium adjustment, 2=coverage change, 3=governance change
    votes-for: uint,
    votes-against: uint,
    voting-deadline: uint,
    executed: bool,
    created-at: uint
  }
)

;; Pool Statistics
(define-map pool-statistics
  { period: (string-ascii 20) }
  {
    total-providers: uint,
    total-premiums-collected: uint,
    total-claims-submitted: uint,
    total-payouts: uint,
    average-claim-size: uint,
    loss-ratio: uint, ;; payouts/premiums in basis points
    reserve-ratio: uint
  }
)

;; Authorized Reviewers (medical experts who can vote on claims)
(define-map authorized-reviewers principal bool)

;; Counter variables
(define-map proposal-counter uint uint)

;; Read-only Functions

;; Get healthcare provider information
(define-read-only (get-provider (provider-id uint))
  (map-get? healthcare-providers { provider-id: provider-id })
)

;; Get claim information
(define-read-only (get-claim (claim-id uint))
  (map-get? malpractice-claims { claim-id: claim-id })
)

;; Get specialty pool information
(define-read-only (get-specialty-pool (specialty uint))
  (map-get? specialty-pools { specialty: specialty })
)

;; Calculate premium for provider based on risk factors
(define-read-only (calculate-premium (provider-id uint))
  (let
    (
      (provider (unwrap! (get-provider provider-id) u0))
      (risk-data (map-get? provider-risk-data { provider-id: provider-id }))
      (base-rate (var-get base-premium-rate))
      (specialty-multiplier (get-specialty-risk-multiplier (get specialty provider)))
      (risk-adjustment (calculate-risk-adjustment provider-id))
    )
    (/ (* base-rate (+ u10000 specialty-multiplier risk-adjustment)) u10000)
  )
)

;; Get specialty risk multiplier
(define-read-only (get-specialty-risk-multiplier (specialty uint))
  (if (is-eq specialty SPECIALTY_SURGERY) u2000    ;; 20% higher for surgery
    (if (is-eq specialty SPECIALTY_OBSTETRICS) u1500  ;; 15% higher for OB
      (if (is-eq specialty SPECIALTY_ANESTHESIOLOGY) u1200  ;; 12% higher
        u0  ;; base rate for other specialties
      )
    )
  )
)

;; Calculate risk adjustment based on provider history
(define-read-only (calculate-risk-adjustment (provider-id uint))
  (let
    (
      (risk-data (map-get? provider-risk-data { provider-id: provider-id }))
    )
    (match risk-data
      some-data (let
        (
          (history-factor (* (get malpractice-history some-data) u500)) ;; 5% per claim
          (outcome-factor (- u1000 (* (get peer-review-score some-data) u10))) ;; discount for good scores
        )
        (- history-factor outcome-factor)
      )
      u0
    )
  )
)

;; Check if provider is eligible to vote on claims
(define-read-only (can-vote-on-claim (voter principal) (claim-id uint))
  (let
    (
      (claim (unwrap! (get-claim claim-id) false))
      (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
    )
    (and
      (default-to false (map-get? authorized-reviewers voter))
      (< current-time (get review-deadline claim))
      (is-none (map-get? claim-votes { claim-id: claim-id, voter: voter }))
    )
  )
)

;; Get pool statistics
(define-read-only (get-pool-stats)
  {
    total-providers: (- (var-get next-provider-id) u1),
    total-claims: (- (var-get next-claim-id) u1),
    pool-funds: (var-get total-pool-funds),
    claims-paid: (var-get total-claims-paid),
    base-premium: (var-get base-premium-rate)
  }
)

;; Public Functions

;; Register as healthcare provider
(define-public (register-provider
  (medical-license (string-ascii 50))
  (specialty uint)
  (years-experience uint)
  )
  (let
    (
      (provider-id (var-get next-provider-id))
      (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
    )
    (begin
      ;; Verify specialty is valid
      (asserts! (<= specialty SPECIALTY_RADIOLOGY) (err ERR_INVALID_SPECIALTY))
      ;; Verify experience is reasonable
      (asserts! (<= years-experience u50) (err ERR_INVALID_AMOUNT))
      
      ;; Register provider
      (map-set healthcare-providers
        { provider-id: provider-id }
        {
          provider-address: tx-sender,
          medical-license: medical-license,
          specialty: specialty,
          years-experience: years-experience,
          risk-score: RISK_MEDIUM, ;; default risk level
          premium-rate: (calculate-premium provider-id),
          total-premiums-paid: u0,
          claims-history: (list),
          outcome-score: u75, ;; default decent score
          is-active: true,
          registration-date: current-time
        }
      )
      
      ;; Initialize risk data
      (map-set provider-risk-data
        { provider-id: provider-id }
        {
          malpractice-history: u0,
          patient-volume: u100, ;; default volume
          complexity-score: u50,
          outcome-metrics: {
            patient-satisfaction: u80,
            complication-rate: u5,
            mortality-rate: u1,
            readmission-rate: u10
          },
          peer-review-score: u75,
          continuing-education: u40, ;; CME hours
          last-updated: current-time
        }
      )
      
      ;; Update specialty pool
      (update-specialty-pool-stats specialty provider-id)
      
      ;; Update provider counter
      (var-set next-provider-id (+ provider-id u1))
      
      (ok provider-id)
    )
  )
)

;; Pay premium to pool
(define-public (pay-premium (provider-id uint) (amount uint))
  (let
    (
      (provider (unwrap! (get-provider provider-id) (err ERR_PROVIDER_NOT_FOUND)))
      (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
      (period (/ current-time u2592000)) ;; monthly periods
    )
    (begin
      ;; Verify caller is the provider
      (asserts! (is-eq tx-sender (get provider-address provider)) (err ERR_NOT_AUTHORIZED))
      ;; Verify amount is positive
      (asserts! (> amount u0) (err ERR_INVALID_AMOUNT))
      
      ;; Record premium contribution
      (map-set premium-contributions
        { provider-id: provider-id, period: period }
        {
          amount: amount,
          payment-date: current-time,
          specialty-pool: (get specialty provider),
          risk-adjustment: (calculate-risk-adjustment provider-id),
          outcome-bonus: (calculate-outcome-bonus provider-id)
        }
      )
      
      ;; Update provider total
      (map-set healthcare-providers
        { provider-id: provider-id }
        (merge provider {
          total-premiums-paid: (+ (get total-premiums-paid provider) amount)
        })
      )
      
      ;; Update pool funds
      (var-set total-pool-funds (+ (var-get total-pool-funds) amount))
      
      (ok true)
    )
  )
)

;; Submit malpractice claim
(define-public (submit-claim
  (provider-id uint)
  (claim-amount uint)
  (incident-date uint)
  (claim-description (string-ascii 500))
  (medical-evidence (string-ascii 200))
  )
  (let
    (
      (claim-id (var-get next-claim-id))
      (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
      (review-deadline (+ current-time u1209600)) ;; 14 days for review
    )
    (begin
      ;; Verify provider exists
      (asserts! (is-some (get-provider provider-id)) (err ERR_PROVIDER_NOT_FOUND))
      ;; Verify claim amount is reasonable
      (asserts! (and (> claim-amount u0) (<= claim-amount u10000000)) (err ERR_INVALID_AMOUNT)) ;; max $100k
      ;; Verify incident date is not in future
      (asserts! (<= incident-date current-time) (err ERR_INVALID_AMOUNT))
      
      ;; Submit claim
      (map-set malpractice-claims
        { claim-id: claim-id }
        {
          claimant: tx-sender,
          provider-id: provider-id,
          incident-date: incident-date,
          claim-amount: claim-amount,
          claim-description: claim-description,
          medical-evidence: medical-evidence,
          status: STATUS_SUBMITTED,
          submission-date: current-time,
          review-deadline: review-deadline,
          votes-for: u0,
          votes-against: u0,
          total-votes: u0,
          payout-amount: none,
          settlement-date: none
        }
      )
      
      ;; Update claim counter
      (var-set next-claim-id (+ claim-id u1))
      
      (ok claim-id)
    )
  )
)

;; Vote on claim (authorized reviewers only)
(define-public (vote-on-claim
  (claim-id uint)
  (approve bool)
  (rationale (string-ascii 200))
  )
  (let
    (
      (claim (unwrap! (get-claim claim-id) (err ERR_CLAIM_NOT_FOUND)))
      (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
      (vote-weight u1) ;; simplified - all votes equal weight
    )
    (begin
      ;; Verify voter can vote
      (asserts! (can-vote-on-claim tx-sender claim-id) (err ERR_NOT_AUTHORIZED))
      
      ;; Record vote
      (map-set claim-votes
        { claim-id: claim-id, voter: tx-sender }
        {
          vote: approve,
          vote-weight: vote-weight,
          vote-date: current-time,
          rationale: rationale
        }
      )
      
      ;; Update claim vote counts
      (map-set malpractice-claims
        { claim-id: claim-id }
        (merge claim {
          votes-for: (if approve (+ (get votes-for claim) vote-weight) (get votes-for claim)),
          votes-against: (if approve (get votes-against claim) (+ (get votes-against claim) vote-weight)),
          total-votes: (+ (get total-votes claim) vote-weight),
          status: STATUS_UNDER_REVIEW
        })
      )
      
      (ok true)
    )
  )
)

;; Authorize medical reviewer
(define-public (authorize-reviewer (reviewer principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) (err ERR_NOT_AUTHORIZED))
    (ok (map-set authorized-reviewers reviewer true))
  )
)

;; Helper function to update specialty pool statistics
(define-private (update-specialty-pool-stats (specialty uint) (provider-id uint))
  (let
    (
      (pool (default-to 
        { total-funds: u0, active-providers: u0, total-claims: u0, claims-paid: u0, average-premium: u0, risk-multiplier: u0 }
        (get-specialty-pool specialty)))
    )
    (map-set specialty-pools
      { specialty: specialty }
      (merge pool {
        active-providers: (+ (get active-providers pool) u1)
      })
    )
  )
)

;; Helper function to calculate outcome bonus
(define-private (calculate-outcome-bonus (provider-id uint))
  (let
    (
      (risk-data (map-get? provider-risk-data { provider-id: provider-id }))
    )
    (match risk-data
      some-data (if (> (get peer-review-score some-data) u80)
                  (to-int u200) ;; 2% bonus for excellent providers
                  (if (< (get peer-review-score some-data) u60)
                    (to-int (- u0 u300)) ;; 3% penalty for poor providers
                    0)) ;; no adjustment
      0
    )
  )
)
