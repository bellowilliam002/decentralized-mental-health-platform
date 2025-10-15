;; Wellness Incentive Tracker Contract
;; Track patient wellness milestones, distribute token rewards, and manage therapy outcomes

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u200))
(define-constant err-invalid-patient (err u201))
(define-constant err-milestone-not-found (err u202))
(define-constant err-already-claimed (err u203))
(define-constant err-insufficient-progress (err u204))
(define-constant err-invalid-reward (err u205))
(define-constant err-token-transfer-failed (err u206))

;; Token Constants
(define-constant wellness-token-name "Wellness Token")
(define-constant wellness-token-symbol "WELL")
(define-constant wellness-token-decimals u6)
(define-constant total-supply u1000000000000) ;; 1M tokens with 6 decimals

;; Data Variables
(define-data-var token-uri (optional (string-utf8 256)) none)
(define-data-var next-milestone-id uint u1)
(define-data-var base-reward uint u100000) ;; 100 WELL base reward
(define-data-var total-tokens-distributed uint u0)

;; Data Maps for SIP-010 Token
(define-map tokens-balance principal uint)
(define-map tokens-allowance { owner: principal, spender: principal } uint)

;; Wellness Tracking Maps
(define-map patient-wellness-scores
  { patient-id: uint }
  {
    current-score: uint,
    baseline-score: uint,
    improvement-percentage: uint,
    last-updated: uint,
    total-sessions: uint,
    consistency-streak: uint
  }
)

(define-map wellness-milestones
  { milestone-id: uint }
  {
    milestone-type: (string-ascii 50),
    description: (string-ascii 200),
    requirement-value: uint,
    reward-amount: uint,
    bonus-multiplier: uint,
    is-active: bool
  }
)

(define-map patient-milestone-claims
  { patient-id: uint, milestone-id: uint }
  {
    claimed: bool,
    claim-date: uint,
    reward-earned: uint
  }
)

(define-map session-completion-rewards
  { patient-id: uint, session-id: uint }
  {
    base-reward: uint,
    consistency-bonus: uint,
    improvement-bonus: uint,
    total-reward: uint,
    claimed: bool
  }
)

(define-map patient-engagement-metrics
  { patient-id: uint }
  {
    total-sessions-completed: uint,
    missed-appointments: uint,
    average-session-rating: uint,
    last-activity-date: uint,
    engagement-level: (string-ascii 20)
  }
)

;; SIP-010 Token Implementation

(define-public (transfer (amount uint) (sender principal) (recipient principal) (memo (optional (buff 34))))
  (let
    (
      (sender-balance (get-balance sender))
    )
    (asserts! (>= sender-balance amount) (err u1))
    (if (is-eq sender recipient)
      (ok true)
      (begin
        (map-set tokens-balance sender (- sender-balance amount))
        (map-set tokens-balance recipient (+ (get-balance recipient) amount))
        (print { type: "sip010-transfer", sender: sender, recipient: recipient, amount: amount, memo: memo })
        (ok true)
      )
    )
  )
)

(define-read-only (get-name)
  (ok wellness-token-name)
)

(define-read-only (get-symbol)
  (ok wellness-token-symbol)
)

(define-read-only (get-decimals)
  (ok wellness-token-decimals)
)

(define-read-only (get-balance (account principal))
  (default-to u0 (map-get? tokens-balance account))
)

(define-read-only (get-total-supply)
  (ok total-supply)
)

(define-read-only (get-token-uri)
  (ok (var-get token-uri))
)

;; Wellness Tracking Functions

;; Initialize patient wellness tracking
(define-public (initialize-patient-wellness 
  (patient-id uint)
  (baseline-score uint))
  (begin
    (map-set patient-wellness-scores
      { patient-id: patient-id }
      {
        current-score: baseline-score,
        baseline-score: baseline-score,
        improvement-percentage: u0,
        last-updated: block-height,
        total-sessions: u0,
        consistency-streak: u0
      }
    )
    (map-set patient-engagement-metrics
      { patient-id: patient-id }
      {
        total-sessions-completed: u0,
        missed-appointments: u0,
        average-session-rating: u0,
        last-activity-date: block-height,
        engagement-level: "new"
      }
    )
    (ok true)
  )
)

;; Update wellness score after session
(define-public (update-wellness-score
  (patient-id uint)
  (new-score uint)
  (session-rating uint))
  (let
    (
      (current-data (unwrap! (map-get? patient-wellness-scores { patient-id: patient-id }) err-invalid-patient))
      (engagement-data (unwrap! (map-get? patient-engagement-metrics { patient-id: patient-id }) err-invalid-patient))
      (baseline (get baseline-score current-data))
      (improvement (if (> new-score baseline) (/ (* (- new-score baseline) u100) baseline) u0))
      (new-streak (if (>= session-rating u4) (+ (get consistency-streak current-data) u1) u0))
    )
    (map-set patient-wellness-scores
      { patient-id: patient-id }
      (merge current-data {
        current-score: new-score,
        improvement-percentage: improvement,
        last-updated: block-height,
        total-sessions: (+ (get total-sessions current-data) u1),
        consistency-streak: new-streak
      })
    )
    (map-set patient-engagement-metrics
      { patient-id: patient-id }
      (merge engagement-data {
        total-sessions-completed: (+ (get total-sessions-completed engagement-data) u1),
        last-activity-date: block-height
      })
    )
    (ok true)
  )
)

;; Create wellness milestone
(define-public (create-milestone
  (milestone-type (string-ascii 50))
  (description (string-ascii 200))
  (requirement-value uint)
  (reward-amount uint)
  (bonus-multiplier uint))
  (let
    (
      (milestone-id (var-get next-milestone-id))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set wellness-milestones
      { milestone-id: milestone-id }
      {
        milestone-type: milestone-type,
        description: description,
        requirement-value: requirement-value,
        reward-amount: reward-amount,
        bonus-multiplier: bonus-multiplier,
        is-active: true
      }
    )
    (var-set next-milestone-id (+ milestone-id u1))
    (ok milestone-id)
  )
)

;; Claim milestone reward
(define-public (claim-milestone-reward
  (patient-id uint)
  (milestone-id uint))
  (let
    (
      (milestone-data (unwrap! (map-get? wellness-milestones { milestone-id: milestone-id }) err-milestone-not-found))
      (patient-data (unwrap! (map-get? patient-wellness-scores { patient-id: patient-id }) err-invalid-patient))
      (claim-key { patient-id: patient-id, milestone-id: milestone-id })
    )
    ;; Check if already claimed
    (asserts! (is-none (map-get? patient-milestone-claims claim-key)) err-already-claimed)
    
    ;; Check eligibility based on milestone type
    (let
      (
        (eligible (if (is-eq (get milestone-type milestone-data) "sessions")
          (>= (get total-sessions patient-data) (get requirement-value milestone-data))
          (if (is-eq (get milestone-type milestone-data) "improvement")
            (>= (get improvement-percentage patient-data) (get requirement-value milestone-data))
            (if (is-eq (get milestone-type milestone-data) "consistency")
              (>= (get consistency-streak patient-data) (get requirement-value milestone-data))
              false
            )
          )
        ))
        (reward-amount (get reward-amount milestone-data))
        (bonus-multiplier (get bonus-multiplier milestone-data))
        (total-reward (* reward-amount bonus-multiplier))
      )
      (asserts! eligible err-insufficient-progress)
      
      ;; Record claim
      (map-set patient-milestone-claims
        claim-key
        {
          claimed: true,
          claim-date: block-height,
          reward-earned: total-reward
        }
      )
      
      ;; Mint tokens to patient (simplified - in real implementation would use proper SIP-010)
      (map-set tokens-balance tx-sender (+ (get-balance tx-sender) total-reward))
      (var-set total-tokens-distributed (+ (var-get total-tokens-distributed) total-reward))
      (ok total-reward)
    )
  )
)

;; Calculate and distribute session completion reward
(define-public (distribute-session-reward
  (patient-id uint)
  (session-id uint)
  (session-rating uint)
  (improvement-score uint))
  (let
    (
      (patient-data (unwrap! (map-get? patient-wellness-scores { patient-id: patient-id }) err-invalid-patient))
      (engagement-data (unwrap! (map-get? patient-engagement-metrics { patient-id: patient-id }) err-invalid-patient))
      (session-base-reward (var-get base-reward))
      (consistency-bonus (if (>= (get consistency-streak patient-data) u5) (/ session-base-reward u2) u0))
      (improvement-bonus (if (>= improvement-score u75) (/ session-base-reward u4) u0))
      (total-reward (+ session-base-reward (+ consistency-bonus improvement-bonus)))
    )
    (map-set session-completion-rewards
      { patient-id: patient-id, session-id: session-id }
      {
        base-reward: session-base-reward,
        consistency-bonus: consistency-bonus,
        improvement-bonus: improvement-bonus,
        total-reward: total-reward,
        claimed: false
      }
    )
    
    ;; Distribute tokens
    (map-set tokens-balance tx-sender (+ (get-balance tx-sender) total-reward))
    (var-set total-tokens-distributed (+ (var-get total-tokens-distributed) total-reward))
    (ok total-reward)
  )
)

;; Read-only Functions

;; Get patient wellness score
(define-read-only (get-patient-wellness (patient-id uint))
  (map-get? patient-wellness-scores { patient-id: patient-id })
)

;; Get milestone details
(define-read-only (get-milestone (milestone-id uint))
  (map-get? wellness-milestones { milestone-id: milestone-id })
)

;; Get patient engagement metrics
(define-read-only (get-engagement-metrics (patient-id uint))
  (map-get? patient-engagement-metrics { patient-id: patient-id })
)

;; Check if milestone is claimed
(define-read-only (is-milestone-claimed (patient-id uint) (milestone-id uint))
  (is-some (map-get? patient-milestone-claims { patient-id: patient-id, milestone-id: milestone-id }))
)

;; Get session reward details
(define-read-only (get-session-reward (patient-id uint) (session-id uint))
  (map-get? session-completion-rewards { patient-id: patient-id, session-id: session-id })
)

;; Calculate potential milestone rewards
(define-read-only (calculate-available-rewards (patient-id uint))
  (match (map-get? patient-wellness-scores { patient-id: patient-id })
    patient-data
    (ok {
      sessions-milestone-eligible: (>= (get total-sessions patient-data) u10),
      improvement-milestone-eligible: (>= (get improvement-percentage patient-data) u25),
      consistency-milestone-eligible: (>= (get consistency-streak patient-data) u7)
    })
    err-invalid-patient
  )
)

;; Get total rewards earned by patient
(define-read-only (get-total-rewards-earned (patient-id uint))
  (ok "Use off-chain aggregation for complex calculations")
)

