;; Anonymous Therapy Coordinator Contract
;; Manages anonymous therapy sessions, therapist matching, and privacy compliance

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-invalid-therapist (err u101))
(define-constant err-invalid-patient (err u102))
(define-constant err-session-not-found (err u103))
(define-constant err-session-already-exists (err u104))
(define-constant err-invalid-credentials (err u105))
(define-constant err-session-completed (err u106))
(define-constant err-insufficient-rating (err u107))

;; Data Variables
(define-data-var next-therapist-id uint u1)
(define-data-var next-session-id uint u1)
(define-data-var next-patient-id uint u1)
(define-data-var platform-fee uint u100) ;; 1% fee in basis points

;; Data Maps
(define-map therapists 
  { therapist-id: uint }
  {
    therapist-address: principal,
    credentials-hash: (buff 32),
    specialization: (string-ascii 100),
    hourly-rate: uint,
    rating: uint,
    total-sessions: uint,
    is-verified: bool,
    is-active: bool
  }
)

(define-map patients
  { patient-id: uint }
  {
    patient-address: principal,
    anonymous-hash: (buff 32),
    preferred-specialization: (string-ascii 100),
    is-active: bool
  }
)

(define-map therapy-sessions
  { session-id: uint }
  {
    patient-id: uint,
    therapist-id: uint,
    session-type: (string-ascii 50),
    scheduled-time: uint,
    duration-minutes: uint,
    session-fee: uint,
    status: (string-ascii 20),
    privacy-level: uint,
    encrypted-notes-hash: (optional (buff 32))
  }
)

(define-map session-ratings
  { session-id: uint }
  {
    patient-rating: (optional uint),
    therapist-rating: (optional uint),
    improvement-score: (optional uint)
  }
)

(define-map therapist-credentials
  { therapist-id: uint }
  {
    license-number: (string-ascii 50),
    certification-body: (string-ascii 100),
    expiration-date: uint,
    verification-status: (string-ascii 20)
  }
)

;; Public Functions

;; Register a new therapist
(define-public (register-therapist 
  (credentials-hash (buff 32))
  (specialization (string-ascii 100))
  (hourly-rate uint)
  (license-number (string-ascii 50))
  (certification-body (string-ascii 100))
  (expiration-date uint))
  (let 
    (
      (therapist-id (var-get next-therapist-id))
    )
    (map-set therapists
      { therapist-id: therapist-id }
      {
        therapist-address: tx-sender,
        credentials-hash: credentials-hash,
        specialization: specialization,
        hourly-rate: hourly-rate,
        rating: u0,
        total-sessions: u0,
        is-verified: false,
        is-active: true
      }
    )
    (map-set therapist-credentials
      { therapist-id: therapist-id }
      {
        license-number: license-number,
        certification-body: certification-body,
        expiration-date: expiration-date,
        verification-status: "pending"
      }
    )
    (var-set next-therapist-id (+ therapist-id u1))
    (ok therapist-id)
  )
)

;; Register a new patient anonymously
(define-public (register-patient
  (anonymous-hash (buff 32))
  (preferred-specialization (string-ascii 100)))
  (let 
    (
      (patient-id (var-get next-patient-id))
    )
    (map-set patients
      { patient-id: patient-id }
      {
        patient-address: tx-sender,
        anonymous-hash: anonymous-hash,
        preferred-specialization: preferred-specialization,
        is-active: true
      }
    )
    (var-set next-patient-id (+ patient-id u1))
    (ok patient-id)
  )
)

;; Verify therapist credentials (admin only)
(define-public (verify-therapist (therapist-id uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (match (map-get? therapists { therapist-id: therapist-id })
      therapist-data
      (begin
        (map-set therapists
          { therapist-id: therapist-id }
          (merge therapist-data { is-verified: true })
        )
        (map-set therapist-credentials
          { therapist-id: therapist-id }
          (merge 
            (unwrap-panic (map-get? therapist-credentials { therapist-id: therapist-id }))
            { verification-status: "verified" }
          )
        )
        (ok true)
      )
      err-invalid-therapist
    )
  )
)

;; Schedule a therapy session
(define-public (schedule-session
  (patient-id uint)
  (therapist-id uint)
  (session-type (string-ascii 50))
  (scheduled-time uint)
  (duration-minutes uint)
  (privacy-level uint))
  (let
    (
      (session-id (var-get next-session-id))
      (therapist-data (unwrap! (map-get? therapists { therapist-id: therapist-id }) err-invalid-therapist))
      (patient-data (unwrap! (map-get? patients { patient-id: patient-id }) err-invalid-patient))
      (session-fee (* (get hourly-rate therapist-data) (/ duration-minutes u60)))
    )
    (asserts! (get is-verified therapist-data) err-invalid-credentials)
    (asserts! (is-eq (get patient-address patient-data) tx-sender) err-invalid-patient)
    
    (map-set therapy-sessions
      { session-id: session-id }
      {
        patient-id: patient-id,
        therapist-id: therapist-id,
        session-type: session-type,
        scheduled-time: scheduled-time,
        duration-minutes: duration-minutes,
        session-fee: session-fee,
        status: "scheduled",
        privacy-level: privacy-level,
        encrypted-notes-hash: none
      }
    )
    (var-set next-session-id (+ session-id u1))
    (ok session-id)
  )
)

;; Complete a therapy session
(define-public (complete-session
  (session-id uint)
  (encrypted-notes-hash (buff 32)))
  (let
    (
      (session-data (unwrap! (map-get? therapy-sessions { session-id: session-id }) err-session-not-found))
      (therapist-data (unwrap! (map-get? therapists { therapist-id: (get therapist-id session-data) }) err-invalid-therapist))
    )
    (asserts! (is-eq (get therapist-address therapist-data) tx-sender) err-invalid-therapist)
    (asserts! (is-eq (get status session-data) "scheduled") err-session-completed)
    
    (map-set therapy-sessions
      { session-id: session-id }
      (merge session-data 
        { 
          status: "completed",
          encrypted-notes-hash: (some encrypted-notes-hash)
        }
      )
    )
    
    ;; Update therapist session count
    (map-set therapists
      { therapist-id: (get therapist-id session-data) }
      (merge therapist-data 
        { total-sessions: (+ (get total-sessions therapist-data) u1) }
      )
    )
    (ok true)
  )
)

;; Rate a therapy session
(define-public (rate-session
  (session-id uint)
  (rating uint)
  (improvement-score uint))
  (let
    (
      (session-data (unwrap! (map-get? therapy-sessions { session-id: session-id }) err-session-not-found))
      (patient-data (unwrap! (map-get? patients { patient-id: (get patient-id session-data) }) err-invalid-patient))
    )
    (asserts! (is-eq (get patient-address patient-data) tx-sender) err-invalid-patient)
    (asserts! (is-eq (get status session-data) "completed") err-session-not-found)
    (asserts! (and (>= rating u1) (<= rating u5)) err-insufficient-rating)
    
    (map-set session-ratings
      { session-id: session-id }
      {
        patient-rating: (some rating),
        therapist-rating: none,
        improvement-score: (some improvement-score)
      }
    )
    
    ;; Update therapist average rating
    (let
      (
        (therapist-data (unwrap-panic (map-get? therapists { therapist-id: (get therapist-id session-data) })))
        (current-rating (get rating therapist-data))
        (total-sessions (get total-sessions therapist-data))
        (new-average (/ (+ (* current-rating (- total-sessions u1)) rating) total-sessions))
      )
      (map-set therapists
        { therapist-id: (get therapist-id session-data) }
        (merge therapist-data { rating: new-average })
      )
    )
    (ok true)
  )
)

;; Read-only Functions

;; Get therapist details
(define-read-only (get-therapist (therapist-id uint))
  (map-get? therapists { therapist-id: therapist-id })
)

;; Get patient details (limited for privacy)
(define-read-only (get-patient-public (patient-id uint))
  (match (map-get? patients { patient-id: patient-id })
    patient-data
    (some {
      preferred-specialization: (get preferred-specialization patient-data),
      is-active: (get is-active patient-data)
    })
    none
  )
)

;; Get session details
(define-read-only (get-session (session-id uint))
  (map-get? therapy-sessions { session-id: session-id })
)

;; Get available therapists by specialization
(define-read-only (get-available-therapists (specialization (string-ascii 100)))
  (ok "Use off-chain indexing for complex queries")
)

;; Get session rating
(define-read-only (get-session-rating (session-id uint))
  (map-get? session-ratings { session-id: session-id })
)

;; Get therapist credentials
(define-read-only (get-therapist-credentials (therapist-id uint))
  (map-get? therapist-credentials { therapist-id: therapist-id })
)

