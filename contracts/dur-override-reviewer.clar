;; title: dur-override-reviewer
;; version: 1.0.0
;; summary: Document override reasons, review appropriateness, identify alert fatigue, optimize system rules, and improve clinical decision support
;; description: A clinical decision support platform that documents DUR alert overrides, reviews the appropriateness
;;              of override decisions, identifies patterns indicating alert fatigue, optimizes CDSS rules based on
;;              override patterns, and improves the overall effectiveness of medication safety alerts.

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-input (err u104))
(define-constant err-already-reviewed (err u105))

;; Alert type constants
(define-constant alert-drug-interaction u1)
(define-constant alert-duplicate-therapy u2)
(define-constant alert-allergy u3)
(define-constant alert-contraindication u4)
(define-constant alert-dose-range u5)
(define-constant alert-renal-adjustment u6)
(define-constant alert-geriatric-concern u7)

;; Override review status
(define-constant review-pending u1)
(define-constant review-appropriate u2)
(define-constant review-inappropriate u3)
(define-constant review-requires-education u4)

;; Alert fatigue indicators
(define-constant fatigue-none u0)
(define-constant fatigue-moderate u1)
(define-constant fatigue-high u2)
(define-constant fatigue-critical u3)

;; Data Variables
(define-data-var override-counter uint u0)
(define-data-var review-counter uint u0)
(define-data-var rule-optimization-counter uint u0)
(define-data-var clinician-counter uint u0)

;; Data Maps

;; Map: DUR Alert Overrides
(define-map alert-overrides
  { override-id: uint }
  {
    clinician: principal,
    patient-id: (string-ascii 64),
    alert-type: uint,
    alert-message: (string-ascii 256),
    override-reason: (string-ascii 512),
    override-timestamp: uint,
    medication-ordered: (string-ascii 128),
    reviewed: bool
  }
)

;; Map: Override Reviews
(define-map override-reviews
  { review-id: uint }
  {
    override-id: uint,
    reviewer: principal,
    review-status: uint,
    review-notes: (string-ascii 512),
    reviewed-at: uint,
    requires-follow-up: bool
  }
)

;; Map: Clinician Override Statistics
(define-map clinician-statistics
  { clinician: principal }
  {
    total-overrides: uint,
    appropriate-overrides: uint,
    inappropriate-overrides: uint,
    pending-review: uint,
    alert-fatigue-level: uint,
    last-override: uint
  }
)

;; Map: Alert Type Statistics
(define-map alert-type-stats
  { alert-type: uint }
  {
    total-alerts: uint,
    total-overrides: uint,
    appropriate-overrides: uint,
    override-rate: uint,
    last-optimized: uint
  }
)

;; Map: Rule Optimizations
(define-map rule-optimizations
  { optimization-id: uint }
  {
    alert-type: uint,
    optimization-description: (string-ascii 512),
    implemented-at: uint,
    implemented-by: principal,
    expected-improvement: uint
  }
)

;; Map: Clinician Education Records
(define-map education-records
  { clinician: principal, education-index: uint }
  {
    reason: (string-ascii 256),
    scheduled-at: uint,
    completed: bool,
    completed-at: uint
  }
)

;; Public Functions

;; Document a DUR alert override
(define-public (document-override 
    (patient-id (string-ascii 64))
    (alert-type uint)
    (alert-message (string-ascii 256))
    (override-reason (string-ascii 512))
    (medication-ordered (string-ascii 128)))
  (let
    (
      (new-override-id (+ (var-get override-counter) u1))
      (clinician-stats (default-to 
        {
          total-overrides: u0,
          appropriate-overrides: u0,
          inappropriate-overrides: u0,
          pending-review: u0,
          alert-fatigue-level: fatigue-none,
          last-override: u0
        }
        (map-get? clinician-statistics { clinician: tx-sender })))
    )
    (asserts! (> (len patient-id) u0) err-invalid-input)
    (asserts! (> (len override-reason) u0) err-invalid-input)
    (asserts! (> (len medication-ordered) u0) err-invalid-input)
    (asserts! (or (is-eq alert-type alert-drug-interaction)
                  (is-eq alert-type alert-duplicate-therapy)
                  (is-eq alert-type alert-allergy)
                  (is-eq alert-type alert-contraindication)
                  (is-eq alert-type alert-dose-range)
                  (is-eq alert-type alert-renal-adjustment)
                  (is-eq alert-type alert-geriatric-concern)) err-invalid-input)
    
    ;; Record the override
    (map-set alert-overrides
      { override-id: new-override-id }
      {
        clinician: tx-sender,
        patient-id: patient-id,
        alert-type: alert-type,
        alert-message: alert-message,
        override-reason: override-reason,
        override-timestamp: block-height,
        medication-ordered: medication-ordered,
        reviewed: false
      }
    )
    
    ;; Update clinician statistics
    (map-set clinician-statistics
      { clinician: tx-sender }
      (merge clinician-stats {
        total-overrides: (+ (get total-overrides clinician-stats) u1),
        pending-review: (+ (get pending-review clinician-stats) u1),
        last-override: block-height
      })
    )
    
    ;; Update alert type statistics
    (unwrap! (update-alert-type-stats alert-type) err-invalid-input)
    
    (var-set override-counter new-override-id)
    (ok new-override-id)
  )
)

;; Review an override for appropriateness
(define-public (review-override
    (override-id uint)
    (review-status uint)
    (review-notes (string-ascii 512))
    (requires-follow-up bool))
  (let
    (
      (override-record (unwrap! (map-get? alert-overrides { override-id: override-id }) err-not-found))
      (new-review-id (+ (var-get review-counter) u1))
      (clinician (get clinician override-record))
      (clinician-stats (unwrap! (map-get? clinician-statistics { clinician: clinician }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (not (get reviewed override-record)) err-already-reviewed)
    (asserts! (or (is-eq review-status review-appropriate)
                  (is-eq review-status review-inappropriate)
                  (is-eq review-status review-requires-education)) err-invalid-input)
    
    ;; Create review record
    (map-set override-reviews
      { review-id: new-review-id }
      {
        override-id: override-id,
        reviewer: tx-sender,
        review-status: review-status,
        review-notes: review-notes,
        reviewed-at: block-height,
        requires-follow-up: requires-follow-up
      }
    )
    
    ;; Mark override as reviewed
    (map-set alert-overrides
      { override-id: override-id }
      (merge override-record { reviewed: true })
    )
    
    ;; Update clinician statistics based on review
    (map-set clinician-statistics
      { clinician: clinician }
      (merge clinician-stats {
        appropriate-overrides: (if (is-eq review-status review-appropriate)
                                   (+ (get appropriate-overrides clinician-stats) u1)
                                   (get appropriate-overrides clinician-stats)),
        inappropriate-overrides: (if (is-eq review-status review-inappropriate)
                                     (+ (get inappropriate-overrides clinician-stats) u1)
                                     (get inappropriate-overrides clinician-stats)),
        pending-review: (- (get pending-review clinician-stats) u1)
      })
    )
    
    ;; Schedule education if needed
    (if (is-eq review-status review-requires-education)
      (try! (schedule-education clinician "Override appropriateness training required"))
      true
    )
    
    (var-set review-counter new-review-id)
    (ok new-review-id)
  )
)

;; Assess and update alert fatigue level for a clinician
(define-public (assess-alert-fatigue (clinician principal))
  (let
    (
      (stats (unwrap! (map-get? clinician-statistics { clinician: clinician }) err-not-found))
      (total (get total-overrides stats))
      (inappropriate (get inappropriate-overrides stats))
      (fatigue-level (calculate-fatigue-level total inappropriate))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set clinician-statistics
      { clinician: clinician }
      (merge stats { alert-fatigue-level: fatigue-level })
    )
    (ok fatigue-level)
  )
)

;; Create a rule optimization recommendation
(define-public (optimize-rule
    (alert-type uint)
    (optimization-description (string-ascii 512))
    (expected-improvement uint))
  (let
    (
      (new-optimization-id (+ (var-get rule-optimization-counter) u1))
      (alert-stats (unwrap! (map-get? alert-type-stats { alert-type: alert-type }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> (len optimization-description) u0) err-invalid-input)
    
    (map-set rule-optimizations
      { optimization-id: new-optimization-id }
      {
        alert-type: alert-type,
        optimization-description: optimization-description,
        implemented-at: block-height,
        implemented-by: tx-sender,
        expected-improvement: expected-improvement
      }
    )
    
    ;; Update alert type stats
    (map-set alert-type-stats
      { alert-type: alert-type }
      (merge alert-stats { last-optimized: block-height })
    )
    
    (var-set rule-optimization-counter new-optimization-id)
    (ok new-optimization-id)
  )
)

;; Schedule education for a clinician
(define-public (schedule-education (clinician principal) (reason (string-ascii 256)))
  (let
    (
      (education-index u0)
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> (len reason) u0) err-invalid-input)
    
    (map-set education-records
      { clinician: clinician, education-index: education-index }
      {
        reason: reason,
        scheduled-at: block-height,
        completed: false,
        completed-at: u0
      }
    )
    (ok true)
  )
)

;; Mark education as completed
(define-public (complete-education (clinician principal) (education-index uint))
  (let
    (
      (education (unwrap! (map-get? education-records { clinician: clinician, education-index: education-index }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (not (get completed education)) err-already-exists)
    
    (map-set education-records
      { clinician: clinician, education-index: education-index }
      (merge education {
        completed: true,
        completed-at: block-height
      })
    )
    (ok true)
  )
)

;; Initialize alert type statistics (admin function)
(define-public (initialize-alert-type-stats (alert-type uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-none (map-get? alert-type-stats { alert-type: alert-type })) err-already-exists)
    
    (map-set alert-type-stats
      { alert-type: alert-type }
      {
        total-alerts: u0,
        total-overrides: u0,
        appropriate-overrides: u0,
        override-rate: u0,
        last-optimized: u0
      }
    )
    (ok true)
  )
)

;; Read-only Functions

;; Get override details
(define-read-only (get-override (override-id uint))
  (map-get? alert-overrides { override-id: override-id })
)

;; Get review details
(define-read-only (get-review (review-id uint))
  (map-get? override-reviews { review-id: review-id })
)

;; Get clinician statistics
(define-read-only (get-clinician-stats (clinician principal))
  (map-get? clinician-statistics { clinician: clinician })
)

;; Get alert type statistics
(define-read-only (get-alert-type-stats (alert-type uint))
  (map-get? alert-type-stats { alert-type: alert-type })
)

;; Get rule optimization
(define-read-only (get-rule-optimization (optimization-id uint))
  (map-get? rule-optimizations { optimization-id: optimization-id })
)

;; Get education record
(define-read-only (get-education-record (clinician principal) (education-index uint))
  (map-get? education-records { clinician: clinician, education-index: education-index })
)

;; Check if clinician has high alert fatigue
(define-read-only (has-high-alert-fatigue (clinician principal))
  (match (map-get? clinician-statistics { clinician: clinician })
    stats
      (or (is-eq (get alert-fatigue-level stats) fatigue-high)
          (is-eq (get alert-fatigue-level stats) fatigue-critical))
    false
  )
)

;; Calculate override appropriateness rate for a clinician
(define-read-only (get-appropriateness-rate (clinician principal))
  (match (map-get? clinician-statistics { clinician: clinician })
    stats
      (let
        (
          (total (get total-overrides stats))
          (appropriate (get appropriate-overrides stats))
        )
        (if (> total u0)
          (ok (/ (* appropriate u100) total))
          (ok u0)
        )
      )
    err-not-found
  )
)

;; Get override counter
(define-read-only (get-override-counter)
  (ok (var-get override-counter))
)

;; Get review counter
(define-read-only (get-review-counter)
  (ok (var-get review-counter))
)

;; Get rule optimization counter
(define-read-only (get-rule-optimization-counter)
  (ok (var-get rule-optimization-counter))
)

;; Private Functions

;; Update alert type statistics
(define-private (update-alert-type-stats (alert-type uint))
  (let
    (
      (stats (default-to
        {
          total-alerts: u0,
          total-overrides: u0,
          appropriate-overrides: u0,
          override-rate: u0,
          last-optimized: u0
        }
        (map-get? alert-type-stats { alert-type: alert-type })))
    )
    (map-set alert-type-stats
      { alert-type: alert-type }
      (merge stats {
        total-alerts: (+ (get total-alerts stats) u1),
        total-overrides: (+ (get total-overrides stats) u1)
      })
    )
    (ok true)
  )
)

;; Calculate fatigue level based on override patterns
(define-private (calculate-fatigue-level (total-overrides uint) (inappropriate-overrides uint))
  (let
    (
      (inappropriate-rate (if (> total-overrides u0)
                            (/ (* inappropriate-overrides u100) total-overrides)
                            u0))
    )
    (if (>= inappropriate-rate u50)
      fatigue-critical
      (if (>= inappropriate-rate u30)
        fatigue-high
        (if (>= inappropriate-rate u15)
          fatigue-moderate
          fatigue-none
        )
      )
    )
  )
)

