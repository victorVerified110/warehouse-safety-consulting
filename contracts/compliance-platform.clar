(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-invalid-status (err u103))

(define-map hazard-assessments
  { assessment-id: uint }
  {
    warehouse-id: (string-ascii 50),
    inspector: principal,
    hazard-type: (string-ascii 100),
    severity-level: uint,
    status: (string-ascii 20),
    assessment-date: uint,
    resolution-date: (optional uint)
  }
)

(define-map training-programs
  { program-id: uint }
  {
    program-name: (string-ascii 100),
    trainer: principal,
    required-frequency: uint,
    created-at: uint,
    active: bool
  }
)

(define-map employee-training
  { employee: principal, program-id: uint }
  {
    completion-date: uint,
    expiry-date: uint,
    certificate-issued: bool
  }
)

(define-map safety-audits
  { audit-id: uint }
  {
    warehouse-id: (string-ascii 50),
    auditor: principal,
    audit-date: uint,
    compliance-score: uint,
    findings-count: uint,
    passed: bool
  }
)

(define-data-var assessment-nonce uint u0)
(define-data-var program-nonce uint u0)
(define-data-var audit-nonce uint u0)

(define-public (create-hazard-assessment (warehouse-id (string-ascii 50)) (hazard-type (string-ascii 100)) (severity-level uint))
  (let
    (
      (assessment-id (+ (var-get assessment-nonce) u1))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set hazard-assessments
      { assessment-id: assessment-id }
      {
        warehouse-id: warehouse-id,
        inspector: tx-sender,
        hazard-type: hazard-type,
        severity-level: severity-level,
        status: "open",
        assessment-date: burn-block-height,
        resolution-date: none
      }
    )
    (var-set assessment-nonce assessment-id)
    (ok assessment-id)
  )
)

(define-public (update-assessment-status (assessment-id uint) (new-status (string-ascii 20)))
  (let
    (
      (assessment (unwrap! (map-get? hazard-assessments { assessment-id: assessment-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set hazard-assessments
      { assessment-id: assessment-id }
      (merge assessment {
        status: new-status,
        resolution-date: (if (is-eq new-status "resolved") (some burn-block-height) none)
      })
    )
    (ok true)
  )
)

(define-public (create-training-program (program-name (string-ascii 100)) (required-frequency uint))
  (let
    (
      (program-id (+ (var-get program-nonce) u1))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set training-programs
      { program-id: program-id }
      {
        program-name: program-name,
        trainer: tx-sender,
        required-frequency: required-frequency,
        created-at: burn-block-height,
        active: true
      }
    )
    (var-set program-nonce program-id)
    (ok program-id)
  )
)

(define-public (record-training-completion (employee principal) (program-id uint) (expiry-date uint))
  (let
    (
      (program (unwrap! (map-get? training-programs { program-id: program-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (get active program) err-invalid-status)
    (map-set employee-training
      { employee: employee, program-id: program-id }
      {
        completion-date: burn-block-height,
        expiry-date: expiry-date,
        certificate-issued: true
      }
    )
    (ok true)
  )
)

(define-public (conduct-safety-audit (warehouse-id (string-ascii 50)) (compliance-score uint) (findings-count uint))
  (let
    (
      (audit-id (+ (var-get audit-nonce) u1))
      (passed (>= compliance-score u80))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set safety-audits
      { audit-id: audit-id }
      {
        warehouse-id: warehouse-id,
        auditor: tx-sender,
        audit-date: burn-block-height,
        compliance-score: compliance-score,
        findings-count: findings-count,
        passed: passed
      }
    )
    (var-set audit-nonce audit-id)
    (ok audit-id)
  )
)

(define-read-only (get-assessment (assessment-id uint))
  (map-get? hazard-assessments { assessment-id: assessment-id })
)

(define-read-only (get-training-program (program-id uint))
  (map-get? training-programs { program-id: program-id })
)

(define-read-only (get-employee-training (employee principal) (program-id uint))
  (map-get? employee-training { employee: employee, program-id: program-id })
)

(define-read-only (get-audit (audit-id uint))
  (map-get? safety-audits { audit-id: audit-id })
)
