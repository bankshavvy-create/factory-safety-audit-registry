;; title: factory_safety_audit_registry
;; version: 1.0.0
;; summary: Smart contract for Factory Safety Audit Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-AUDIT-FAILED u422)

(define-constant CONTRACT-OWNER tx-sender)

(define-map audits
  { factory-id: (string-ascii 50) }
  {
    factory-name: (string-ascii 100),
    last-audit-date: uint,
    safety-score: uint,
    status: (string-ascii 23),
    auditor: principal,
    compliance-issues: uint
  }
)

(define-map audit-history
  { factory-id: (string-ascii 50), audit-index: uint }
  {
    audit-date: uint,
    safety-score: uint,
    issues-found: uint,
    auditor: principal
  }
)

(define-data-var audit-counter uint u0)

(define-public (register-factory (factory-id (string-ascii 50)) (factory-name (string-ascii 100)))
  (begin
    (asserts! (> (len factory-id) u0) (err ERR-INVALID-INPUT))
    (asserts! (is-none (map-get? audits { factory-id: factory-id })) (err ERR-ALREADY-EXISTS))
    (map-set audits
      { factory-id: factory-id }
      {
        factory-name: factory-name,
        last-audit-date: u0,
        safety-score: u0,
        status: "pending",
        auditor: tx-sender,
        compliance-issues: u0
      }
    )
    (ok true)
  )
)

(define-public (submit-audit (factory-id (string-ascii 50)) (safety-score uint) (issues-found uint))
  (begin
    (asserts! (<= safety-score u100) (err ERR-INVALID-INPUT))
    (let ((audit-record (map-get? audits { factory-id: factory-id })))
      (asserts! (is-some audit-record) (err ERR-NOT-FOUND))
      (let ((current-audit (unwrap! audit-record (err ERR-NOT-FOUND))))
        (map-set audits
          { factory-id: factory-id }
          {
            factory-name: (get factory-name current-audit),
            last-audit-date: burn-block-height,
            safety-score: safety-score,
            status: (if (>= safety-score u70) "compliant" "non-compliant"),
            auditor: tx-sender,
            compliance-issues: issues-found
          }
        )
        (map-set audit-history
          { factory-id: factory-id, audit-index: (var-get audit-counter) }
          {
            audit-date: burn-block-height,
            safety-score: safety-score,
            issues-found: issues-found,
            auditor: tx-sender
          }
        )
        (var-set audit-counter (+ (var-get audit-counter) u1))
        (ok true)
      )
    )
  )
)

(define-public (remediate-issues (factory-id (string-ascii 50)) (issues-resolved uint))
  (let ((audit-record (map-get? audits { factory-id: factory-id })))
    (asserts! (is-some audit-record) (err ERR-NOT-FOUND))
    (let ((current-audit (unwrap! audit-record (err ERR-NOT-FOUND))))
      (asserts! (> (get compliance-issues current-audit) u0) (err ERR-INVALID-INPUT))
      (map-set audits
        { factory-id: factory-id }
        {
          factory-name: (get factory-name current-audit),
          last-audit-date: (get last-audit-date current-audit),
          safety-score: (get safety-score current-audit),
          status: "remediation-in-progress",
          auditor: (get auditor current-audit),
          compliance-issues: (if (> (get compliance-issues current-audit) issues-resolved)
            (- (get compliance-issues current-audit) issues-resolved)
            u0)
        }
      )
      (ok true)
    )
  )
)

(define-read-only (get-factory-audit (factory-id (string-ascii 50)))
  (map-get? audits { factory-id: factory-id })
)

(define-read-only (get-audit-history (factory-id (string-ascii 50)) (audit-index uint))
  (map-get? audit-history { factory-id: factory-id, audit-index: audit-index })
)

(define-read-only (is-factory-compliant (factory-id (string-ascii 50)))
  (let ((audit-record (map-get? audits { factory-id: factory-id })))
    (if (is-some audit-record)
      (ok (>= (get safety-score (unwrap! audit-record (err ERR-NOT-FOUND))) u70))
      (err ERR-NOT-FOUND)
    )
  )
)
