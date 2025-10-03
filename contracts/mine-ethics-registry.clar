;; mine-ethics-registry
;; Track conflict-free mining practices and community impact from extraction to processing
;; This contract manages the registration and certification of ethical mining operations

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-OWNER-ONLY (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-ALREADY-EXISTS (err u102))
(define-constant ERR-INVALID-PARAMS (err u103))
(define-constant ERR-UNAUTHORIZED (err u104))

;; Data structures
(define-map mines
  { mine-id: (string-ascii 64) }
  {
    owner: principal,
    name: (string-utf8 256),
    location: (string-utf8 512),
    mineral-types: (list 10 (string-ascii 32)),
    certification-level: uint,
    community-impact-score: uint,
    environmental-compliance: bool,
    last-audit-date: uint,
    status: (string-ascii 32)
  }
)

(define-map auditors
  { auditor: principal }
  {
    name: (string-utf8 256),
    credentials: (string-utf8 512),
    authorized: bool,
    audit-count: uint
  }
)

(define-map audit-reports
  { report-id: (string-ascii 64) }
  {
    mine-id: (string-ascii 64),
    auditor: principal,
    audit-date: uint,
    environmental-score: uint,
    community-score: uint,
    ethical-score: uint,
    violations: (list 5 (string-utf8 256)),
    recommendations: (string-utf8 1024)
  }
)

;; Data variables
(define-data-var total-mines uint u0)
(define-data-var total-auditors uint u0)
(define-data-var total-reports uint u0)

;; Public functions
(define-public (register-mine (mine-id (string-ascii 64)) 
                              (name (string-utf8 256))
                              (location (string-utf8 512))
                              (mineral-types (list 10 (string-ascii 32))))
  (let ((existing-mine (map-get? mines { mine-id: mine-id })))
    (asserts! (is-none existing-mine) ERR-ALREADY-EXISTS)
    (asserts! (> (len mine-id) u0) ERR-INVALID-PARAMS)
    (asserts! (> (len name) u0) ERR-INVALID-PARAMS)
    (ok (begin
      (map-set mines
        { mine-id: mine-id }
        {
          owner: tx-sender,
          name: name,
          location: location,
          mineral-types: mineral-types,
          certification-level: u0,
          community-impact-score: u0,
          environmental-compliance: false,
          last-audit-date: u0,
          status: "pending"
        }
      )
      (var-set total-mines (+ (var-get total-mines) u1))
      true
    ))
  )
)

(define-public (authorize-auditor (auditor principal)
                                  (name (string-utf8 256))
                                  (credentials (string-utf8 512)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    (asserts! (> (len name) u0) ERR-INVALID-PARAMS)
    (ok (begin
      (map-set auditors
        { auditor: auditor }
        {
          name: name,
          credentials: credentials,
          authorized: true,
          audit-count: u0
        }
      )
      (var-set total-auditors (+ (var-get total-auditors) u1))
      true
    ))
  )
)

(define-public (submit-audit-report (report-id (string-ascii 64))
                                   (mine-id (string-ascii 64))
                                   (environmental-score uint)
                                   (community-score uint)
                                   (ethical-score uint)
                                   (violations (list 5 (string-utf8 256)))
                                   (recommendations (string-utf8 1024)))
  (let ((auditor-info (unwrap! (map-get? auditors { auditor: tx-sender }) ERR-UNAUTHORIZED))
        (mine-info (unwrap! (map-get? mines { mine-id: mine-id }) ERR-NOT-FOUND)))
    (asserts! (get authorized auditor-info) ERR-UNAUTHORIZED)
    (asserts! (<= environmental-score u100) ERR-INVALID-PARAMS)
    (asserts! (<= community-score u100) ERR-INVALID-PARAMS)
    (asserts! (<= ethical-score u100) ERR-INVALID-PARAMS)
    (ok (begin
      (map-set audit-reports
        { report-id: report-id }
        {
          mine-id: mine-id,
          auditor: tx-sender,
          audit-date: burn-block-height,
          environmental-score: environmental-score,
          community-score: community-score,
          ethical-score: ethical-score,
          violations: violations,
          recommendations: recommendations
        }
      )
      (update-mine-certification mine-id environmental-score community-score ethical-score)
      (var-set total-reports (+ (var-get total-reports) u1))
      true
    ))
  )
)

(define-public (update-mine-status (mine-id (string-ascii 64)) (new-status (string-ascii 32)))
  (let ((mine-info (unwrap! (map-get? mines { mine-id: mine-id }) ERR-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get owner mine-info)) ERR-UNAUTHORIZED)
    (ok (map-set mines
      { mine-id: mine-id }
      (merge mine-info { status: new-status })
    ))
  )
)

;; Private functions
(define-private (update-mine-certification (mine-id (string-ascii 64))
                                          (env-score uint)
                                          (comm-score uint)
                                          (eth-score uint))
  (let ((mine-info (unwrap-panic (map-get? mines { mine-id: mine-id })))
        (avg-score (/ (+ env-score comm-score eth-score) u3))
        (cert-level (if (>= avg-score u80) u3
                       (if (>= avg-score u60) u2
                          (if (>= avg-score u40) u1 u0))))
        (compliant (>= env-score u70)))
    (map-set mines
      { mine-id: mine-id }
      (merge mine-info {
        certification-level: cert-level,
        community-impact-score: avg-score,
        environmental-compliance: compliant,
        last-audit-date: burn-block-height,
        status: (if (>= avg-score u60) "certified" "non-compliant")
      })
    )
  )
)

;; Read-only functions
(define-read-only (get-mine-info (mine-id (string-ascii 64)))
  (map-get? mines { mine-id: mine-id })
)

(define-read-only (get-auditor-info (auditor principal))
  (map-get? auditors { auditor: auditor })
)

(define-read-only (get-audit-report (report-id (string-ascii 64)))
  (map-get? audit-reports { report-id: report-id })
)

(define-read-only (get-total-mines)
  (var-get total-mines)
)

(define-read-only (get-total-auditors)
  (var-get total-auditors)
)

(define-read-only (get-total-reports)
  (var-get total-reports)
)

(define-read-only (is-mine-certified (mine-id (string-ascii 64)))
  (match (map-get? mines { mine-id: mine-id })
    mine-data (>= (get certification-level mine-data) u2)
    false
  )
)

(define-read-only (get-mine-certification-level (mine-id (string-ascii 64)))
  (match (map-get? mines { mine-id: mine-id })
    mine-data (some (get certification-level mine-data))
    none
  )
)

