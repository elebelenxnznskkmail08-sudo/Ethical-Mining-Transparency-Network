;; mining-violation-reporting
;; Anonymous reporting of child labor, environmental damage, or certification manipulation
;; This contract provides a secure whistleblower system for mining ethics violations

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-OWNER-ONLY (err u300))
(define-constant ERR-NOT-FOUND (err u301))
(define-constant ERR-ALREADY-EXISTS (err u302))
(define-constant ERR-INVALID-PARAMS (err u303))
(define-constant ERR-UNAUTHORIZED (err u304))
(define-constant ERR-INVALID-STATUS (err u305))

;; Data structures
(define-map violation-reports
  { report-id: (string-ascii 64) }
  {
    reporter-hash: (string-ascii 128),
    mine-id: (string-ascii 64),
    violation-type: (string-ascii 32),
    severity-level: uint,
    description: (string-utf8 1024),
    evidence-hash: (string-ascii 128),
    report-date: uint,
    status: (string-ascii 32),
    investigation-assigned: bool,
    investigator: (optional principal),
    investigation-notes: (optional (string-utf8 512)),
    resolution-date: (optional uint),
    verified: bool
  }
)

(define-map investigators
  { investigator: principal }
  {
    name: (string-utf8 256),
    organization: (string-utf8 256),
    credentials: (string-utf8 512),
    authorized: bool,
    cases-handled: uint,
    success-rate: uint
  }
)

(define-map investigation-evidence
  { evidence-id: (string-ascii 64) }
  {
    report-id: (string-ascii 64),
    investigator: principal,
    evidence-type: (string-ascii 32),
    evidence-hash: (string-ascii 128),
    description: (string-utf8 512),
    submission-date: uint,
    verified: bool
  }
)

(define-map resolution-actions
  { action-id: (string-ascii 64) }
  {
    report-id: (string-ascii 64),
    action-type: (string-ascii 32),
    action-description: (string-utf8 512),
    responsible-party: principal,
    deadline: uint,
    completion-status: (string-ascii 32),
    completion-date: (optional uint)
  }
)

;; Data variables
(define-data-var total-reports uint u0)
(define-data-var total-investigators uint u0)
(define-data-var total-evidence uint u0)
(define-data-var total-resolved uint u0)
(define-data-var whistleblower-protection bool true)

;; Public functions
(define-public (submit-violation-report (report-id (string-ascii 64))
                                       (reporter-hash (string-ascii 128))
                                       (mine-id (string-ascii 64))
                                       (violation-type (string-ascii 32))
                                       (severity-level uint)
                                       (description (string-utf8 1024))
                                       (evidence-hash (string-ascii 128)))
  (let ((existing-report (map-get? violation-reports { report-id: report-id })))
    (asserts! (is-none existing-report) ERR-ALREADY-EXISTS)
    (asserts! (> (len report-id) u0) ERR-INVALID-PARAMS)
    (asserts! (> (len mine-id) u0) ERR-INVALID-PARAMS)
    (asserts! (<= severity-level u5) ERR-INVALID-PARAMS)
    (asserts! (> severity-level u0) ERR-INVALID-PARAMS)
    (ok (begin
      (map-set violation-reports
        { report-id: report-id }
        {
          reporter-hash: reporter-hash,
          mine-id: mine-id,
          violation-type: violation-type,
          severity-level: severity-level,
          description: description,
          evidence-hash: evidence-hash,
          report-date: burn-block-height,
          status: "submitted",
          investigation-assigned: false,
          investigator: none,
          investigation-notes: none,
          resolution-date: none,
          verified: false
        }
      )
      (var-set total-reports (+ (var-get total-reports) u1))
      true
    ))
  )
)

(define-public (authorize-investigator (investigator principal)
                                      (name (string-utf8 256))
                                      (organization (string-utf8 256))
                                      (credentials (string-utf8 512)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    (asserts! (> (len name) u0) ERR-INVALID-PARAMS)
    (ok (begin
      (map-set investigators
        { investigator: investigator }
        {
          name: name,
          organization: organization,
          credentials: credentials,
          authorized: true,
          cases-handled: u0,
          success-rate: u100
        }
      )
      (var-set total-investigators (+ (var-get total-investigators) u1))
      true
    ))
  )
)

(define-public (assign-investigation (report-id (string-ascii 64)) (investigator principal))
  (let ((report-info (unwrap! (map-get? violation-reports { report-id: report-id }) ERR-NOT-FOUND))
        (investigator-info (unwrap! (map-get? investigators { investigator: investigator }) ERR-UNAUTHORIZED)))
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    (asserts! (get authorized investigator-info) ERR-UNAUTHORIZED)
    (asserts! (not (get investigation-assigned report-info)) ERR-INVALID-STATUS)
    (ok (map-set violation-reports
      { report-id: report-id }
      (merge report-info {
        investigation-assigned: true,
        investigator: (some investigator),
        status: "under-investigation"
      })
    ))
  )
)

(define-public (submit-investigation-evidence (evidence-id (string-ascii 64))
                                             (report-id (string-ascii 64))
                                             (evidence-type (string-ascii 32))
                                             (evidence-hash (string-ascii 128))
                                             (description (string-utf8 512)))
  (let ((report-info (unwrap! (map-get? violation-reports { report-id: report-id }) ERR-NOT-FOUND))
        (investigator-info (unwrap! (map-get? investigators { investigator: tx-sender }) ERR-UNAUTHORIZED)))
    (asserts! (get authorized investigator-info) ERR-UNAUTHORIZED)
    (asserts! (is-some (get investigator report-info)) ERR-UNAUTHORIZED)
    (asserts! (is-eq tx-sender (unwrap-panic (get investigator report-info))) ERR-UNAUTHORIZED)
    (ok (begin
      (map-set investigation-evidence
        { evidence-id: evidence-id }
        {
          report-id: report-id,
          investigator: tx-sender,
          evidence-type: evidence-type,
          evidence-hash: evidence-hash,
          description: description,
          submission-date: burn-block-height,
          verified: false
        }
      )
      (var-set total-evidence (+ (var-get total-evidence) u1))
      true
    ))
  )
)

(define-public (update-investigation-status (report-id (string-ascii 64))
                                           (investigation-notes (string-utf8 512))
                                           (verified bool))
  (let ((report-info (unwrap! (map-get? violation-reports { report-id: report-id }) ERR-NOT-FOUND)))
    (asserts! (is-some (get investigator report-info)) ERR-UNAUTHORIZED)
    (asserts! (is-eq tx-sender (unwrap-panic (get investigator report-info))) ERR-UNAUTHORIZED)
    (ok (map-set violation-reports
      { report-id: report-id }
      (merge report-info {
        investigation-notes: (some investigation-notes),
        verified: verified,
        status: (if verified "verified" "unsubstantiated")
      })
    ))
  )
)

(define-public (create-resolution-action (action-id (string-ascii 64))
                                        (report-id (string-ascii 64))
                                        (action-type (string-ascii 32))
                                        (action-description (string-utf8 512))
                                        (responsible-party principal)
                                        (deadline uint))
  (let ((report-info (unwrap! (map-get? violation-reports { report-id: report-id }) ERR-NOT-FOUND)))
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    (asserts! (get verified report-info) ERR-INVALID-STATUS)
    (ok (begin
      (map-set resolution-actions
        { action-id: action-id }
        {
          report-id: report-id,
          action-type: action-type,
          action-description: action-description,
          responsible-party: responsible-party,
          deadline: deadline,
          completion-status: "pending",
          completion-date: none
        }
      )
      true
    ))
  )
)

(define-public (complete-resolution-action (action-id (string-ascii 64)))
  (let ((action-info (unwrap! (map-get? resolution-actions { action-id: action-id }) ERR-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get responsible-party action-info)) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get completion-status action-info) "pending") ERR-INVALID-STATUS)
    (ok (begin
      (map-set resolution-actions
        { action-id: action-id }
        (merge action-info {
          completion-status: "completed",
          completion-date: (some burn-block-height)
        })
      )
      (update-report-resolution (get report-id action-info))
      true
    ))
  )
)

;; Private functions
(define-private (update-report-resolution (report-id (string-ascii 64)))
  (let ((report-info (unwrap-panic (map-get? violation-reports { report-id: report-id }))))
    (map-set violation-reports
      { report-id: report-id }
      (merge report-info {
        status: "resolved",
        resolution-date: (some burn-block-height)
      })
    )
    (var-set total-resolved (+ (var-get total-resolved) u1))
  )
)

;; Read-only functions
(define-read-only (get-violation-report (report-id (string-ascii 64)))
  (map-get? violation-reports { report-id: report-id })
)

(define-read-only (get-investigator-info (investigator principal))
  (map-get? investigators { investigator: investigator })
)

(define-read-only (get-investigation-evidence (evidence-id (string-ascii 64)))
  (map-get? investigation-evidence { evidence-id: evidence-id })
)

(define-read-only (get-resolution-action (action-id (string-ascii 64)))
  (map-get? resolution-actions { action-id: action-id })
)

(define-read-only (get-report-status (report-id (string-ascii 64)))
  (match (map-get? violation-reports { report-id: report-id })
    report-data (some (get status report-data))
    none
  )
)

(define-read-only (is-report-verified (report-id (string-ascii 64)))
  (match (map-get? violation-reports { report-id: report-id })
    report-data (get verified report-data)
    false
  )
)

(define-read-only (get-total-reports)
  (var-get total-reports)
)

(define-read-only (get-total-investigators)
  (var-get total-investigators)
)

(define-read-only (get-total-evidence)
  (var-get total-evidence)
)

(define-read-only (get-total-resolved)
  (var-get total-resolved)
)

(define-read-only (get-whistleblower-protection-status)
  (var-get whistleblower-protection)
)

