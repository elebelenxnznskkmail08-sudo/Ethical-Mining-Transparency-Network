;; conflict-free-verification
;; Digital certificates confirming genuine ethical sourcing of minerals in electronic devices
;; This contract manages certificate issuance, validation, and supply chain tracking

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-OWNER-ONLY (err u200))
(define-constant ERR-NOT-FOUND (err u201))
(define-constant ERR-ALREADY-EXISTS (err u202))
(define-constant ERR-INVALID-PARAMS (err u203))
(define-constant ERR-UNAUTHORIZED (err u204))
(define-constant ERR-CERT-REVOKED (err u205))
(define-constant ERR-CERT-EXPIRED (err u206))

;; Data structures
(define-map certificates
  { cert-id: (string-ascii 64) }
  {
    issuer: principal,
    mine-id: (string-ascii 64),
    mineral-type: (string-ascii 32),
    quantity: uint,
    extraction-date: uint,
    issue-date: uint,
    expiry-date: uint,
    status: (string-ascii 32),
    verification-hash: (string-ascii 128),
    supply-chain-steps: (list 10 (string-utf8 256)),
    current-holder: principal
  }
)

(define-map authorized-issuers
  { issuer: principal }
  {
    organization: (string-utf8 256),
    credentials: (string-utf8 512),
    authorized: bool,
    certificates-issued: uint,
    reputation-score: uint
  }
)

(define-map supply-chain-transfers
  { transfer-id: (string-ascii 64) }
  {
    cert-id: (string-ascii 64),
    from-holder: principal,
    to-holder: principal,
    transfer-date: uint,
    location: (string-utf8 256),
    processing-details: (string-utf8 256),
    verified: bool
  }
)

(define-map verification-requests
  { request-id: (string-ascii 64) }
  {
    cert-id: (string-ascii 64),
    requester: principal,
    request-date: uint,
    status: (string-ascii 32),
    verification-result: bool
  }
)

;; Data variables
(define-data-var total-certificates uint u0)
(define-data-var total-issuers uint u0)
(define-data-var total-transfers uint u0)
(define-data-var certificate-validity-period uint u52560) ;; ~1 year in blocks

;; Public functions
(define-public (authorize-issuer (issuer principal)
                                (organization (string-utf8 256))
                                (credentials (string-utf8 512)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    (asserts! (> (len organization) u0) ERR-INVALID-PARAMS)
    (ok (begin
      (map-set authorized-issuers
        { issuer: issuer }
        {
          organization: organization,
          credentials: credentials,
          authorized: true,
          certificates-issued: u0,
          reputation-score: u100
        }
      )
      (var-set total-issuers (+ (var-get total-issuers) u1))
      true
    ))
  )
)

(define-public (issue-certificate (cert-id (string-ascii 64))
                                 (mine-id (string-ascii 64))
                                 (mineral-type (string-ascii 32))
                                 (quantity uint)
                                 (extraction-date uint)
                                 (verification-hash (string-ascii 128)))
  (let ((issuer-info (unwrap! (map-get? authorized-issuers { issuer: tx-sender }) ERR-UNAUTHORIZED))
        (existing-cert (map-get? certificates { cert-id: cert-id })))
    (asserts! (is-none existing-cert) ERR-ALREADY-EXISTS)
    (asserts! (get authorized issuer-info) ERR-UNAUTHORIZED)
    (asserts! (> quantity u0) ERR-INVALID-PARAMS)
    (asserts! (> (len cert-id) u0) ERR-INVALID-PARAMS)
    (ok (begin
      (map-set certificates
        { cert-id: cert-id }
        {
          issuer: tx-sender,
          mine-id: mine-id,
          mineral-type: mineral-type,
          quantity: quantity,
          extraction-date: extraction-date,
          issue-date: burn-block-height,
          expiry-date: (+ burn-block-height (var-get certificate-validity-period)),
          status: "active",
          verification-hash: verification-hash,
          supply-chain-steps: (list),
          current-holder: tx-sender
        }
      )
      (update-issuer-stats tx-sender)
      (var-set total-certificates (+ (var-get total-certificates) u1))
      true
    ))
  )
)

(define-public (transfer-certificate (cert-id (string-ascii 64))
                                    (transfer-id (string-ascii 64))
                                    (to-holder principal)
                                    (location (string-utf8 256))
                                    (processing-details (string-utf8 256)))
  (let ((cert-info (unwrap! (map-get? certificates { cert-id: cert-id }) ERR-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get current-holder cert-info)) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status cert-info) "active") ERR-CERT-REVOKED)
    (asserts! (< burn-block-height (get expiry-date cert-info)) ERR-CERT-EXPIRED)
    (ok (begin
      (map-set supply-chain-transfers
        { transfer-id: transfer-id }
        {
          cert-id: cert-id,
          from-holder: tx-sender,
          to-holder: to-holder,
          transfer-date: burn-block-height,
          location: location,
          processing-details: processing-details,
          verified: false
        }
      )
      (map-set certificates
        { cert-id: cert-id }
        (merge cert-info {
          current-holder: to-holder,
          supply-chain-steps: (unwrap-panic (as-max-len? 
            (append (get supply-chain-steps cert-info) processing-details) u10))
        })
      )
      (var-set total-transfers (+ (var-get total-transfers) u1))
      true
    ))
  )
)

(define-public (revoke-certificate (cert-id (string-ascii 64)) (reason (string-utf8 256)))
  (let ((cert-info (unwrap! (map-get? certificates { cert-id: cert-id }) ERR-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get issuer cert-info)) ERR-UNAUTHORIZED)
    (ok (map-set certificates
      { cert-id: cert-id }
      (merge cert-info { status: "revoked" })
    ))
  )
)

(define-public (verify-certificate (cert-id (string-ascii 64)) (request-id (string-ascii 64)))
  (let ((cert-info (unwrap! (map-get? certificates { cert-id: cert-id }) ERR-NOT-FOUND))
        (is-valid (and 
          (is-eq (get status cert-info) "active")
          (< burn-block-height (get expiry-date cert-info)))))
    (ok (begin
      (map-set verification-requests
        { request-id: request-id }
        {
          cert-id: cert-id,
          requester: tx-sender,
          request-date: burn-block-height,
          status: "completed",
          verification-result: is-valid
        }
      )
      is-valid
    ))
  )
)

(define-public (verify-supply-chain-transfer (transfer-id (string-ascii 64)))
  (let ((transfer-info (unwrap! (map-get? supply-chain-transfers { transfer-id: transfer-id }) ERR-NOT-FOUND))
        (issuer-info (unwrap! (map-get? authorized-issuers { issuer: tx-sender }) ERR-UNAUTHORIZED)))
    (asserts! (get authorized issuer-info) ERR-UNAUTHORIZED)
    (ok (map-set supply-chain-transfers
      { transfer-id: transfer-id }
      (merge transfer-info { verified: true })
    ))
  )
)

;; Private functions
(define-private (update-issuer-stats (issuer principal))
  (let ((issuer-info (unwrap-panic (map-get? authorized-issuers { issuer: issuer }))))
    (map-set authorized-issuers
      { issuer: issuer }
      (merge issuer-info {
        certificates-issued: (+ (get certificates-issued issuer-info) u1)
      })
    )
  )
)

;; Read-only functions
(define-read-only (get-certificate-info (cert-id (string-ascii 64)))
  (map-get? certificates { cert-id: cert-id })
)

(define-read-only (get-issuer-info (issuer principal))
  (map-get? authorized-issuers { issuer: issuer })
)

(define-read-only (get-transfer-info (transfer-id (string-ascii 64)))
  (map-get? supply-chain-transfers { transfer-id: transfer-id })
)

(define-read-only (get-verification-request (request-id (string-ascii 64)))
  (map-get? verification-requests { request-id: request-id })
)

(define-read-only (is-certificate-valid (cert-id (string-ascii 64)))
  (match (map-get? certificates { cert-id: cert-id })
    cert-data (and 
      (is-eq (get status cert-data) "active")
      (< burn-block-height (get expiry-date cert-data)))
    false
  )
)

(define-read-only (get-certificate-supply-chain (cert-id (string-ascii 64)))
  (match (map-get? certificates { cert-id: cert-id })
    cert-data (some (get supply-chain-steps cert-data))
    none
  )
)

(define-read-only (get-total-certificates)
  (var-get total-certificates)
)

(define-read-only (get-total-issuers)
  (var-get total-issuers)
)

(define-read-only (get-total-transfers)
  (var-get total-transfers)
)

(define-read-only (get-certificate-current-holder (cert-id (string-ascii 64)))
  (match (map-get? certificates { cert-id: cert-id })
    cert-data (some (get current-holder cert-data))
    none
  )
)

