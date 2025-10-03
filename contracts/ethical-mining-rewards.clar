;; ethical-mining-rewards
;; Token incentives for mines maintaining ethical standards and community development programs
;; This contract manages reward distribution and performance-based incentives

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-OWNER-ONLY (err u400))
(define-constant ERR-NOT-FOUND (err u401))
(define-constant ERR-ALREADY-EXISTS (err u402))
(define-constant ERR-INVALID-PARAMS (err u403))
(define-constant ERR-UNAUTHORIZED (err u404))
(define-constant ERR-INSUFFICIENT-FUNDS (err u405))
(define-constant ERR-REWARD-CLAIMED (err u406))

;; Token definition (SIP-010)
(define-fungible-token ethical-mining-token)

;; Data structures
(define-map mining-participants
  { participant: principal }
  {
    mine-id: (string-ascii 64),
    registration-date: uint,
    total-rewards-earned: uint,
    last-reward-date: uint,
    performance-score: uint,
    community-contribution-score: uint,
    environmental-compliance-score: uint,
    sustainability-initiatives: uint,
    active: bool
  }
)

(define-map reward-pools
  { pool-id: (string-ascii 64) }
  {
    pool-name: (string-utf8 256),
    total-allocation: uint,
    distributed-amount: uint,
    reward-criteria: (string-utf8 512),
    minimum-score-required: uint,
    reward-per-unit: uint,
    pool-active: bool,
    distribution-period: uint
  }
)

(define-map reward-claims
  { claim-id: (string-ascii 64) }
  {
    participant: principal,
    pool-id: (string-ascii 64),
    reward-amount: uint,
    claim-date: uint,
    performance-metrics: (string-utf8 512),
    verification-status: (string-ascii 32),
    approved: bool,
    distributed: bool
  }
)

(define-map community-projects
  { project-id: (string-ascii 64) }
  {
    project-name: (string-utf8 256),
    description: (string-utf8 1024),
    funding-required: uint,
    funding-received: uint,
    project-status: (string-ascii 32),
    beneficiary-mine: (string-ascii 64),
    impact-metrics: (string-utf8 512),
    completion-date: (optional uint)
  }
)

(define-map performance-metrics
  { metric-id: (string-ascii 64) }
  {
    participant: principal,
    metric-type: (string-ascii 32),
    metric-value: uint,
    measurement-date: uint,
    verified: bool,
    verifier: (optional principal)
  }
)

;; Data variables
(define-data-var total-participants uint u0)
(define-data-var total-rewards-distributed uint u0)
(define-data-var total-community-funding uint u0)
(define-data-var reward-token-supply uint u1000000000) ;; 1 billion tokens
(define-data-var min-performance-threshold uint u70)

;; Public functions
(define-public (register-mining-participant (mine-id (string-ascii 64)))
  (let ((existing-participant (map-get? mining-participants { participant: tx-sender })))
    (asserts! (is-none existing-participant) ERR-ALREADY-EXISTS)
    (asserts! (> (len mine-id) u0) ERR-INVALID-PARAMS)
    (ok (begin
      (map-set mining-participants
        { participant: tx-sender }
        {
          mine-id: mine-id,
          registration-date: burn-block-height,
          total-rewards-earned: u0,
          last-reward-date: u0,
          performance-score: u50,
          community-contribution-score: u0,
          environmental-compliance-score: u0,
          sustainability-initiatives: u0,
          active: true
        }
      )
      (var-set total-participants (+ (var-get total-participants) u1))
      true
    ))
  )
)

(define-public (create-reward-pool (pool-id (string-ascii 64))
                                  (pool-name (string-utf8 256))
                                  (total-allocation uint)
                                  (reward-criteria (string-utf8 512))
                                  (minimum-score-required uint)
                                  (reward-per-unit uint)
                                  (distribution-period uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    (asserts! (> total-allocation u0) ERR-INVALID-PARAMS)
    (asserts! (> reward-per-unit u0) ERR-INVALID-PARAMS)
    (ok (begin
      (map-set reward-pools
        { pool-id: pool-id }
        {
          pool-name: pool-name,
          total-allocation: total-allocation,
          distributed-amount: u0,
          reward-criteria: reward-criteria,
          minimum-score-required: minimum-score-required,
          reward-per-unit: reward-per-unit,
          pool-active: true,
          distribution-period: distribution-period
        }
      )
      (try! (ft-mint? ethical-mining-token total-allocation (as-contract tx-sender)))
      true
    ))
  )
)

(define-public (submit-performance-metrics (metric-id (string-ascii 64))
                                          (metric-type (string-ascii 32))
                                          (metric-value uint))
  (let ((participant-info (unwrap! (map-get? mining-participants { participant: tx-sender }) ERR-UNAUTHORIZED)))
    (asserts! (get active participant-info) ERR-UNAUTHORIZED)
    (asserts! (> metric-value u0) ERR-INVALID-PARAMS)
    (ok (begin
      (map-set performance-metrics
        { metric-id: metric-id }
        {
          participant: tx-sender,
          metric-type: metric-type,
          metric-value: metric-value,
          measurement-date: burn-block-height,
          verified: false,
          verifier: none
        }
      )
      (update-participant-scores tx-sender metric-type metric-value)
      true
    ))
  )
)

(define-public (claim-reward (claim-id (string-ascii 64))
                            (pool-id (string-ascii 64))
                            (performance-metrics-summary (string-utf8 512)))
  (let ((participant-info (unwrap! (map-get? mining-participants { participant: tx-sender }) ERR-UNAUTHORIZED))
        (pool-info (unwrap! (map-get? reward-pools { pool-id: pool-id }) ERR-NOT-FOUND))
        (reward-amount (calculate-reward-amount tx-sender pool-id)))
    (asserts! (get active participant-info) ERR-UNAUTHORIZED)
    (asserts! (get pool-active pool-info) ERR-INVALID-PARAMS)
    (asserts! (>= (get performance-score participant-info) (get minimum-score-required pool-info)) ERR-UNAUTHORIZED)
    (asserts! (> reward-amount u0) ERR-INSUFFICIENT-FUNDS)
    (ok (begin
      (map-set reward-claims
        { claim-id: claim-id }
        {
          participant: tx-sender,
          pool-id: pool-id,
          reward-amount: reward-amount,
          claim-date: burn-block-height,
          performance-metrics: performance-metrics-summary,
          verification-status: "pending",
          approved: false,
          distributed: false
        }
      )
      true
    ))
  )
)

(define-public (approve-reward-claim (claim-id (string-ascii 64)))
  (let ((claim-info (unwrap! (map-get? reward-claims { claim-id: claim-id }) ERR-NOT-FOUND))
        (pool-info (unwrap! (map-get? reward-pools { pool-id: (get pool-id claim-info) }) ERR-NOT-FOUND)))
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    (asserts! (not (get approved claim-info)) ERR-REWARD-CLAIMED)
    (ok (begin
      (map-set reward-claims
        { claim-id: claim-id }
        (merge claim-info {
          verification-status: "approved",
          approved: true
        })
      )
      (try! (distribute-reward claim-id))
      true
    ))
  )
)

(define-public (fund-community-project (project-id (string-ascii 64))
                                      (funding-amount uint))
  (let ((project-info (unwrap! (map-get? community-projects { project-id: project-id }) ERR-NOT-FOUND))
        (participant-info (unwrap! (map-get? mining-participants { participant: tx-sender }) ERR-UNAUTHORIZED)))
    (asserts! (get active participant-info) ERR-UNAUTHORIZED)
    (asserts! (>= (ft-get-balance ethical-mining-token tx-sender) funding-amount) ERR-INSUFFICIENT-FUNDS)
    (ok (begin
      (try! (ft-transfer? ethical-mining-token funding-amount tx-sender (as-contract tx-sender)))
      (map-set community-projects
        { project-id: project-id }
        (merge project-info {
          funding-received: (+ (get funding-received project-info) funding-amount)
        })
      )
      (var-set total-community-funding (+ (var-get total-community-funding) funding-amount))
      true
    ))
  )
)

(define-public (create-community-project (project-id (string-ascii 64))
                                        (project-name (string-utf8 256))
                                        (description (string-utf8 1024))
                                        (funding-required uint)
                                        (beneficiary-mine (string-ascii 64)))
  (let ((participant-info (unwrap! (map-get? mining-participants { participant: tx-sender }) ERR-UNAUTHORIZED)))
    (asserts! (get active participant-info) ERR-UNAUTHORIZED)
    (asserts! (> funding-required u0) ERR-INVALID-PARAMS)
    (ok (begin
      (map-set community-projects
        { project-id: project-id }
        {
          project-name: project-name,
          description: description,
          funding-required: funding-required,
          funding-received: u0,
          project-status: "open",
          beneficiary-mine: beneficiary-mine,
          impact-metrics: u"",
          completion-date: none
        }
      )
      true
    ))
  )
)

;; Private functions
(define-private (calculate-reward-amount (participant principal) (pool-id (string-ascii 64)))
  (let ((participant-info (unwrap-panic (map-get? mining-participants { participant: participant })))
        (pool-info (unwrap-panic (map-get? reward-pools { pool-id: pool-id })))
        (performance-multiplier (/ (get performance-score participant-info) u100)))
    (* (get reward-per-unit pool-info) performance-multiplier)
  )
)

(define-private (update-participant-scores (participant principal) (metric-type (string-ascii 32)) (metric-value uint))
  (let ((participant-info (unwrap-panic (map-get? mining-participants { participant: participant }))))
    (map-set mining-participants
      { participant: participant }
      (if (is-eq metric-type "environmental")
        (merge participant-info { environmental-compliance-score: metric-value })
        (if (is-eq metric-type "community")
          (merge participant-info { community-contribution-score: metric-value })
          (if (is-eq metric-type "sustainability")
            (merge participant-info { sustainability-initiatives: metric-value })
            (merge participant-info { performance-score: (/ (+ (get performance-score participant-info) metric-value) u2) })
          )
        )
      )
    )
  )
)

(define-private (distribute-reward (claim-id (string-ascii 64)))
  (let ((claim-info (unwrap-panic (map-get? reward-claims { claim-id: claim-id })))
        (participant (get participant claim-info))
        (reward-amount (get reward-amount claim-info)))
    (begin
      (try! (as-contract (ft-transfer? ethical-mining-token reward-amount tx-sender participant)))
      (map-set reward-claims
        { claim-id: claim-id }
        (merge claim-info { distributed: true })
      )
      (update-participant-reward-history participant reward-amount)
      (var-set total-rewards-distributed (+ (var-get total-rewards-distributed) reward-amount))
      (ok true)
    )
  )
)

(define-private (update-participant-reward-history (participant principal) (reward-amount uint))
  (let ((participant-info (unwrap-panic (map-get? mining-participants { participant: participant }))))
    (map-set mining-participants
      { participant: participant }
      (merge participant-info {
        total-rewards-earned: (+ (get total-rewards-earned participant-info) reward-amount),
        last-reward-date: burn-block-height
      })
    )
  )
)

;; Read-only functions
(define-read-only (get-participant-info (participant principal))
  (map-get? mining-participants { participant: participant })
)

(define-read-only (get-reward-pool-info (pool-id (string-ascii 64)))
  (map-get? reward-pools { pool-id: pool-id })
)

(define-read-only (get-reward-claim-info (claim-id (string-ascii 64)))
  (map-get? reward-claims { claim-id: claim-id })
)

(define-read-only (get-community-project-info (project-id (string-ascii 64)))
  (map-get? community-projects { project-id: project-id })
)

(define-read-only (get-performance-metric (metric-id (string-ascii 64)))
  (map-get? performance-metrics { metric-id: metric-id })
)

(define-read-only (get-token-balance (holder principal))
  (ft-get-balance ethical-mining-token holder)
)

(define-read-only (get-total-participants)
  (var-get total-participants)
)

(define-read-only (get-total-rewards-distributed)
  (var-get total-rewards-distributed)
)

(define-read-only (get-total-community-funding)
  (var-get total-community-funding)
)

(define-read-only (get-token-supply)
  (ft-get-supply ethical-mining-token)
)

