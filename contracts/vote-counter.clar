
;; vote-counter
;; Vote counting and results management for digital elections
;; Handles real-time counting, result calculation, and audit verification

;; constants
(define-constant ERR_UNAUTHORIZED (err u8001))
(define-constant ERR_ELECTION_NOT_FOUND (err u8002))
(define-constant ERR_COUNTING_IN_PROGRESS (err u8003))
(define-constant ERR_ALREADY_FINALIZED (err u8004))
(define-constant ERR_INVALID_CANDIDATE (err u8005))
(define-constant ERR_NO_VOTES_TO_COUNT (err u8006))
(define-constant ERR_ELECTION_STILL_ACTIVE (err u8007))

(define-constant COUNT_STATUS_PENDING u0)
(define-constant COUNT_STATUS_IN_PROGRESS u1)
(define-constant COUNT_STATUS_COMPLETED u2)
(define-constant COUNT_STATUS_FINALIZED u3)

;; data vars
(define-data-var total-counts-performed uint u0)
(define-data-var total-elections-finalized uint u0)

;; election vote counts
(define-map election-counts
  { election-id: uint }
  {
    total-votes: uint,
    status: uint,
    count-start-block: uint,
    count-end-block: (optional uint),
    counted-by: principal,
    verified: bool,
    winner-candidate: (optional uint),
    winning-votes: uint,
    is-tie: bool
  }
)

;; detailed candidate results
(define-map candidate-results
  { election-id: uint, candidate-id: uint }
  {
    final-vote-count: uint,
    percentage: uint,
    rank: uint,
    verified: bool
  }
)

;; vote counting batches (for large elections)
(define-map count-batches
  { election-id: uint, batch-id: uint }
  {
    votes-in-batch: uint,
    processed: bool,
    processor: principal,
    processing-block: uint
  }
)

;; audit trail for vote counting
(define-map count-audit
  { election-id: uint }
  {
    audit-entries: (list 50 {
      action: (string-ascii 32),
      actor: principal,
      timestamp: uint,
      details: (string-ascii 64)
    })
  }
)

;; election statistics
(define-map election-stats
  { election-id: uint }
  {
    registered-voters: uint,
    actual-voters: uint,
    turnout-percentage: uint,
    invalid-votes: uint,
    total-valid-votes: uint,
    counting-duration: uint
  }
)

;; ranking and winners
(define-map final-results
  { election-id: uint }
  {
    winner: (optional uint),
    runner-up: (optional uint),
    third-place: (optional uint),
    margin-of-victory: uint,
    decisive-victory: bool,
    certified: bool,
    certification-block: (optional uint)
  }
)

;; private functions
(define-private (add-audit-entry (election-id uint) (action (string-ascii 32)) (actor principal) (details (string-ascii 64)))
  (let (
    (audit (default-to { audit-entries: (list) }
      (map-get? count-audit { election-id: election-id })
    ))
    (entries (get audit-entries audit))
    (new-entry { action: action, actor: actor, timestamp: block-height, details: details })
  )
  (map-set count-audit
    { election-id: election-id }
    { audit-entries: (unwrap-panic (as-max-len? (append entries new-entry) u50)) }
  )
  true
  )
)

(define-private (calculate-percentage (votes uint) (total uint))
  (if (is-eq total u0)
    u0
    (/ (* votes u10000) total)  ;; percentage * 100 for precision
  )
)

(define-private (determine-winner (election-id uint) (candidate1-votes uint) (candidate2-votes uint) (candidate3-votes uint))
  (let (
    (max-votes (if (> candidate1-votes candidate2-votes)
      (if (> candidate1-votes candidate3-votes) candidate1-votes candidate3-votes)
      (if (> candidate2-votes candidate3-votes) candidate2-votes candidate3-votes)
    ))
  )
  (if (is-eq candidate1-votes max-votes) 
    (some u1)
    (if (is-eq candidate2-votes max-votes)
      (some u2)
      (if (is-eq candidate3-votes max-votes)
        (some u3)
        none
      )
    )
  )
  )
)

;; public functions
(define-public (start-count (election-id uint))
  (let (
    (existing-count (map-get? election-counts { election-id: election-id }))
  )
  (asserts! (is-none existing-count) ERR_COUNTING_IN_PROGRESS)
  
  (map-set election-counts
    { election-id: election-id }
    {
      total-votes: u0,
      status: COUNT_STATUS_IN_PROGRESS,
      count-start-block: block-height,
      count-end-block: none,
      counted-by: tx-sender,
      verified: false,
      winner-candidate: none,
      winning-votes: u0,
      is-tie: false
    }
  )
  
  (add-audit-entry election-id "start-count" tx-sender "counting-started")
  (ok true)
  )
)

(define-public (record-candidate-votes (election-id uint) (candidate-id uint) (vote-count uint))
  (let (
    (count-info (unwrap! (map-get? election-counts { election-id: election-id }) ERR_ELECTION_NOT_FOUND))
  )
  (asserts! (is-eq (get counted-by count-info) tx-sender) ERR_UNAUTHORIZED)
  (asserts! (is-eq (get status count-info) COUNT_STATUS_IN_PROGRESS) ERR_ALREADY_FINALIZED)
  
  (map-set candidate-results
    { election-id: election-id, candidate-id: candidate-id }
    {
      final-vote-count: vote-count,
      percentage: u0, ;; calculated later
      rank: u0,       ;; calculated later
      verified: false
    }
  )
  
  ;; Update total votes
  (map-set election-counts
    { election-id: election-id }
    (merge count-info { total-votes: (+ (get total-votes count-info) vote-count) })
  )
  
  (add-audit-entry election-id "record-votes" tx-sender "votes-recorded")
  (ok true)
  )
)

(define-public (calculate-results (election-id uint))
  (let (
    (count-info (unwrap! (map-get? election-counts { election-id: election-id }) ERR_ELECTION_NOT_FOUND))
    (total-votes (get total-votes count-info))
    
    ;; Get vote counts for up to 3 candidates
    (candidate1-result (map-get? candidate-results { election-id: election-id, candidate-id: u1 }))
    (candidate2-result (map-get? candidate-results { election-id: election-id, candidate-id: u2 }))
    (candidate3-result (map-get? candidate-results { election-id: election-id, candidate-id: u3 }))
    
    (candidate1-votes (default-to u0 (get final-vote-count candidate1-result)))
    (candidate2-votes (default-to u0 (get final-vote-count candidate2-result)))
    (candidate3-votes (default-to u0 (get final-vote-count candidate3-result)))
    
    (winner (determine-winner election-id candidate1-votes candidate2-votes candidate3-votes))
    (max-votes (if (> candidate1-votes candidate2-votes)
      (if (> candidate1-votes candidate3-votes) candidate1-votes candidate3-votes)
      (if (> candidate2-votes candidate3-votes) candidate2-votes candidate3-votes)
    ))
  )
  (asserts! (is-eq (get counted-by count-info) tx-sender) ERR_UNAUTHORIZED)
  (asserts! (is-eq (get status count-info) COUNT_STATUS_IN_PROGRESS) ERR_ALREADY_FINALIZED)
  (asserts! (> total-votes u0) ERR_NO_VOTES_TO_COUNT)
  
  ;; Update candidate results with percentages
  (if (is-some candidate1-result)
    (map-set candidate-results
      { election-id: election-id, candidate-id: u1 }
      (merge (unwrap-panic candidate1-result) {
        percentage: (calculate-percentage candidate1-votes total-votes),
        rank: (if (is-eq candidate1-votes max-votes) u1 u2),
        verified: true
      })
    )
    true
  )
  
  ;; Update election count status
  (map-set election-counts
    { election-id: election-id }
    (merge count-info {
      status: COUNT_STATUS_COMPLETED,
      count-end-block: (some block-height),
      verified: true,
      winner-candidate: winner,
      winning-votes: max-votes,
      is-tie: (is-eq candidate1-votes candidate2-votes)
    })
  )
  
  ;; Record final results
  (map-set final-results
    { election-id: election-id }
    {
      winner: winner,
      runner-up: (if (is-eq candidate1-votes max-votes) (some u2) (some u1)),
      third-place: (some u3),
      margin-of-victory: (if (> candidate1-votes candidate2-votes) 
        (- candidate1-votes candidate2-votes)
        (- candidate2-votes candidate1-votes)
      ),
      decisive-victory: (> max-votes (/ total-votes u2)), ;; >50% of votes
      certified: false,
      certification-block: none
    }
  )
  
  (add-audit-entry election-id "calculate-results" tx-sender "results-calculated")
  (var-set total-counts-performed (+ (var-get total-counts-performed) u1))
  (ok winner)
  )
)

(define-public (certify-results (election-id uint))
  (let (
    (count-info (unwrap! (map-get? election-counts { election-id: election-id }) ERR_ELECTION_NOT_FOUND))
    (results (unwrap! (map-get? final-results { election-id: election-id }) ERR_ELECTION_NOT_FOUND))
  )
  (asserts! (is-eq (get status count-info) COUNT_STATUS_COMPLETED) ERR_COUNTING_IN_PROGRESS)
  (asserts! (not (get certified results)) ERR_ALREADY_FINALIZED)
  
  (map-set final-results
    { election-id: election-id }
    (merge results {
      certified: true,
      certification-block: (some block-height)
    })
  )
  
  (map-set election-counts
    { election-id: election-id }
    (merge count-info { status: COUNT_STATUS_FINALIZED })
  )
  
  (add-audit-entry election-id "certify-results" tx-sender "results-certified")
  (var-set total-elections-finalized (+ (var-get total-elections-finalized) u1))
  (ok true)
  )
)

(define-public (calculate-turnout (election-id uint) (registered-voters uint) (actual-voters uint))
  (begin
    (asserts! (> registered-voters u0) ERR_NO_VOTES_TO_COUNT)
    
    (map-set election-stats
      { election-id: election-id }
      {
        registered-voters: registered-voters,
        actual-voters: actual-voters,
        turnout-percentage: (calculate-percentage actual-voters registered-voters),
        invalid-votes: u0,
        total-valid-votes: actual-voters,
        counting-duration: u0
      }
    )
    
    (add-audit-entry election-id "calculate-turnout" tx-sender "turnout-calculated")
    (ok (calculate-percentage actual-voters registered-voters))
  )
)

;; read-only functions
(define-read-only (get-election-count (election-id uint))
  (map-get? election-counts { election-id: election-id })
)

(define-read-only (get-candidate-result (election-id uint) (candidate-id uint))
  (map-get? candidate-results { election-id: election-id, candidate-id: candidate-id })
)

(define-read-only (get-final-results (election-id uint))
  (map-get? final-results { election-id: election-id })
)

(define-read-only (get-election-stats (election-id uint))
  (map-get? election-stats { election-id: election-id })
)

(define-read-only (get-audit-trail (election-id uint))
  (map-get? count-audit { election-id: election-id })
)

(define-read-only (get-system-stats)
  {
    total-counts-performed: (var-get total-counts-performed),
    total-elections-finalized: (var-get total-elections-finalized)
  }
)

(define-read-only (is-results-certified (election-id uint))
  (default-to false
    (get certified (map-get? final-results { election-id: election-id }))
  )
)

