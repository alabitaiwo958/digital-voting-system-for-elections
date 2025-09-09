
;; ballot-contract
;; Digital voting system for secure, transparent elections
;; Manages ballot creation, voter registration, and voting process

;; constants
(define-constant CONTRACT_ADMIN tx-sender)
(define-constant ERR_UNAUTHORIZED (err u7001))
(define-constant ERR_ELECTION_NOT_FOUND (err u7002))
(define-constant ERR_ALREADY_VOTED (err u7003))
(define-constant ERR_VOTING_CLOSED (err u7004))
(define-constant ERR_INVALID_CANDIDATE (err u7005))
(define-constant ERR_NOT_REGISTERED (err u7006))
(define-constant ERR_ALREADY_REGISTERED (err u7007))
(define-constant ERR_INVALID_ELECTION_PERIOD (err u7008))

(define-constant ELECTION_STATUS_CREATED u0)
(define-constant ELECTION_STATUS_ACTIVE u1)
(define-constant ELECTION_STATUS_CLOSED u2)
(define-constant ELECTION_STATUS_FINALIZED u3)

(define-constant MAX_CANDIDATES u20)
(define-constant MAX_VOTERS u10000)
(define-constant MIN_ELECTION_DURATION u144) ;; ~1 day

;; data vars
(define-data-var next-election-id uint u1)
(define-data-var total-elections uint u0)
(define-data-var total-votes-cast uint u0)

;; election structure
(define-map elections
  { election-id: uint }
  {
    title: (string-ascii 128),
    description: (string-ascii 256),
    admin: principal,
    start-block: uint,
    end-block: uint,
    status: uint,
    total-registered-voters: uint,
    total-votes-cast: uint,
    candidates-count: uint,
    created-block: uint,
    finalized-block: (optional uint)
  }
)

;; candidates per election
(define-map candidates
  { election-id: uint, candidate-id: uint }
  {
    name: (string-ascii 64),
    description: (string-ascii 128),
    vote-count: uint,
    active: bool
  }
)

;; registered voters per election
(define-map registered-voters
  { election-id: uint, voter: principal }
  {
    registered-block: uint,
    has-voted: bool,
    vote-block: (optional uint),
    vote-candidate: (optional uint)
  }
)

;; election administrators
(define-map election-admins
  { admin: principal }
  {
    active: bool,
    elections-created: uint,
    reputation: uint
  }
)

;; vote receipts (for verification without revealing vote)
(define-map vote-receipts
  { receipt-id: (buff 32) }
  {
    election-id: uint,
    voter: principal,
    timestamp: uint,
    verified: bool
  }
)

;; election results cache
(define-map election-results
  { election-id: uint }
  {
    winner-candidate: (optional uint),
    total-votes: uint,
    results-finalized: bool,
    finalization-block: uint,
    candidates-scores: (list 20 { id: uint, votes: uint })
  }
)

;; private functions
(define-private (is-election-admin (admin principal))
  (default-to false
    (get active (map-get? election-admins { admin: admin }))
  )
)

(define-private (is-voting-period (election-id uint))
  (let (
    (election (unwrap-panic (map-get? elections { election-id: election-id })))
  )
  (and 
    (>= block-height (get start-block election))
    (<= block-height (get end-block election))
    (is-eq (get status election) ELECTION_STATUS_ACTIVE)
  )
  )
)

(define-private (update-election-stats (election-id uint))
  (let (
    (election (unwrap-panic (map-get? elections { election-id: election-id })))
  )
  (map-set elections
    { election-id: election-id }
    (merge election { total-votes-cast: (+ (get total-votes-cast election) u1) })
  )
  true
  )
)

(define-private (generate-receipt-id (election-id uint) (voter principal))
  (sha256 (concat 
    (unwrap-panic (to-consensus-buff? election-id))
    (concat
      (unwrap-panic (to-consensus-buff? voter))
      (unwrap-panic (to-consensus-buff? block-height))
    )
  ))
)

;; public functions
(define-public (add-election-admin (admin principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_ADMIN) ERR_UNAUTHORIZED)
    (map-set election-admins
      { admin: admin }
      { active: true, elections-created: u0, reputation: u100 }
    )
    (ok true)
  )
)

(define-public (create-election (title (string-ascii 128)) (description (string-ascii 256)) (duration-blocks uint))
  (let (
    (election-id (var-get next-election-id))
    (admin tx-sender)
    (start-block (+ block-height u144)) ;; 1 day delay
    (end-block (+ start-block duration-blocks))
  )
  (asserts! (or (is-eq admin CONTRACT_ADMIN) (is-election-admin admin)) ERR_UNAUTHORIZED)
  (asserts! (>= duration-blocks MIN_ELECTION_DURATION) ERR_INVALID_ELECTION_PERIOD)
  (asserts! (> (len title) u0) ERR_UNAUTHORIZED)
  
  (map-set elections
    { election-id: election-id }
    {
      title: title,
      description: description,
      admin: admin,
      start-block: start-block,
      end-block: end-block,
      status: ELECTION_STATUS_CREATED,
      total-registered-voters: u0,
      total-votes-cast: u0,
      candidates-count: u0,
      created-block: block-height,
      finalized-block: none
    }
  )
  
  ;; Update admin stats
  (let (
    (admin-info (default-to 
      { active: true, elections-created: u0, reputation: u100 }
      (map-get? election-admins { admin: admin })
    ))
  )
  (map-set election-admins
    { admin: admin }
    (merge admin-info { elections-created: (+ (get elections-created admin-info) u1) })
  )
  )
  
  (var-set next-election-id (+ election-id u1))
  (var-set total-elections (+ (var-get total-elections) u1))
  (ok election-id)
  )
)

(define-public (add-candidate (election-id uint) (name (string-ascii 64)) (description (string-ascii 128)))
  (let (
    (election (unwrap! (map-get? elections { election-id: election-id }) ERR_ELECTION_NOT_FOUND))
    (candidate-id (+ (get candidates-count election) u1))
  )
  (asserts! (is-eq tx-sender (get admin election)) ERR_UNAUTHORIZED)
  (asserts! (is-eq (get status election) ELECTION_STATUS_CREATED) ERR_VOTING_CLOSED)
  (asserts! (<= candidate-id MAX_CANDIDATES) ERR_INVALID_CANDIDATE)
  (asserts! (> (len name) u0) ERR_INVALID_CANDIDATE)
  
  (map-set candidates
    { election-id: election-id, candidate-id: candidate-id }
    { name: name, description: description, vote-count: u0, active: true }
  )
  
  (map-set elections
    { election-id: election-id }
    (merge election { candidates-count: candidate-id })
  )
  
  (ok candidate-id)
  )
)

(define-public (register-voter (election-id uint))
  (let (
    (election (unwrap! (map-get? elections { election-id: election-id }) ERR_ELECTION_NOT_FOUND))
    (voter tx-sender)
    (existing-registration (map-get? registered-voters { election-id: election-id, voter: voter }))
  )
  (asserts! (is-none existing-registration) ERR_ALREADY_REGISTERED)
  (asserts! (< block-height (get start-block election)) ERR_VOTING_CLOSED)
  (asserts! (< (get total-registered-voters election) MAX_VOTERS) ERR_UNAUTHORIZED)
  
  (map-set registered-voters
    { election-id: election-id, voter: voter }
    {
      registered-block: block-height,
      has-voted: false,
      vote-block: none,
      vote-candidate: none
    }
  )
  
  (map-set elections
    { election-id: election-id }
    (merge election { total-registered-voters: (+ (get total-registered-voters election) u1) })
  )
  
  (ok true)
  )
)

(define-public (start-election (election-id uint))
  (let (
    (election (unwrap! (map-get? elections { election-id: election-id }) ERR_ELECTION_NOT_FOUND))
  )
  (asserts! (is-eq tx-sender (get admin election)) ERR_UNAUTHORIZED)
  (asserts! (is-eq (get status election) ELECTION_STATUS_CREATED) ERR_VOTING_CLOSED)
  (asserts! (> (get candidates-count election) u1) ERR_INVALID_CANDIDATE)
  (asserts! (>= block-height (get start-block election)) ERR_INVALID_ELECTION_PERIOD)
  
  (map-set elections
    { election-id: election-id }
    (merge election { status: ELECTION_STATUS_ACTIVE })
  )
  
  (ok true)
  )
)

(define-public (cast-vote (election-id uint) (candidate-id uint))
  (let (
    (election (unwrap! (map-get? elections { election-id: election-id }) ERR_ELECTION_NOT_FOUND))
    (voter tx-sender)
    (voter-info (unwrap! (map-get? registered-voters { election-id: election-id, voter: voter }) ERR_NOT_REGISTERED))
    (candidate (unwrap! (map-get? candidates { election-id: election-id, candidate-id: candidate-id }) ERR_INVALID_CANDIDATE))
    (receipt-id (generate-receipt-id election-id voter))
  )
  (asserts! (not (get has-voted voter-info)) ERR_ALREADY_VOTED)
  (asserts! (is-voting-period election-id) ERR_VOTING_CLOSED)
  (asserts! (get active candidate) ERR_INVALID_CANDIDATE)
  
  ;; Record vote
  (map-set registered-voters
    { election-id: election-id, voter: voter }
    (merge voter-info {
      has-voted: true,
      vote-block: (some block-height),
      vote-candidate: (some candidate-id)
    })
  )
  
  ;; Update candidate vote count
  (map-set candidates
    { election-id: election-id, candidate-id: candidate-id }
    (merge candidate { vote-count: (+ (get vote-count candidate) u1) })
  )
  
  ;; Generate vote receipt
  (map-set vote-receipts
    { receipt-id: receipt-id }
    {
      election-id: election-id,
      voter: voter,
      timestamp: block-height,
      verified: true
    }
  )
  
  ;; Update election stats
  (update-election-stats election-id)
  (var-set total-votes-cast (+ (var-get total-votes-cast) u1))
  
  (ok receipt-id)
  )
)

(define-public (close-election (election-id uint))
  (let (
    (election (unwrap! (map-get? elections { election-id: election-id }) ERR_ELECTION_NOT_FOUND))
  )
  (asserts! (is-eq tx-sender (get admin election)) ERR_UNAUTHORIZED)
  (asserts! (is-eq (get status election) ELECTION_STATUS_ACTIVE) ERR_VOTING_CLOSED)
  (asserts! (>= block-height (get end-block election)) ERR_INVALID_ELECTION_PERIOD)
  
  (map-set elections
    { election-id: election-id }
    (merge election { status: ELECTION_STATUS_CLOSED })
  )
  
  (ok true)
  )
)

;; read-only functions
(define-read-only (get-election (election-id uint))
  (map-get? elections { election-id: election-id })
)

(define-read-only (get-candidate (election-id uint) (candidate-id uint))
  (map-get? candidates { election-id: election-id, candidate-id: candidate-id })
)

(define-read-only (get-voter-info (election-id uint) (voter principal))
  (map-get? registered-voters { election-id: election-id, voter: voter })
)

(define-read-only (get-vote-receipt (receipt-id (buff 32)))
  (map-get? vote-receipts { receipt-id: receipt-id })
)

(define-read-only (get-system-stats)
  {
    total-elections: (var-get total-elections),
    total-votes-cast: (var-get total-votes-cast),
    next-election-id: (var-get next-election-id)
  }
)

(define-read-only (has-voted (election-id uint) (voter principal))
  (default-to false
    (get has-voted (map-get? registered-voters { election-id: election-id, voter: voter }))
  )
)

