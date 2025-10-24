;; Property Pool Manager Contract
;; Manages investor pool, distributes rental income, handles capital calls, coordinates voting, and manages property sales

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-insufficient-stake (err u104))
(define-constant err-pool-closed (err u105))
(define-constant err-invalid-amount (err u106))
(define-constant err-proposal-not-active (err u107))
(define-constant err-already-voted (err u108))
(define-constant err-quorum-not-met (err u109))

;; Data Variables
(define-data-var pool-nonce uint u0)
(define-data-var proposal-nonce uint u0)
(define-data-var distribution-nonce uint u0)

;; Data Maps

;; Property Pools
(define-map property-pools
  { pool-id: uint }
  {
    property-address: (string-ascii 200),
    total-value: uint,
    total-shares: uint,
    manager: principal,
    active: bool,
    created-at: uint,
    rental-income-total: uint,
    distribution-count: uint
  }
)

;; Investor Stakes
(define-map investor-stakes
  { pool-id: uint, investor: principal }
  {
    shares: uint,
    capital-contributed: uint,
    distributions-received: uint,
    joined-at: uint
  }
)

;; Pool Investor Index
(define-map pool-investors
  { pool-id: uint, index: uint }
  { investor: principal }
)

(define-map pool-investor-count
  { pool-id: uint }
  { count: uint }
)

;; Income Distributions
(define-map distributions
  { distribution-id: uint }
  {
    pool-id: uint,
    total-amount: uint,
    distribution-date: uint,
    executed-by: principal,
    investors-paid: uint
  }
)

;; Distribution Claims
(define-map distribution-claims
  { distribution-id: uint, investor: principal }
  {
    amount: uint,
    claimed: bool,
    claim-date: uint
  }
)

;; Capital Calls
(define-map capital-calls
  { pool-id: uint, call-id: uint }
  {
    total-required: uint,
    total-received: uint,
    purpose: (string-ascii 200),
    deadline: uint,
    active: bool,
    created-at: uint
  }
)

;; Capital Call Contributions
(define-map capital-contributions
  { pool-id: uint, call-id: uint, investor: principal }
  {
    amount: uint,
    contributed-at: uint
  }
)

;; Governance Proposals
(define-map proposals
  { proposal-id: uint }
  {
    pool-id: uint,
    proposer: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    proposal-type: (string-ascii 50),
    votes-for: uint,
    votes-against: uint,
    voting-deadline: uint,
    executed: bool,
    active: bool,
    created-at: uint
  }
)

;; Votes
(define-map votes
  { proposal-id: uint, voter: principal }
  {
    vote: bool,
    shares-voted: uint,
    voted-at: uint
  }
)

;; Pool Statistics
(define-map pool-stats
  { pool-id: uint }
  {
    total-distributions: uint,
    total-capital-calls: uint,
    total-proposals: uint,
    average-return: uint
  }
)

;; Read-Only Functions

(define-read-only (get-pool (pool-id uint))
  (map-get? property-pools { pool-id: pool-id })
)

(define-read-only (get-investor-stake (pool-id uint) (investor principal))
  (map-get? investor-stakes { pool-id: pool-id, investor: investor })
)

(define-read-only (get-pool-investor-count (pool-id uint))
  (default-to u0
    (get count (map-get? pool-investor-count { pool-id: pool-id }))
  )
)

(define-read-only (get-distribution (distribution-id uint))
  (map-get? distributions { distribution-id: distribution-id })
)

(define-read-only (get-distribution-claim (distribution-id uint) (investor principal))
  (map-get? distribution-claims { distribution-id: distribution-id, investor: investor })
)

(define-read-only (get-capital-call (pool-id uint) (call-id uint))
  (map-get? capital-calls { pool-id: pool-id, call-id: call-id })
)

(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals { proposal-id: proposal-id })
)

(define-read-only (get-vote (proposal-id uint) (voter principal))
  (map-get? votes { proposal-id: proposal-id, voter: voter })
)

(define-read-only (get-ownership-percentage (pool-id uint) (investor principal))
  (match (get-investor-stake pool-id investor)
    stake
      (match (get-pool pool-id)
        pool
          (ok (/ (* (get shares stake) u10000) (get total-shares pool)))
        (err err-not-found)
      )
    (err err-not-found)
  )
)

;; Public Functions

;; Create Property Pool
(define-public (create-pool
  (property-address (string-ascii 200))
  (total-value uint)
  (total-shares uint))
  (let
    (
      (new-id (+ (var-get pool-nonce) u1))
    )
    (asserts! (> total-shares u0) err-invalid-amount)
    (asserts! (> total-value u0) err-invalid-amount)
    
    (map-set property-pools
      { pool-id: new-id }
      {
        property-address: property-address,
        total-value: total-value,
        total-shares: total-shares,
        manager: tx-sender,
        active: true,
        created-at: block-height,
        rental-income-total: u0,
        distribution-count: u0
      }
    )
    
    (map-set pool-investor-count
      { pool-id: new-id }
      { count: u0 }
    )
    
    (map-set pool-stats
      { pool-id: new-id }
      {
        total-distributions: u0,
        total-capital-calls: u0,
        total-proposals: u0,
        average-return: u0
      }
    )
    
    (var-set pool-nonce new-id)
    (ok new-id)
  )
)

;; Add Investor to Pool
(define-public (add-investor
  (pool-id uint)
  (investor principal)
  (shares uint)
  (capital-amount uint))
  (let
    (
      (pool (unwrap! (get-pool pool-id) err-not-found))
      (investor-count (get-pool-investor-count pool-id))
    )
    (asserts! (is-eq tx-sender (get manager pool)) err-unauthorized)
    (asserts! (get active pool) err-pool-closed)
    (asserts! (is-none (get-investor-stake pool-id investor)) err-already-exists)
    (asserts! (> shares u0) err-invalid-amount)
    
    (map-set investor-stakes
      { pool-id: pool-id, investor: investor }
      {
        shares: shares,
        capital-contributed: capital-amount,
        distributions-received: u0,
        joined-at: block-height
      }
    )
    
    (map-set pool-investors
      { pool-id: pool-id, index: investor-count }
      { investor: investor }
    )
    
    (map-set pool-investor-count
      { pool-id: pool-id }
      { count: (+ investor-count u1) }
    )
    
    (ok true)
  )
)

;; Create Distribution
(define-public (create-distribution
  (pool-id uint)
  (total-amount uint))
  (let
    (
      (new-dist-id (+ (var-get distribution-nonce) u1))
      (pool (unwrap! (get-pool pool-id) err-not-found))
      (investor-count (get-pool-investor-count pool-id))
    )
    (asserts! (is-eq tx-sender (get manager pool)) err-unauthorized)
    (asserts! (get active pool) err-pool-closed)
    (asserts! (> total-amount u0) err-invalid-amount)
    
    (map-set distributions
      { distribution-id: new-dist-id }
      {
        pool-id: pool-id,
        total-amount: total-amount,
        distribution-date: block-height,
        executed-by: tx-sender,
        investors-paid: u0
      }
    )
    
    ;; Update pool stats
    (map-set property-pools
      { pool-id: pool-id }
      (merge pool {
        rental-income-total: (+ (get rental-income-total pool) total-amount),
        distribution-count: (+ (get distribution-count pool) u1)
      })
    )
    
    (var-set distribution-nonce new-dist-id)
    (ok new-dist-id)
  )
)

;; Calculate and Record Investor Distribution
(define-public (record-investor-distribution
  (distribution-id uint)
  (investor principal))
  (let
    (
      (distribution (unwrap! (get-distribution distribution-id) err-not-found))
      (pool-id (get pool-id distribution))
      (pool (unwrap! (get-pool pool-id) err-not-found))
      (stake (unwrap! (get-investor-stake pool-id investor) err-not-found))
      (investor-share (/ (* (get total-amount distribution) (get shares stake)) (get total-shares pool)))
    )
    (asserts! (is-eq tx-sender (get manager pool)) err-unauthorized)
    (asserts! (is-none (get-distribution-claim distribution-id investor)) err-already-exists)
    
    (map-set distribution-claims
      { distribution-id: distribution-id, investor: investor }
      {
        amount: investor-share,
        claimed: false,
        claim-date: u0
      }
    )
    
    (ok investor-share)
  )
)

;; Create Capital Call
(define-public (create-capital-call
  (pool-id uint)
  (call-id uint)
  (total-required uint)
  (purpose (string-ascii 200))
  (deadline uint))
  (let
    (
      (pool (unwrap! (get-pool pool-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get manager pool)) err-unauthorized)
    (asserts! (get active pool) err-pool-closed)
    (asserts! (> total-required u0) err-invalid-amount)
    
    (map-set capital-calls
      { pool-id: pool-id, call-id: call-id }
      {
        total-required: total-required,
        total-received: u0,
        purpose: purpose,
        deadline: deadline,
        active: true,
        created-at: block-height
      }
    )
    
    (ok true)
  )
)

;; Contribute to Capital Call
(define-public (contribute-to-call
  (pool-id uint)
  (call-id uint)
  (amount uint))
  (let
    (
      (call (unwrap! (get-capital-call pool-id call-id) err-not-found))
      (stake (unwrap! (get-investor-stake pool-id tx-sender) err-not-found))
    )
    (asserts! (get active call) err-pool-closed)
    (asserts! (> amount u0) err-invalid-amount)
    
    (map-set capital-contributions
      { pool-id: pool-id, call-id: call-id, investor: tx-sender }
      {
        amount: amount,
        contributed-at: block-height
      }
    )
    
    (map-set capital-calls
      { pool-id: pool-id, call-id: call-id }
      (merge call {
        total-received: (+ (get total-received call) amount)
      })
    )
    
    (map-set investor-stakes
      { pool-id: pool-id, investor: tx-sender }
      (merge stake {
        capital-contributed: (+ (get capital-contributed stake) amount)
      })
    )
    
    (ok true)
  )
)

;; Create Proposal
(define-public (create-proposal
  (pool-id uint)
  (title (string-ascii 100))
  (description (string-ascii 500))
  (proposal-type (string-ascii 50))
  (voting-deadline uint))
  (let
    (
      (new-proposal-id (+ (var-get proposal-nonce) u1))
      (pool (unwrap! (get-pool pool-id) err-not-found))
      (stake (unwrap! (get-investor-stake pool-id tx-sender) err-not-found))
    )
    (asserts! (get active pool) err-pool-closed)
    (asserts! (> (get shares stake) u0) err-insufficient-stake)
    
    (map-set proposals
      { proposal-id: new-proposal-id }
      {
        pool-id: pool-id,
        proposer: tx-sender,
        title: title,
        description: description,
        proposal-type: proposal-type,
        votes-for: u0,
        votes-against: u0,
        voting-deadline: voting-deadline,
        executed: false,
        active: true,
        created-at: block-height
      }
    )
    
    (var-set proposal-nonce new-proposal-id)
    (ok new-proposal-id)
  )
)

;; Vote on Proposal
(define-public (vote-on-proposal
  (proposal-id uint)
  (vote-for bool))
  (let
    (
      (proposal (unwrap! (get-proposal proposal-id) err-not-found))
      (pool-id (get pool-id proposal))
      (stake (unwrap! (get-investor-stake pool-id tx-sender) err-not-found))
      (shares (get shares stake))
    )
    (asserts! (get active proposal) err-proposal-not-active)
    (asserts! (< block-height (get voting-deadline proposal)) err-proposal-not-active)
    (asserts! (is-none (get-vote proposal-id tx-sender)) err-already-voted)
    
    (map-set votes
      { proposal-id: proposal-id, voter: tx-sender }
      {
        vote: vote-for,
        shares-voted: shares,
        voted-at: block-height
      }
    )
    
    (map-set proposals
      { proposal-id: proposal-id }
      (merge proposal {
        votes-for: (if vote-for (+ (get votes-for proposal) shares) (get votes-for proposal)),
        votes-against: (if vote-for (get votes-against proposal) (+ (get votes-against proposal) shares))
      })
    )
    
    (ok true)
  )
)

;; Execute Proposal
(define-public (execute-proposal (proposal-id uint))
  (let
    (
      (proposal (unwrap! (get-proposal proposal-id) err-not-found))
      (pool (unwrap! (get-pool (get pool-id proposal)) err-not-found))
      (total-votes (+ (get votes-for proposal) (get votes-against proposal)))
      (quorum-threshold (/ (get total-shares pool) u2))
    )
    (asserts! (is-eq tx-sender (get manager pool)) err-unauthorized)
    (asserts! (get active proposal) err-proposal-not-active)
    (asserts! (>= block-height (get voting-deadline proposal)) err-proposal-not-active)
    (asserts! (>= total-votes quorum-threshold) err-quorum-not-met)
    (asserts! (> (get votes-for proposal) (get votes-against proposal)) err-quorum-not-met)
    
    (map-set proposals
      { proposal-id: proposal-id }
      (merge proposal {
        executed: true,
        active: false
      })
    )
    
    (ok true)
  )
)
