;; PlotNeighborhoods - Community districts and collective governance for Metaverse plots
;; Enables plot owners to form neighborhoods with shared rules and development bonuses

;; Error constants
(define-constant ERR_NOT_AUTHORIZED (err u200))
(define-constant ERR_NEIGHBORHOOD_NOT_FOUND (err u201))
(define-constant ERR_PLOT_NOT_IN_NEIGHBORHOOD (err u202))
(define-constant ERR_ALREADY_IN_NEIGHBORHOOD (err u203))
(define-constant ERR_INVALID_COORDINATES (err u204))
(define-constant ERR_INSUFFICIENT_MEMBERS (err u205))
(define-constant ERR_PROPOSAL_NOT_FOUND (err u206))
(define-constant ERR_ALREADY_VOTED (err u207))
(define-constant ERR_VOTING_CLOSED (err u208))
(define-constant ERR_INVALID_VOTE (err u209))
(define-constant ERR_NOT_MEMBER (err u210))

;; Contract owner
(define-constant CONTRACT_OWNER tx-sender)

;; Data variables
(define-data-var next-neighborhood-id uint u1)
(define-data-var next-proposal-id uint u1)
(define-data-var min-neighborhood-size uint u3)

;; Neighborhoods registry
(define-map neighborhoods
  { neighborhood-id: uint }
  {
    name: (string-ascii 64),
    description: (string-ascii 256),
    founder: principal,
    created-at: uint,
    member-count: uint,
    development-bonus: uint,
    governance-rules: (string-ascii 128),
    treasury-balance: uint,
    active: bool
  })

;; Plot membership in neighborhoods
(define-map plot-neighborhoods
  { x: int, y: int }
  {
    neighborhood-id: uint,
    joined-at: uint,
    voting-weight: uint,
    contribution-score: uint
  })

;; Neighborhood governance proposals
(define-map neighborhood-proposals
  { proposal-id: uint }
  {
    neighborhood-id: uint,
    proposer: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    proposal-type: (string-ascii 32),
    target-value: uint,
    votes-for: uint,
    votes-against: uint,
    total-votes: uint,
    created-at: uint,
    voting-deadline: uint,
    executed: bool,
    passed: bool
  })

;; Voting records
(define-map proposal-votes
  { proposal-id: uint, voter: principal }
  {
    vote: bool,
    voting-weight: uint,
    timestamp: uint
  })

;; Neighborhood member benefits
(define-map member-benefits
  { neighborhood-id: uint, member: principal }
  {
    total-rewards: uint,
    last-claim: uint,
    participation-score: uint
  })

;; Public Functions

;; Create a new neighborhood
(define-public (create-neighborhood 
  (name (string-ascii 64))
  (description (string-ascii 256))
  (governance-rules (string-ascii 128)))
  (let
    ((neighborhood-id (var-get next-neighborhood-id))
     (current-block stacks-block-height))
    
    (map-set neighborhoods
      { neighborhood-id: neighborhood-id }
      {
        name: name,
        description: description,
        founder: tx-sender,
        created-at: current-block,
        member-count: u0,
        development-bonus: u10, ;; 10% initial bonus
        governance-rules: governance-rules,
        treasury-balance: u0,
        active: true
      })
    
    (var-set next-neighborhood-id (+ neighborhood-id u1))
    (ok neighborhood-id)))

;; Join a neighborhood with your plot
(define-public (join-neighborhood (x int) (y int) (neighborhood-id uint))
  (let
    ((plot-id { x: x, y: y })
     (neighborhood-data (unwrap! (map-get? neighborhoods { neighborhood-id: neighborhood-id }) ERR_NEIGHBORHOOD_NOT_FOUND))
     (current-block stacks-block-height))
    
    ;; Verify plot ownership via main contract
    (asserts! (is-some (contract-call? .Metaplots get-plot x y)) ERR_PLOT_NOT_IN_NEIGHBORHOOD)
    (asserts! (is-none (map-get? plot-neighborhoods plot-id)) ERR_ALREADY_IN_NEIGHBORHOOD)
    (asserts! (get active neighborhood-data) ERR_NEIGHBORHOOD_NOT_FOUND)
    
    ;; Add plot to neighborhood
    (map-set plot-neighborhoods plot-id
      {
        neighborhood-id: neighborhood-id,
        joined-at: current-block,
        voting-weight: u1,
        contribution-score: u0
      })
    
    ;; Update neighborhood member count
    (map-set neighborhoods
      { neighborhood-id: neighborhood-id }
      (merge neighborhood-data {
        member-count: (+ (get member-count neighborhood-data) u1)
      }))
    
    ;; Initialize member benefits
    (map-set member-benefits
      { neighborhood-id: neighborhood-id, member: tx-sender }
      {
        total-rewards: u0,
        last-claim: current-block,
        participation-score: u0
      })
    
    (ok true)))

;; Leave a neighborhood
(define-public (leave-neighborhood (x int) (y int))
  (let
    ((plot-id { x: x, y: y })
     (plot-neighborhood (unwrap! (map-get? plot-neighborhoods plot-id) ERR_PLOT_NOT_IN_NEIGHBORHOOD))
     (neighborhood-id (get neighborhood-id plot-neighborhood))
     (neighborhood-data (unwrap! (map-get? neighborhoods { neighborhood-id: neighborhood-id }) ERR_NEIGHBORHOOD_NOT_FOUND)))
    
    ;; Verify plot ownership
    (asserts! (is-some (contract-call? .Metaplots get-plot x y)) ERR_NOT_AUTHORIZED)
    
    ;; Remove from neighborhood
    (map-delete plot-neighborhoods plot-id)
    
    ;; Update neighborhood member count
    (map-set neighborhoods
      { neighborhood-id: neighborhood-id }
      (merge neighborhood-data {
        member-count: (- (get member-count neighborhood-data) u1)
      }))
    
    (ok true)))

;; Create governance proposal
(define-public (create-proposal
  (x int) (y int)
  (title (string-ascii 100))
  (description (string-ascii 500))
  (proposal-type (string-ascii 32))
  (target-value uint)
  (voting-duration uint))
  (let
    ((plot-id { x: x, y: y })
     (plot-neighborhood (unwrap! (map-get? plot-neighborhoods plot-id) ERR_PLOT_NOT_IN_NEIGHBORHOOD))
     (neighborhood-id (get neighborhood-id plot-neighborhood))
     (proposal-id (var-get next-proposal-id))
     (current-block stacks-block-height)
     (voting-deadline (+ current-block voting-duration)))
    
    ;; Verify plot ownership and membership
    (asserts! (is-some (contract-call? .Metaplots get-plot x y)) ERR_NOT_AUTHORIZED)
    
    (map-set neighborhood-proposals
      { proposal-id: proposal-id }
      {
        neighborhood-id: neighborhood-id,
        proposer: tx-sender,
        title: title,
        description: description,
        proposal-type: proposal-type,
        target-value: target-value,
        votes-for: u0,
        votes-against: u0,
        total-votes: u0,
        created-at: current-block,
        voting-deadline: voting-deadline,
        executed: false,
        passed: false
      })
    
    (var-set next-proposal-id (+ proposal-id u1))
    (ok proposal-id)))

;; Vote on neighborhood proposal
(define-public (vote-on-proposal (x int) (y int) (proposal-id uint) (support bool))
  (let
    ((plot-id { x: x, y: y })
     (plot-neighborhood (unwrap! (map-get? plot-neighborhoods plot-id) ERR_PLOT_NOT_IN_NEIGHBORHOOD))
     (proposal-data (unwrap! (map-get? neighborhood-proposals { proposal-id: proposal-id }) ERR_PROPOSAL_NOT_FOUND))
     (voting-weight (get voting-weight plot-neighborhood))
     (current-block stacks-block-height))
    
    ;; Verify plot ownership and neighborhood membership
    (asserts! (is-some (contract-call? .Metaplots get-plot x y)) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get neighborhood-id plot-neighborhood) (get neighborhood-id proposal-data)) ERR_NOT_MEMBER)
    (asserts! (< current-block (get voting-deadline proposal-data)) ERR_VOTING_CLOSED)
    (asserts! (is-none (map-get? proposal-votes { proposal-id: proposal-id, voter: tx-sender })) ERR_ALREADY_VOTED)
    
    ;; Record vote
    (map-set proposal-votes
      { proposal-id: proposal-id, voter: tx-sender }
      {
        vote: support,
        voting-weight: voting-weight,
        timestamp: current-block
      })
    
    ;; Update proposal vote counts
    (map-set neighborhood-proposals
      { proposal-id: proposal-id }
      (merge proposal-data {
        votes-for: (if support (+ (get votes-for proposal-data) voting-weight) (get votes-for proposal-data)),
        votes-against: (if support (get votes-against proposal-data) (+ (get votes-against proposal-data) voting-weight)),
        total-votes: (+ (get total-votes proposal-data) voting-weight)
      }))
    
    (ok true)))

;; Read-only functions

;; Get neighborhood information
(define-read-only (get-neighborhood (neighborhood-id uint))
  (map-get? neighborhoods { neighborhood-id: neighborhood-id }))

;; Get plot's neighborhood membership
(define-read-only (get-plot-neighborhood (x int) (y int))
  (map-get? plot-neighborhoods { x: x, y: y }))

;; Get proposal details
(define-read-only (get-proposal (proposal-id uint))
  (map-get? neighborhood-proposals { proposal-id: proposal-id }))

;; Get user's vote on proposal
(define-read-only (get-user-vote (proposal-id uint) (voter principal))
  (map-get? proposal-votes { proposal-id: proposal-id, voter: voter }))

;; Check if plot is in neighborhood
(define-read-only (is-plot-in-neighborhood (x int) (y int))
  (is-some (map-get? plot-neighborhoods { x: x, y: y })))

;; Calculate neighborhood development bonus for a plot
(define-read-only (calculate-neighborhood-bonus (x int) (y int))
  (match (map-get? plot-neighborhoods { x: x, y: y })
    plot-neighborhood
      (match (map-get? neighborhoods { neighborhood-id: (get neighborhood-id plot-neighborhood) })
        neighborhood-data
          (let
            ((base-bonus (get development-bonus neighborhood-data))
             (member-count (get member-count neighborhood-data))
             (membership-bonus (/ member-count u5))) ;; 1% per 5 members
            (+ base-bonus membership-bonus))
        u0)
    u0))

;; Get neighborhood statistics
(define-read-only (get-neighborhood-stats (neighborhood-id uint))
  (match (map-get? neighborhoods { neighborhood-id: neighborhood-id })
    neighborhood-data
      (some {
        neighborhood-id: neighborhood-id,
        name: (get name neighborhood-data),
        member-count: (get member-count neighborhood-data),
        treasury-balance: (get treasury-balance neighborhood-data),
        development-bonus: (get development-bonus neighborhood-data),
        active: (get active neighborhood-data),
        governance-rules: (get governance-rules neighborhood-data)
      })
    none))

;; Get member benefits
(define-read-only (get-member-benefits (neighborhood-id uint) (member principal))
  (map-get? member-benefits { neighborhood-id: neighborhood-id, member: member }))
