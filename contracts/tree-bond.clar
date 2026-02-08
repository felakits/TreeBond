;; TreeBond DAO - Tokenized Tree Bond System
;; A comprehensive smart contract for reforestation financing through tokenized bonds
;; Includes bond management, tree tracking, DAO governance, and reward distribution

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-authorized (err u101))
(define-constant err-invalid-bond (err u102))
(define-constant err-insufficient-funds (err u103))
(define-constant err-bond-not-mature (err u104))
(define-constant err-already-voted (err u105))
(define-constant err-invalid-proposal (err u106))
(define-constant err-tree-not-found (err u107))
(define-constant err-invalid-amount (err u108))
(define-constant err-project-not-found (err u109))
(define-constant err-bond-expired (err u110))

;; Minimum bond amounts and durations
(define-constant min-bond-amount u1000000) ;; 1 STX in microSTX
(define-constant min-bond-duration u52560000) ;; 1 year in blocks (assuming 10 min blocks)
(define-constant max-bond-duration u1051200000) ;; 20 years in blocks

;; DAO governance parameters
(define-constant min-proposal-deposit u500000) ;; 0.5 STX
(define-constant voting-period u4380) ;; ~30 days in blocks
(define-constant quorum-threshold u30) ;; 30% participation required

;; Data Variables
(define-data-var next-bond-id uint u1)
(define-data-var next-tree-id uint u1)
(define-data-var next-project-id uint u1)
(define-data-var next-proposal-id uint u1)
(define-data-var treasury-balance uint u0)
(define-data-var total-trees-planted uint u0)
(define-data-var total-carbon-sequestered uint u0)
(define-data-var governance-token-supply uint u1000000000000) ;; 1M governance tokens

;; Data Maps

;; Bond tracking
(define-map bonds
  { bond-id: uint }
  {
    owner: principal,
    amount: uint,
    project-id: uint,
    issue-block: uint,
    maturity-block: uint,
    interest-rate: uint, ;; basis points (e.g., 500 = 5%)
    redeemed: bool,
    tree-allocation: uint
  }
)

;; Individual tree tracking
(define-map trees
  { tree-id: uint }
  {
    project-id: uint,
    bond-id: uint,
    species: (string-ascii 50),
    location: (string-ascii 100),
    planted-block: uint,
    status: (string-ascii 20), ;; "planted", "growing", "mature", "dead"
    survival-verified: bool,
    carbon-sequestered: uint,
    last-update-block: uint
  }
)

;; Reforestation project tracking
(define-map projects
  { project-id: uint }
  {
    name: (string-ascii 100),
    location: (string-ascii 100),
    target-trees: uint,
    trees-planted: uint,
    funding-goal: uint,
    funds-raised: uint,
    manager: principal,
    status: (string-ascii 20), ;; "proposed", "approved", "active", "completed"
    creation-block: uint,
    completion-block: (optional uint)
  }
)

;; DAO governance proposals
(define-map proposals
  { proposal-id: uint }
  {
    proposer: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    proposal-type: (string-ascii 20), ;; "funding", "parameter", "general"
    target-amount: uint,
    target-project: (optional uint),
    voting-end-block: uint,
    votes-for: uint,
    votes-against: uint,
    total-votes: uint,
    executed: bool,
    deposit: uint
  }
)

;; User governance token balances
(define-map governance-balances
  { user: principal }
  { balance: uint }
)

;; Voting records
(define-map votes
  { proposal-id: uint, voter: principal }
  { 
    vote: bool, ;; true = for, false = against
    voting-power: uint,
    block-height: uint
  }
)

;; Bond holder tracking for rewards
(define-map bond-rewards
  { bond-id: uint }
  {
    total-earned: uint,
    last-claim-block: uint,
    tree-survival-bonus: uint
  }
)

;; Project manager permissions
(define-map project-managers
  { project-id: uint, manager: principal }
  { authorized: bool }
)

;; Public Functions

;; Create a new reforestation project proposal
(define-public (create-project 
    (name (string-ascii 100))
    (location (string-ascii 100))
    (target-trees uint)
    (funding-goal uint)
  )
  (let (
    (project-id (var-get next-project-id))
    (current-block stacks-block-height)
  )
    (asserts! (> target-trees u0) (err u201))
    (asserts! (> funding-goal min-bond-amount) (err u202))
    
    (map-set projects
      { project-id: project-id }
      {
        name: name,
        location: location,
        target-trees: target-trees,
        trees-planted: u0,
        funding-goal: funding-goal,
        funds-raised: u0,
        manager: tx-sender,
        status: "proposed",
        creation-block: current-block,
        completion-block: none
      }
    )
    
    (map-set project-managers
      { project-id: project-id, manager: tx-sender }
      { authorized: true }
    )
    
    (var-set next-project-id (+ project-id u1))
    (ok project-id)
  )
)

;; Issue a tree bond for investment
(define-public (issue-bond
    (project-id uint)
    (amount uint)
    (duration-blocks uint)
    (tree-allocation uint)
  )
  (let (
    (bond-id (var-get next-bond-id))
    (current-block stacks-block-height)
    (maturity-block (+ current-block duration-blocks))
    (interest-rate (calculate-interest-rate duration-blocks))
    (project-data (unwrap! (map-get? projects { project-id: project-id }) err-project-not-found))
  )
    (asserts! (>= amount min-bond-amount) err-invalid-amount)
    (asserts! (and (>= duration-blocks min-bond-duration) (<= duration-blocks max-bond-duration)) (err u203))
    (asserts! (> tree-allocation u0) (err u204))
    (asserts! (is-eq (get status project-data) "approved") (err u205))
    
    ;; Transfer payment from buyer
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    ;; Create bond record
    (map-set bonds
      { bond-id: bond-id }
      {
        owner: tx-sender,
        amount: amount,
        project-id: project-id,
        issue-block: current-block,
        maturity-block: maturity-block,
        interest-rate: interest-rate,
        redeemed: false,
        tree-allocation: tree-allocation
      }
    )
    
    ;; Initialize bond rewards
    (map-set bond-rewards
      { bond-id: bond-id }
      {
        total-earned: u0,
        last-claim-block: current-block,
        tree-survival-bonus: u0
      }
    )
    
    ;; Update project funding
    (map-set projects
      { project-id: project-id }
      (merge project-data {
        funds-raised: (+ (get funds-raised project-data) amount)
      })
    )
    
    ;; Update treasury
    (var-set treasury-balance (+ (var-get treasury-balance) amount))
    (var-set next-bond-id (+ bond-id u1))
    
    ;; Award governance tokens to bond holder
    (unwrap-panic (award-governance-tokens tx-sender (/ amount u1000)))
    
    (ok bond-id)
  )
)

;; Plant a tree and record its data
(define-public (plant-tree
    (project-id uint)
    (bond-id uint)
    (species (string-ascii 50))
    (location (string-ascii 100))
  )
  (let (
    (tree-id (var-get next-tree-id))
    (current-block stacks-block-height)
    (project-data (unwrap! (map-get? projects { project-id: project-id }) err-project-not-found))
    (bond-data (unwrap! (map-get? bonds { bond-id: bond-id }) err-invalid-bond))
  )
    ;; Verify authorization
    (asserts! (is-project-manager project-id tx-sender) err-not-authorized)
    (asserts! (is-eq (get project-id bond-data) project-id) (err u206))
    
    ;; Record tree planting
    (map-set trees
      { tree-id: tree-id }
      {
        project-id: project-id,
        bond-id: bond-id,
        species: species,
        location: location,
        planted-block: current-block,
        status: "planted",
        survival-verified: false,
        carbon-sequestered: u0,
        last-update-block: current-block
      }
    )
    
    ;; Update project statistics
    (map-set projects
      { project-id: project-id }
      (merge project-data {
        trees-planted: (+ (get trees-planted project-data) u1)
      })
    )
    
    ;; Update global statistics
    (var-set total-trees-planted (+ (var-get total-trees-planted) u1))
    (var-set next-tree-id (+ tree-id u1))
    
    (ok tree-id)
  )
)

;; Update tree status and carbon sequestration
(define-public (update-tree-status
    (tree-id uint)
    (new-status (string-ascii 20))
    (carbon-amount uint)
    (survival-verified bool)
  )
  (let (
    (tree-data (unwrap! (map-get? trees { tree-id: tree-id }) err-tree-not-found))
    (project-id (get project-id tree-data))
  )
    ;; Verify authorization
    (asserts! (is-project-manager project-id tx-sender) err-not-authorized)
    
    ;; Update tree data
    (map-set trees
      { tree-id: tree-id }
      (merge tree-data {
        status: new-status,
        carbon-sequestered: carbon-amount,
        survival-verified: survival-verified,
        last-update-block: stacks-block-height
      })
    )
    
    ;; Update global carbon tracking
    (var-set total-carbon-sequestered (+ (var-get total-carbon-sequestered) carbon-amount))
    
    ;; Award survival bonus if tree is verified as surviving
    (begin
      (if (and survival-verified (is-eq new-status "growing"))
        (unwrap-panic (award-survival-bonus (get bond-id tree-data)))
        true
      )
      (ok true)
    )
  )
)

;; Redeem a mature bond
(define-public (redeem-bond (bond-id uint))
  (let (
    (bond-data (unwrap! (map-get? bonds { bond-id: bond-id }) err-invalid-bond))
    (current-block stacks-block-height)
    (principal-amount (get amount bond-data))
    (interest-earned (calculate-bond-interest bond-id))
    (survival-bonus (get tree-survival-bonus (default-to { total-earned: u0, last-claim-block: u0, tree-survival-bonus: u0 }
                                              (map-get? bond-rewards { bond-id: bond-id }))))
    (total-payout (+ principal-amount interest-earned survival-bonus))
  )
    ;; Verify ownership and maturity
    (asserts! (is-eq (get owner bond-data) tx-sender) err-not-authorized)
    (asserts! (>= current-block (get maturity-block bond-data)) err-bond-not-mature)
    (asserts! (not (get redeemed bond-data)) (err u207))
    (asserts! (>= (var-get treasury-balance) total-payout) err-insufficient-funds)
    
    ;; Mark bond as redeemed
    (map-set bonds
      { bond-id: bond-id }
      (merge bond-data { redeemed: true })
    )
    
    ;; Transfer payout
    (try! (as-contract (stx-transfer? total-payout tx-sender (get owner bond-data))))
    
    ;; Update treasury
    (var-set treasury-balance (- (var-get treasury-balance) total-payout))
    
    (ok total-payout)
  )
)

;; Create a governance proposal
(define-public (create-proposal
    (title (string-ascii 100))
    (description (string-ascii 500))
    (proposal-type (string-ascii 20))
    (target-amount uint)
    (target-project (optional uint))
  )
  (let (
    (proposal-id (var-get next-proposal-id))
    (voting-end (+ stacks-block-height voting-period))
    (user-balance (get-governance-balance tx-sender))
  )
    ;; Verify minimum governance token balance for proposal
    (asserts! (>= user-balance min-proposal-deposit) (err u208))
    
    ;; Create proposal
    (map-set proposals
      { proposal-id: proposal-id }
      {
        proposer: tx-sender,
        title: title,
        description: description,
        proposal-type: proposal-type,
        target-amount: target-amount,
        target-project: target-project,
        voting-end-block: voting-end,
        votes-for: u0,
        votes-against: u0,
        total-votes: u0,
        executed: false,
        deposit: min-proposal-deposit
      }
    )
    
    (var-set next-proposal-id (+ proposal-id u1))
    (ok proposal-id)
  )
)

;; Vote on a governance proposal
(define-public (vote-on-proposal
    (proposal-id uint)
    (vote-for bool)
  )
  (let (
    (proposal-data (unwrap! (map-get? proposals { proposal-id: proposal-id }) err-invalid-proposal))
    (voting-power (get-governance-balance tx-sender))
    (existing-vote (map-get? votes { proposal-id: proposal-id, voter: tx-sender }))
  )
    ;; Verify voting eligibility
    (asserts! (< stacks-block-height (get voting-end-block proposal-data)) (err u209))
    (asserts! (is-none existing-vote) err-already-voted)
    (asserts! (> voting-power u0) (err u210))
    
    ;; Record vote
    (map-set votes
      { proposal-id: proposal-id, voter: tx-sender }
      {
        vote: vote-for,
        voting-power: voting-power,
        block-height: stacks-block-height
      }
    )
    
    ;; Update proposal vote counts
    (map-set proposals
      { proposal-id: proposal-id }
      (merge proposal-data {
        votes-for: (if vote-for (+ (get votes-for proposal-data) voting-power) (get votes-for proposal-data)),
        votes-against: (if vote-for (get votes-against proposal-data) (+ (get votes-against proposal-data) voting-power)),
        total-votes: (+ (get total-votes proposal-data) voting-power)
      })
    )
    
    (ok true)
  )
)

;; Execute an approved proposal
(define-public (execute-proposal (proposal-id uint))
  (let (
    (proposal-data (unwrap! (map-get? proposals { proposal-id: proposal-id }) err-invalid-proposal))
    (total-supply (var-get governance-token-supply))
    (quorum-needed (/ (* total-supply quorum-threshold) u100))
  )
    ;; Verify execution conditions
    (asserts! (>= stacks-block-height (get voting-end-block proposal-data)) (err u211))
    (asserts! (not (get executed proposal-data)) (err u212))
    (asserts! (>= (get total-votes proposal-data) quorum-needed) (err u213))
    (asserts! (> (get votes-for proposal-data) (get votes-against proposal-data)) (err u214))
    
    ;; Mark as executed
    (map-set proposals
      { proposal-id: proposal-id }
      (merge proposal-data { executed: true })
    )
    
    ;; Execute proposal based on type
    (begin
      (if (is-eq (get proposal-type proposal-data) "funding")
        (unwrap-panic (execute-funding-proposal proposal-id))
        true
      )
      (ok true)
    )
  )
)

;; Read-only functions

;; Get bond information
(define-read-only (get-bond (bond-id uint))
  (map-get? bonds { bond-id: bond-id })
)

;; Get tree information  
(define-read-only (get-tree (tree-id uint))
  (map-get? trees { tree-id: tree-id })
)

;; Get project information
(define-read-only (get-project (project-id uint))
  (map-get? projects { project-id: project-id })
)

;; Get proposal information
(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals { proposal-id: proposal-id })
)

;; Get governance token balance
(define-read-only (get-governance-balance (user principal))
  (default-to u0 (get balance (map-get? governance-balances { user: user })))
)

;; Get treasury balance
(define-read-only (get-treasury-balance)
  (var-get treasury-balance)
)

;; Get global statistics
(define-read-only (get-global-stats)
  {
    total-trees-planted: (var-get total-trees-planted),
    total-carbon-sequestered: (var-get total-carbon-sequestered),
    treasury-balance: (var-get treasury-balance),
    governance-token-supply: (var-get governance-token-supply)
  }
)

;; Calculate bond interest earned
(define-read-only (calculate-bond-interest (bond-id uint))
  (match (map-get? bonds { bond-id: bond-id })
    bond-data
      (let (
        (principal-amount (get amount bond-data))
        (interest-rate (get interest-rate bond-data))
        (blocks-held (- stacks-block-height (get issue-block bond-data)))
        (annual-blocks u52560) ;; Approximate blocks per year
        (years-held (/ blocks-held annual-blocks))
      )
        (/ (* (* principal-amount interest-rate) years-held) u10000)
      )
    u0
  )
)

;; Get bond rewards information
(define-read-only (get-bond-rewards (bond-id uint))
  (map-get? bond-rewards { bond-id: bond-id })
)

;; Check if user is a project manager
(define-read-only (is-project-manager (project-id uint) (user principal))
  (default-to false (get authorized (map-get? project-managers { project-id: project-id, manager: user })))
)

;; Private functions

;; Calculate interest rate based on bond duration
(define-private (calculate-interest-rate (duration-blocks uint))
  (if (<= duration-blocks u262800000) ;; 5 years
    u300  ;; 3%
    (if (<= duration-blocks u525600000) ;; 10 years  
      u500  ;; 5%
      u700  ;; 7% for 20 year bonds
    )
  )
)

;; Award governance tokens
(define-private (award-governance-tokens (recipient principal) (amount uint))
  (let (
    (current-balance (get-governance-balance recipient))
  )
    (map-set governance-balances
      { user: recipient }
      { balance: (+ current-balance amount) }
    )
    (ok true)
  )
)

;; Award survival bonus for verified tree growth
(define-private (award-survival-bonus (bond-id uint))
  (let (
    (current-rewards (default-to { total-earned: u0, last-claim-block: u0, tree-survival-bonus: u0 }
                                 (map-get? bond-rewards { bond-id: bond-id })))
    (bonus-amount u50000) ;; 0.05 STX bonus per surviving tree
  )
    (map-set bond-rewards
      { bond-id: bond-id }
      (merge current-rewards {
        tree-survival-bonus: (+ (get tree-survival-bonus current-rewards) bonus-amount)
      })
    )
    (ok true)
  )
)

;; Execute funding proposal
(define-private (execute-funding-proposal (proposal-id uint))
  (let (
    (proposal-data (unwrap! (map-get? proposals { proposal-id: proposal-id }) err-invalid-proposal))
    (funding-amount (get target-amount proposal-data))
    (project-id (unwrap! (get target-project proposal-data) (err u215)))
  )
    (asserts! (>= (var-get treasury-balance) funding-amount) err-insufficient-funds)
    
    ;; Approve project for funding
    (match (map-get? projects { project-id: project-id })
      project-data
        (begin
          (map-set projects
            { project-id: project-id }
            (merge project-data { status: "approved" })
          )
          (var-set treasury-balance (- (var-get treasury-balance) funding-amount))
          (ok true)
        )
      err-project-not-found
    )
  )
)
