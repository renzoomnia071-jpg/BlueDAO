;; BlueDAO Marine Funding Contract
;; A comprehensive smart contract for funding marine biodiversity projects
;; Handles project proposals, voting, funding, and milestone tracking

;; =================================================================================
;; CONSTANTS AND ERROR CODES
;; =================================================================================

;; Contract deployer (DAO admin)
(define-constant contract-owner tx-sender)

;; Error codes
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-insufficient-funds (err u104))
(define-constant err-voting-closed (err u105))
(define-constant err-already-voted (err u106))
(define-constant err-project-not-approved (err u107))
(define-constant err-milestone-incomplete (err u108))
(define-constant err-invalid-status (err u109))
(define-constant err-proposal-exists (err u110))

;; Project status constants
(define-constant status-proposed u0)
(define-constant status-voting u1)
(define-constant status-approved u2)
(define-constant status-active u3)
(define-constant status-completed u4)
(define-constant status-rejected u5)

;; Voting constants
(define-constant voting-period u1440) ;; 1440 blocks (~10 days)
(define-constant min-votes-required u10)
(define-constant approval-threshold u60) ;; 60% approval needed

;; =================================================================================
;; DATA STRUCTURES
;; =================================================================================

;; DAO Treasury fungible token
(define-fungible-token blue-token)

;; Member registry with voting power
(define-map members 
  principal 
  {
    voting-power: uint,
    reputation: uint,
    joined-block: uint,
    active: bool
  }
)

;; Project proposals
(define-map projects
  uint ;; project-id
  {
    title: (string-ascii 100),
    description: (string-ascii 500),
    proposer: principal,
    funding-requested: uint,
    funding-received: uint,
    status: uint,
    created-block: uint,
    voting-end-block: uint,
    votes-for: uint,
    votes-against: uint,
    total-votes: uint,
    milestones-completed: uint,
    total-milestones: uint
  }
)

;; Individual votes on projects
(define-map votes
  {project-id: uint, voter: principal}
  {
    vote-power: uint,
    vote-direction: bool, ;; true = for, false = against
    block-height: uint
  }
)

;; Project milestones
(define-map milestones
  {project-id: uint, milestone-id: uint}
  {
    description: (string-ascii 200),
    funding-amount: uint,
    completed: bool,
    completion-block: uint,
    evidence-hash: (string-ascii 64)
  }
)

;; DAO treasury balance tracking
(define-data-var treasury-balance uint u0)

;; Project counter for unique IDs
(define-data-var next-project-id uint u1)

;; DAO governance settings
(define-map dao-settings
  (string-ascii 50)
  uint
)

;; =================================================================================
;; MEMBER MANAGEMENT FUNCTIONS
;; =================================================================================

;; Register as a DAO member
(define-public (join-dao (initial-tokens uint))
  (let (
    (member-data {
      voting-power: initial-tokens,
      reputation: u1,
      joined-block: stacks-block-height,
      active: true
    })
  )
    (if (is-none (map-get? members tx-sender))
      (begin
        (map-set members tx-sender member-data)
        (try! (ft-mint? blue-token initial-tokens tx-sender))
        (ok true)
      )
      err-proposal-exists
    )
  )
)

;; Get member information
(define-read-only (get-member (member principal))
  (map-get? members member)
)

;; Update member voting power (only contract owner)
(define-public (update-voting-power (member principal) (new-power uint))
  (if (is-eq tx-sender contract-owner)
    (match (map-get? members member)
      member-data
      (begin
        (map-set members member 
          (merge member-data {voting-power: new-power})
        )
        (ok true)
      )
      err-not-found
    )
    err-owner-only
  )
)

;; =================================================================================
;; PROJECT PROPOSAL FUNCTIONS
;; =================================================================================

;; Submit a new project proposal
(define-public (submit-proposal 
  (title (string-ascii 100))
  (description (string-ascii 500))
  (funding-amount uint)
  (milestone-count uint)
)
  (let (
    (project-id (var-get next-project-id))
    (project-data {
      title: title,
      description: description,
      proposer: tx-sender,
      funding-requested: funding-amount,
      funding-received: u0,
      status: status-proposed,
      created-block: stacks-block-height,
      voting-end-block: (+ stacks-block-height voting-period),
      votes-for: u0,
      votes-against: u0,
      total-votes: u0,
      milestones-completed: u0,
      total-milestones: milestone-count
    })
  )
    (if (and (> funding-amount u0) (> milestone-count u0))
      (begin
        (map-set projects project-id project-data)
        (var-set next-project-id (+ project-id u1))
        (ok project-id)
      )
      err-invalid-amount
    )
  )
)

;; Get project details
(define-read-only (get-project (project-id uint))
  (map-get? projects project-id)
)

;; Start voting period for a project (only contract owner)
(define-public (start-voting (project-id uint))
  (if (is-eq tx-sender contract-owner)
    (match (map-get? projects project-id)
      project-data
      (if (is-eq (get status project-data) status-proposed)
        (begin
          (map-set projects project-id
            (merge project-data {
              status: status-voting,
              voting-end-block: (+ stacks-block-height voting-period)
            })
          )
          (ok true)
        )
        err-invalid-status
      )
      err-not-found
    )
    err-owner-only
  )
)

;; =================================================================================
;; VOTING FUNCTIONS
;; =================================================================================

;; Vote on a project proposal
(define-public (vote-on-project (project-id uint) (vote-for bool))
  (let (
    (voter tx-sender)
    (vote-key {project-id: project-id, voter: voter})
  )
    (match (map-get? members voter)
      member-data
      (if (get active member-data)
        (match (map-get? projects project-id)
          project-data
          (if (and 
                (is-eq (get status project-data) status-voting)
                (< stacks-block-height (get voting-end-block project-data))
                (is-none (map-get? votes vote-key))
              )
            (let (
              (vote-power (get voting-power member-data))
              (new-votes-for (if vote-for 
                              (+ (get votes-for project-data) vote-power)
                              (get votes-for project-data)))
              (new-votes-against (if vote-for
                                  (get votes-against project-data)
                                  (+ (get votes-against project-data) vote-power)))
            )
              (map-set votes vote-key {
                vote-power: vote-power,
                vote-direction: vote-for,
                block-height: stacks-block-height
              })
              (map-set projects project-id
                (merge project-data {
                  votes-for: new-votes-for,
                  votes-against: new-votes-against,
                  total-votes: (+ (get total-votes project-data) vote-power)
                })
              )
              (ok true)
            )
            (if (is-some (map-get? votes vote-key))
              err-already-voted
              err-voting-closed
            )
          )
          err-not-found
        )
        err-unauthorized
      )
      err-not-found
    )
  )
)

;; Finalize voting and determine project approval
(define-public (finalize-voting (project-id uint))
  (match (map-get? projects project-id)
    project-data
    (if (and 
          (is-eq (get status project-data) status-voting)
          (>= stacks-block-height (get voting-end-block project-data))
        )
      (let (
        (total-votes (get total-votes project-data))
        (votes-for (get votes-for project-data))
        (approval-percentage (if (> total-votes u0)
                               (/ (* votes-for u100) total-votes)
                               u0))
        (approved (and 
                    (>= total-votes min-votes-required)
                    (>= approval-percentage approval-threshold)
                  ))
      )
        (map-set projects project-id
          (merge project-data {
            status: (if approved status-approved status-rejected)
          })
        )
        (ok approved)
      )
      err-voting-closed
    )
    err-not-found
  )
)

;; =================================================================================
;; FUNDING FUNCTIONS
;; =================================================================================

;; Contribute funds to DAO treasury
(define-public (contribute-to-treasury (amount uint))
  (if (> amount u0)
    (begin
      (try! (ft-mint? blue-token amount contract-owner))
      (var-set treasury-balance (+ (var-get treasury-balance) amount))
      (ok true)
    )
    err-invalid-amount
  )
)

;; Fund an approved project
(define-public (fund-project (project-id uint))
  (if (is-eq tx-sender contract-owner)
    (match (map-get? projects project-id)
      project-data
      (if (is-eq (get status project-data) status-approved)
        (let (
          (funding-needed (get funding-requested project-data))
          (current-treasury (var-get treasury-balance))
        )
          (if (>= current-treasury funding-needed)
            (begin
              (var-set treasury-balance (- current-treasury funding-needed))
              (map-set projects project-id
                (merge project-data {
                  funding-received: funding-needed,
                  status: status-active
                })
              )
              (ok true)
            )
            err-insufficient-funds
          )
        )
        err-project-not-approved
      )
      err-not-found
    )
    err-owner-only
  )
)

;; =================================================================================
;; MILESTONE MANAGEMENT FUNCTIONS
;; =================================================================================

;; Add a milestone to a project
(define-public (add-milestone 
  (project-id uint)
  (milestone-id uint)
  (description (string-ascii 200))
  (funding-amount uint)
)
  (match (map-get? projects project-id)
    project-data
    (if (is-eq tx-sender (get proposer project-data))
      (begin
        (map-set milestones 
          {project-id: project-id, milestone-id: milestone-id}
          {
            description: description,
            funding-amount: funding-amount,
            completed: false,
            completion-block: u0,
            evidence-hash: ""
          }
        )
        (ok true)
      )
      err-unauthorized
    )
    err-not-found
  )
)

;; Complete a milestone
(define-public (complete-milestone 
  (project-id uint)
  (milestone-id uint)
  (evidence-hash (string-ascii 64))
)
  (let (
    (milestone-key {project-id: project-id, milestone-id: milestone-id})
  )
    (match (map-get? projects project-id)
      project-data
      (if (is-eq tx-sender (get proposer project-data))
        (match (map-get? milestones milestone-key)
          milestone-data
          (if (not (get completed milestone-data))
            (begin
              (map-set milestones milestone-key
                (merge milestone-data {
                  completed: true,
                  completion-block: stacks-block-height,
                  evidence-hash: evidence-hash
                })
              )
              (map-set projects project-id
                (merge project-data {
                  milestones-completed: (+ (get milestones-completed project-data) u1)
                })
              )
              (ok true)
            )
            err-milestone-incomplete
          )
          err-not-found
        )
        err-unauthorized
      )
      err-not-found
    )
  )
)

;; =================================================================================
;; READ-ONLY QUERY FUNCTIONS
;; =================================================================================

;; Get treasury balance
(define-read-only (get-treasury-balance)
  (var-get treasury-balance)
)

;; Get next project ID
(define-read-only (get-next-project-id)
  (var-get next-project-id)
)

;; Get vote information
(define-read-only (get-vote (project-id uint) (voter principal))
  (map-get? votes {project-id: project-id, voter: voter})
)

;; Get milestone information
(define-read-only (get-milestone (project-id uint) (milestone-id uint))
  (map-get? milestones {project-id: project-id, milestone-id: milestone-id})
)

;; Get member's token balance
(define-read-only (get-token-balance (account principal))
  (ft-get-balance blue-token account)
)

;; Check if project voting is active
(define-read-only (is-voting-active (project-id uint))
  (match (map-get? projects project-id)
    project-data
    (and 
      (is-eq (get status project-data) status-voting)
      (< stacks-block-height (get voting-end-block project-data))
    )
    false
  )
)

;; Calculate project completion percentage
(define-read-only (get-project-completion (project-id uint))
  (match (map-get? projects project-id)
    project-data
    (let (
      (completed (get milestones-completed project-data))
      (total (get total-milestones project-data))
    )
      (if (> total u0)
        (/ (* completed u100) total)
        u0
      )
    )
    u0
  )
)

;; =================================================================================
;; ADMINISTRATIVE FUNCTIONS
;; =================================================================================

;; Update DAO settings (only contract owner)
(define-public (update-dao-setting (setting-name (string-ascii 50)) (value uint))
  (if (is-eq tx-sender contract-owner)
    (begin
      (map-set dao-settings setting-name value)
      (ok true)
    )
    err-owner-only
  )
)

;; Get DAO setting
(define-read-only (get-dao-setting (setting-name (string-ascii 50)))
  (default-to u0 (map-get? dao-settings setting-name))
)

;; Emergency pause function (only contract owner)
(define-public (emergency-pause)
  (if (is-eq tx-sender contract-owner)
    (begin
      (map-set dao-settings "paused" u1)
      (ok true)
    )
    err-owner-only
  )
)

;; =================================================================================
;; INITIALIZATION
;; =================================================================================

;; Initialize DAO settings
(map-set dao-settings "paused" u0)
(map-set dao-settings "version" u1)
(map-set dao-settings "min-proposal-amount" u1000)

