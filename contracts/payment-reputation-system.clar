
;; payment-reputation-system
;; A Clarity smart contract for managing payments and reputation in a decentralized gig economy
;; Holds payments in escrow until work completion with milestone-based partial releases
;; Implements mutual rating system where both workers and clients build reputations
;; Calculates trust scores based on completed jobs and review quality
;; Handles disputes through community arbitration with staked voting

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_ESCROW_NOT_FOUND (err u101))
(define-constant ERR_INVALID_ARGS (err u102))
(define-constant ERR_INSUFFICIENT_FUNDS (err u103))
(define-constant ERR_ESCROW_ALREADY_EXISTS (err u104))
(define-constant ERR_ESCROW_NOT_ACTIVE (err u105))
(define-constant ERR_MILESTONE_NOT_FOUND (err u106))
(define-constant ERR_MILESTONE_ALREADY_COMPLETED (err u107))
(define-constant ERR_DISPUTE_NOT_FOUND (err u108))
(define-constant ERR_DISPUTE_ALREADY_RESOLVED (err u109))
(define-constant ERR_DISPUTE_VOTING_PERIOD_ENDED (err u110))
(define-constant ERR_DISPUTE_VOTING_PERIOD_ACTIVE (err u111))
(define-constant ERR_RATING_ALREADY_SUBMITTED (err u112))
(define-constant ERR_NOT_A_PARTICIPANT (err u113))

;; Platform fee percentage (1% = 0.01, 5% = 5)
(define-constant PLATFORM_FEE u5)
(define-constant DISPUTE_VOTING_PERIOD u1440) ;; Number of blocks (approximately 10 days)
(define-constant MIN_DISPUTE_STAKE u100000) ;; Minimum STX amount to stake for voting in disputes
(define-constant MIN_RATING u1)
(define-constant MAX_RATING u5)

;; Data variables
(define-data-var next-escrow-id uint u1)
(define-data-var next-dispute-id uint u1)

;; Data maps

;; Escrow data structure
(define-map escrows
  { escrow-id: uint }
  {
    client: principal,
    worker: principal,
    total-amount: uint,
    remaining-amount: uint,
    status: (string-ascii 20),
    created-at: uint,
    completed-at: (optional uint),
    service-id: uint,
    booking-id: uint
  }
)

;; Milestone data structure
(define-map milestones
  { escrow-id: uint, milestone-id: uint }
  {
    description: (string-utf8 500),
    amount: uint,
    status: (string-ascii 20),
    created-at: uint,
    completed-at: (optional uint)
  }
)

;; Milestone counter for each escrow
(define-map escrow-milestone-count
  { escrow-id: uint }
  { count: uint }
)

;; Disputes data structure
(define-map disputes
  { dispute-id: uint }
  {
    escrow-id: uint,
    initiator: principal,
    description: (string-utf8 1000),
    client-evidence: (string-utf8 1000),
    worker-evidence: (string-utf8 1000),
    status: (string-ascii 20),
    client-vote-count: uint,
    worker-vote-count: uint,
    created-at: uint,
    voting-end-height: uint,
    resolved-at: (optional uint),
    resolution-amount-to-worker: (optional uint)
  }
)

;; Dispute votes
(define-map dispute-votes
  { dispute-id: uint, voter: principal }
  {
    stake-amount: uint,
    vote-for: (string-ascii 20), ;; "client" or "worker"
    created-at: uint
  }
)

;; User reputation data
(define-map user-reputation
  { user: principal }
  {
    total-rating: uint,
    rating-count: uint,
    jobs-completed: uint,
    jobs-canceled: uint,
    disputes-won: uint,
    disputes-lost: uint,
    last-updated: uint
  }
)

;; Individual ratings
(define-map ratings
  { rater: principal, rated: principal, escrow-id: uint }
  {
    rating: uint,
    comment: (string-utf8 500),
    created-at: uint
  }
)

;; Public functions

;; Create a new escrow payment for a service booking
(define-public (create-escrow 
    (client principal)
    (worker principal)
    (amount uint)
    (service-id uint)
    (booking-id uint)
  )
  (let
    (
      (escrow-id (var-get next-escrow-id))
      (sender tx-sender)
      (curr-block-height u0)
    )
    
    ;; Ensure caller is the client
    (asserts! (is-eq sender client) ERR_NOT_AUTHORIZED)
    
    ;; Ensure amount is positive
    (asserts! (> amount u0) ERR_INVALID_ARGS)
    
    ;; Transfer STX from client to contract
    (try! (stx-transfer? amount client (as-contract tx-sender)))
    
    ;; Store escrow details
    (map-set escrows
      { escrow-id: escrow-id }
      {
        client: client,
        worker: worker,
        total-amount: amount,
        remaining-amount: amount,
        status: "active",
        created-at: curr-block-height,
        completed-at: none,
        service-id: service-id,
        booking-id: booking-id
      }
    )
    
    ;; Initialize milestone count
    (map-set escrow-milestone-count
      { escrow-id: escrow-id }
      { count: u0 }
    )
    
    ;; Increment escrow ID counter
    (var-set next-escrow-id (+ escrow-id u1))
    
    ;; Return escrow ID
    (ok escrow-id)
  )
)

;; Add a milestone to an escrow
(define-public (add-milestone
    (escrow-id uint)
    (description (string-utf8 500))
    (amount uint)
  )
  (let
    (
      (escrow (unwrap! (map-get? escrows { escrow-id: escrow-id }) ERR_ESCROW_NOT_FOUND))
      (milestone-count (default-to { count: u0 } (map-get? escrow-milestone-count { escrow-id: escrow-id })))
      (new-milestone-id (+ u1 (get count milestone-count)))
      (curr-block-height u0)
      (client (get client escrow))
    )
    
    ;; Ensure caller is the client
    (asserts! (is-eq tx-sender client) ERR_NOT_AUTHORIZED)
    
    ;; Ensure escrow is active
    (asserts! (is-eq (get status escrow) "active") ERR_ESCROW_NOT_ACTIVE)
    
    ;; Ensure milestone amount is valid
    (asserts! (and (> amount u0) (<= amount (get remaining-amount escrow))) ERR_INVALID_ARGS)
    
    ;; Store milestone details
    (map-set milestones
      { escrow-id: escrow-id, milestone-id: new-milestone-id }
      {
        description: description,
        amount: amount,
        status: "pending",
        created-at: curr-block-height,
        completed-at: none
      }
    )
    
    ;; Update milestone count
    (map-set escrow-milestone-count
      { escrow-id: escrow-id }
      { count: new-milestone-id }
    )
    
    ;; Return milestone ID
    (ok new-milestone-id)
  )
)

;; Complete a milestone
(define-public (complete-milestone
    (escrow-id uint)
    (milestone-id uint)
  )
  (let
    (
      (escrow (unwrap! (map-get? escrows { escrow-id: escrow-id }) ERR_ESCROW_NOT_FOUND))
      (milestone (unwrap! (map-get? milestones { escrow-id: escrow-id, milestone-id: milestone-id }) ERR_MILESTONE_NOT_FOUND))
      (client (get client escrow))
      (worker (get worker escrow))
      (milestone-amount (get amount milestone))
      (platform-fee-amount (mul-down milestone-amount PLATFORM_FEE))
      (worker-amount (- milestone-amount platform-fee-amount))
      (remaining-amount (- (get remaining-amount escrow) milestone-amount))
      (curr-block-height u0)
    )
    
    ;; Ensure caller is the client
    (asserts! (is-eq tx-sender client) ERR_NOT_AUTHORIZED)
    
    ;; Ensure escrow is active
    (asserts! (is-eq (get status escrow) "active") ERR_ESCROW_NOT_ACTIVE)
    
    ;; Ensure milestone is pending
    (asserts! (is-eq (get status milestone) "pending") ERR_MILESTONE_ALREADY_COMPLETED)
    
    ;; Update milestone status
    (map-set milestones
      { escrow-id: escrow-id, milestone-id: milestone-id }
      (merge milestone {
        status: "completed", 
        completed-at: (some curr-block-height)
      })
    )
    
    ;; Update escrow remaining amount
    (map-set escrows
      { escrow-id: escrow-id }
      (merge escrow { remaining-amount: remaining-amount })
    )
    
    ;; Transfer funds
    (try! (as-contract (stx-transfer? worker-amount tx-sender worker)))
    (try! (as-contract (stx-transfer? platform-fee-amount tx-sender CONTRACT_OWNER)))
    
    ;; Check if all funds are disbursed, if so, complete the escrow
    (if (is-eq remaining-amount u0)
      (begin
        (map-set escrows
          { escrow-id: escrow-id }
          (merge escrow {
            status: "completed", 
            remaining-amount: u0,
            completed-at: (some curr-block-height)
          })
        )
        
        ;; Update reputation for job completion
        (update-reputation-for-job-completion worker client escrow-id)
      )
      true
    )
    
    (ok true)
  )
)

;; Create a dispute for an escrow
(define-public (create-dispute
    (escrow-id uint)
    (description (string-utf8 1000))
  )
  (let
    (
      (escrow (unwrap! (map-get? escrows { escrow-id: escrow-id }) ERR_ESCROW_NOT_FOUND))
      (client (get client escrow))
      (worker (get worker escrow))
      (sender tx-sender)
      (is-participant (or (is-eq sender client) (is-eq sender worker)))
      (dispute-id (var-get next-dispute-id))
      (curr-block-height u0)
      (voting-end-height (+ curr-block-height DISPUTE_VOTING_PERIOD))
    )
    
    ;; Ensure caller is a participant
    (asserts! is-participant ERR_NOT_A_PARTICIPANT)
    
    ;; Ensure escrow is active
    (asserts! (is-eq (get status escrow) "active") ERR_ESCROW_NOT_ACTIVE)
    
    ;; Create the dispute
    (map-set disputes
      { dispute-id: dispute-id }
      {
        escrow-id: escrow-id,
        initiator: sender,
        description: description,
        client-evidence: u"",
        worker-evidence: u"",
        status: "open",
        client-vote-count: u0,
        worker-vote-count: u0,
        created-at: curr-block-height,
        voting-end-height: voting-end-height,
        resolved-at: none,
        resolution-amount-to-worker: none
      }
    )
    
    ;; Update escrow status
    (map-set escrows
      { escrow-id: escrow-id }
      (merge escrow { status: "disputed" })
    )
    
    ;; Increment dispute ID counter
    (var-set next-dispute-id (+ dispute-id u1))
    
    (ok dispute-id)
  )
)

;; Submit evidence for a dispute
(define-public (submit-evidence
    (dispute-id uint)
    (evidence (string-utf8 1000))
  )
  (let
    (
      (dispute (unwrap! (map-get? disputes { dispute-id: dispute-id }) ERR_DISPUTE_NOT_FOUND))
      (escrow-id (get escrow-id dispute))
      (escrow (unwrap! (map-get? escrows { escrow-id: escrow-id }) ERR_ESCROW_NOT_FOUND))
      (client (get client escrow))
      (worker (get worker escrow))
      (sender tx-sender)
      (is-client (is-eq sender client))
      (is-worker (is-eq sender worker))
      (curr-block-height u0)
    )
    
    ;; Ensure caller is a participant
    (asserts! (or is-client is-worker) ERR_NOT_A_PARTICIPANT)
    
    ;; Ensure dispute is open
    (asserts! (is-eq (get status dispute) "open") ERR_DISPUTE_ALREADY_RESOLVED)
    
    ;; Ensure voting period is still active
    (asserts! (< curr-block-height (get voting-end-height dispute)) ERR_DISPUTE_VOTING_PERIOD_ENDED)
    
    ;; Update dispute with evidence
    (map-set disputes
      { dispute-id: dispute-id }
      (merge dispute {
        client-evidence: (if is-client evidence (get client-evidence dispute)),
        worker-evidence: (if is-worker evidence (get worker-evidence dispute))
      })
    )
    
    (ok true)
  )
)

;; Vote on a dispute
(define-public (vote-on-dispute
    (dispute-id uint)
    (vote-for (string-ascii 20))
    (stake-amount uint)
  )
  (let
    (
      (dispute (unwrap! (map-get? disputes { dispute-id: dispute-id }) ERR_DISPUTE_NOT_FOUND))
      (escrow-id (get escrow-id dispute))
      (escrow (unwrap! (map-get? escrows { escrow-id: escrow-id }) ERR_ESCROW_NOT_FOUND))
      (client (get client escrow))
      (worker (get worker escrow))
      (sender tx-sender)
      (is-client (is-eq sender client))
      (is-worker (is-eq sender worker))
      (curr-block-height u0)
      (vote-for-client (is-eq vote-for "client"))
      (vote-for-worker (is-eq vote-for "worker"))
      (client-vote-count (get client-vote-count dispute))
      (worker-vote-count (get worker-vote-count dispute))
    )
    
    ;; Ensure caller is not a participant
    (asserts! (not (or is-client is-worker)) ERR_NOT_AUTHORIZED)
    
    ;; Ensure dispute is open
    (asserts! (is-eq (get status dispute) "open") ERR_DISPUTE_ALREADY_RESOLVED)
    
    ;; Ensure voting period is still active
    (asserts! (< curr-block-height (get voting-end-height dispute)) ERR_DISPUTE_VOTING_PERIOD_ENDED)
    
    ;; Ensure vote is for client or worker
    (asserts! (or vote-for-client vote-for-worker) ERR_INVALID_ARGS)
    
    ;; Ensure stake amount is valid
    (asserts! (>= stake-amount MIN_DISPUTE_STAKE) ERR_INVALID_ARGS)
    
    ;; Transfer stake to contract
    (try! (stx-transfer? stake-amount sender (as-contract tx-sender)))
    
    ;; Store vote
    (map-set dispute-votes
      { dispute-id: dispute-id, voter: sender }
      {
        stake-amount: stake-amount,
        vote-for: vote-for,
        created-at: curr-block-height
      }
    )
    
    ;; Update vote counts
    (map-set disputes
      { dispute-id: dispute-id }
      (merge dispute {
        client-vote-count: (if vote-for-client (+ client-vote-count stake-amount) client-vote-count),
        worker-vote-count: (if vote-for-worker (+ worker-vote-count stake-amount) worker-vote-count)
      })
    )
    
    (ok true)
  )
)

;; Resolve a dispute
(define-public (resolve-dispute (dispute-id uint))
  (let
    (
      (dispute (unwrap! (map-get? disputes { dispute-id: dispute-id }) ERR_DISPUTE_NOT_FOUND))
      (escrow-id (get escrow-id dispute))
      (escrow (unwrap! (map-get? escrows { escrow-id: escrow-id }) ERR_ESCROW_NOT_FOUND))
      (client (get client escrow))
      (worker (get worker escrow))
      (remaining-amount (get remaining-amount escrow))
      (client-vote-count (get client-vote-count dispute))
      (worker-vote-count (get worker-vote-count dispute))
      (client-wins (> client-vote-count worker-vote-count))
      (worker-amount (if client-wins u0 remaining-amount))
      (client-amount (- remaining-amount worker-amount))
      (curr-block-height u0)
    )
    
    ;; Ensure dispute is open
    (asserts! (is-eq (get status dispute) "open") ERR_DISPUTE_ALREADY_RESOLVED)
    
    ;; Ensure voting period has ended
    (asserts! (>= curr-block-height (get voting-end-height dispute)) ERR_DISPUTE_VOTING_PERIOD_ACTIVE)
    
    ;; Update dispute status
    (map-set disputes
      { dispute-id: dispute-id }
      (merge dispute {
        status: "resolved",
        resolved-at: (some curr-block-height),
        resolution-amount-to-worker: (some worker-amount)
      })
    )
    
    ;; Update escrow status
    (map-set escrows
      { escrow-id: escrow-id }
      (merge escrow {
        status: "disputed_resolved",
        remaining-amount: u0,
        completed-at: (some curr-block-height)
      })
    )
    
    ;; Transfer funds
    (if (> client-amount u0)
      (try! (as-contract (stx-transfer? client-amount tx-sender client)))
      true
    )
    
    (if (> worker-amount u0)
      (try! (as-contract (stx-transfer? worker-amount tx-sender worker)))
      true
    )
    
    ;; Update reputation for dispute resolution
    (update-reputation-for-dispute-resolution worker client dispute-id client-wins)
    
    (ok true)
  )
)

;; Submit a rating for a completed job
(define-public (submit-rating
    (escrow-id uint)
    (rated principal)
    (rating uint)
    (comment (string-utf8 500))
  )
  (let
    (
      (escrow (unwrap! (map-get? escrows { escrow-id: escrow-id }) ERR_ESCROW_NOT_FOUND))
      (client (get client escrow))
      (worker (get worker escrow))
      (rater tx-sender)
      (is-client (is-eq rater client))
      (is-worker (is-eq rater worker))
      (is-rated-client (is-eq rated client))
      (is-rated-worker (is-eq rated worker))
      (escrow-complete (or (is-eq (get status escrow) "completed") (is-eq (get status escrow) "disputed_resolved")))
      (curr-block-height u0)
    )
    
    ;; Ensure caller is a participant
    (asserts! (or is-client is-worker) ERR_NOT_A_PARTICIPANT)
    
    ;; Ensure rated user is a participant
    (asserts! (or is-rated-client is-rated-worker) ERR_NOT_A_PARTICIPANT)
    
    ;; Ensure rater is not rating themselves
    (asserts! (not (is-eq rater rated)) ERR_INVALID_ARGS)
    
    ;; Ensure escrow is complete
    (asserts! escrow-complete ERR_ESCROW_NOT_ACTIVE)
    
    ;; Ensure rating hasn't already been submitted
    (asserts! (is-none (map-get? ratings { rater: rater, rated: rated, escrow-id: escrow-id })) ERR_RATING_ALREADY_SUBMITTED)
    
    ;; Ensure rating is within valid range
    (asserts! (and (>= rating MIN_RATING) (<= rating MAX_RATING)) ERR_INVALID_ARGS)
    
    ;; Store the rating
    (map-set ratings
      { rater: rater, rated: rated, escrow-id: escrow-id }
      {
        rating: rating,
        comment: comment,
        created-at: curr-block-height
      }
    )
    
    ;; Update user reputation
    (let
      (
        (reputation (default-to {
          total-rating: u0,
          rating-count: u0,
          jobs-completed: u0,
          jobs-canceled: u0,
          disputes-won: u0,
          disputes-lost: u0,
          last-updated: u0
        } (map-get? user-reputation { user: rated })))
        (total-rating (+ (get total-rating reputation) rating))
        (rating-count (+ (get rating-count reputation) u1))
      )
      (map-set user-reputation
        { user: rated }
        (merge reputation {
          total-rating: total-rating,
          rating-count: rating-count,
          last-updated: curr-block-height
        })
      )
    )
    
    (ok true)
  )
)

;; Cancel an escrow (by client only)
(define-public (cancel-escrow (escrow-id uint))
  (let
    (
      (escrow (unwrap! (map-get? escrows { escrow-id: escrow-id }) ERR_ESCROW_NOT_FOUND))
      (client (get client escrow))
      (worker (get worker escrow))
      (remaining-amount (get remaining-amount escrow))
      (curr-block-height u0)
    )
    
    ;; Ensure caller is the client
    (asserts! (is-eq tx-sender client) ERR_NOT_AUTHORIZED)
    
    ;; Ensure escrow is active
    (asserts! (is-eq (get status escrow) "active") ERR_ESCROW_NOT_ACTIVE)
    
    ;; Update escrow status
    (map-set escrows
      { escrow-id: escrow-id }
      (merge escrow {
        status: "cancelled",
        remaining-amount: u0,
        completed-at: (some curr-block-height)
      })
    )
    
    ;; Return funds to client
    (try! (as-contract (stx-transfer? remaining-amount tx-sender client)))
    
    ;; Update reputation for job cancellation
    (update-reputation-for-job-cancellation worker client)
    
    (ok true)
  )
)

;; Read-only functions

;; Get escrow details
(define-read-only (get-escrow (escrow-id uint))
  (map-get? escrows { escrow-id: escrow-id })
)

;; Get milestone details
(define-read-only (get-milestone (escrow-id uint) (milestone-id uint))
  (map-get? milestones { escrow-id: escrow-id, milestone-id: milestone-id })
)

;; Get dispute details
(define-read-only (get-dispute (dispute-id uint))
  (map-get? disputes { dispute-id: dispute-id })
)

;; Get user reputation
(define-read-only (get-user-reputation (user principal))
  (default-to {
    total-rating: u0,
    rating-count: u0,
    jobs-completed: u0,
    jobs-canceled: u0,
    disputes-won: u0,
    disputes-lost: u0,
    last-updated: u0
  } (map-get? user-reputation { user: user }))
)

;; Get user average rating
(define-read-only (get-user-average-rating (user principal))
  (let
    (
      (reputation (get-user-reputation user))
      (total-rating (get total-rating reputation))
      (rating-count (get rating-count reputation))
    )
    (if (is-eq rating-count u0)
      u0
      (/ total-rating rating-count)
    )
  )
)

;; Get specific rating
(define-read-only (get-rating (rater principal) (rated principal) (escrow-id uint))
  (map-get? ratings { rater: rater, rated: rated, escrow-id: escrow-id })
)

;; Private functions

;; Helper function to calculate percentage
(define-private (mul-down (a uint) (b uint))
  (/ (* a b) u100)
)

;; Update reputation for job completion
(define-private (update-reputation-for-job-completion (worker principal) (client principal) (escrow-id uint))
  (begin
    ;; Update worker reputation
    (let
      (
        (worker-rep (get-user-reputation worker))
        (jobs-completed (+ (get jobs-completed worker-rep) u1))
      )
      (map-set user-reputation
        { user: worker }
        (merge worker-rep {
          jobs-completed: jobs-completed,
          last-updated: u0
        })
      )
    )
    true
  )
)

;; Update reputation for job cancellation
(define-private (update-reputation-for-job-cancellation (worker principal) (client principal))
  (begin
    ;; Update worker reputation
    (let
      (
        (worker-rep (get-user-reputation worker))
        (jobs-canceled (+ (get jobs-canceled worker-rep) u1))
      )
      (map-set user-reputation
        { user: worker }
        (merge worker-rep {
          jobs-canceled: jobs-canceled,
          last-updated: u0
        })
      )
    )
    true
  )
)

;; Update reputation for dispute resolution
(define-private (update-reputation-for-dispute-resolution (worker principal) (client principal) (dispute-id uint) (client-wins bool))
  (begin
    ;; Update worker reputation
    (let
      (
        (worker-rep (get-user-reputation worker))
        (worker-disputes-won (get disputes-won worker-rep))
        (worker-disputes-lost (get disputes-lost worker-rep))
        (new-worker-disputes-won (if (not client-wins) (+ worker-disputes-won u1) worker-disputes-won))
        (new-worker-disputes-lost (if client-wins (+ worker-disputes-lost u1) worker-disputes-lost))
      )
      (map-set user-reputation
        { user: worker }
        (merge worker-rep {
          disputes-won: new-worker-disputes-won,
          disputes-lost: new-worker-disputes-lost,
          last-updated: u0
        })
      )
    )
    
    ;; Update client reputation
    (let
      (
        (client-rep (get-user-reputation client))
        (client-disputes-won (get disputes-won client-rep))
        (client-disputes-lost (get disputes-lost client-rep))
        (new-client-disputes-won (if client-wins (+ client-disputes-won u1) client-disputes-won))
        (new-client-disputes-lost (if (not client-wins) (+ client-disputes-lost u1) client-disputes-lost))
      )
      (map-set user-reputation
        { user: client }
        (merge client-rep {
          disputes-won: new-client-disputes-won,
          disputes-lost: new-client-disputes-lost,
          last-updated: u0
        })
      )
    )
    
    true
  )
)

