(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_NOT_FOUND (err u101))
(define-constant ERR_ALREADY_EXISTS (err u102))
(define-constant ERR_INSUFFICIENT_SHARES (err u103))
(define-constant ERR_INVALID_AMOUNT (err u104))
(define-constant ERR_NOT_MEMBER (err u105))
(define-constant ERR_VOTING_CLOSED (err u106))
(define-constant ERR_ALREADY_VOTED (err u107))
(define-constant ERR_INSUFFICIENT_BALANCE (err u108))

(define-data-var total-shares uint u0)
(define-data-var total-members uint u0)
(define-data-var co-op-name (string-ascii 64) "")
(define-data-var dividend-pool uint u0)
(define-data-var next-proposal-id uint u1)

(define-map members
  { address: principal }
  {
    shares: uint,
    joined-at: uint,
    is-active: bool,
    votes-cast: uint
  }
)

(define-map share-transactions
  { tx-id: uint }
  {
    from: principal,
    to: principal,
    amount: uint,
    timestamp: uint,
    tx-type: (string-ascii 20)
  }
)

(define-map proposals
  { proposal-id: uint }
  {
    title: (string-ascii 100),
    description: (string-ascii 500),
    proposer: principal,
    created-at: uint,
    expires-at: uint,
    yes-votes: uint,
    no-votes: uint,
    executed: bool
  }
)

(define-map proposal-votes
  { proposal-id: uint, voter: principal }
  { vote: bool, weight: uint }
)

(define-data-var next-tx-id uint u1)

(define-public (initialize-co-op (name (string-ascii 64)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (var-set co-op-name name)
    (ok true)
  )
)

(define-public (register-member (member principal) (initial-shares uint))
  (let
    (
      (current-member (map-get? members { address: member }))
    )
    (begin
      (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
      (asserts! (is-none current-member) ERR_ALREADY_EXISTS)
      (asserts! (> initial-shares u0) ERR_INVALID_AMOUNT)
      
      (map-set members
        { address: member }
        {
          shares: initial-shares,
          joined-at: stacks-block-height,
          is-active: true,
          votes-cast: u0
        }
      )
      
      (var-set total-shares (+ (var-get total-shares) initial-shares))
      (var-set total-members (+ (var-get total-members) u1))
      
      (record-transaction member member initial-shares "INITIAL_ISSUE")
      
      (ok true)
    )
  )
)

(define-public (transfer-shares (to principal) (amount uint))
  (let
    (
      (sender-data (unwrap! (map-get? members { address: tx-sender }) ERR_NOT_MEMBER))
      (recipient-data (map-get? members { address: to }))
      (sender-shares (get shares sender-data))
    )
    (begin
      (asserts! (>= sender-shares amount) ERR_INSUFFICIENT_SHARES)
      (asserts! (> amount u0) ERR_INVALID_AMOUNT)
      (asserts! (get is-active sender-data) ERR_NOT_MEMBER)
      
      (map-set members
        { address: tx-sender }
        (merge sender-data { shares: (- sender-shares amount) })
      )
      
      (match recipient-data
        recipient-info
        (map-set members
          { address: to }
          (merge recipient-info { shares: (+ (get shares recipient-info) amount) })
        )
        (map-set members
          { address: to }
          {
            shares: amount,
            joined-at: stacks-block-height,
            is-active: true,
            votes-cast: u0
          }
        )
      )
      
      (if (is-none recipient-data)
        (var-set total-members (+ (var-get total-members) u1))
        true
      )
      
      (record-transaction tx-sender to amount "TRANSFER")
      
      (ok true)
    )
  )
)

(define-public (issue-new-shares (member principal) (amount uint))
  (let
    (
      (member-data (map-get? members { address: member }))
    )
    (begin
      (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
      (asserts! (> amount u0) ERR_INVALID_AMOUNT)
      
      (match member-data
        existing-member
        (map-set members
          { address: member }
          (merge existing-member { shares: (+ (get shares existing-member) amount) })
        )
        (begin
          (map-set members
            { address: member }
            {
              shares: amount,
              joined-at: stacks-block-height,
              is-active: true,
              votes-cast: u0
            }
          )
          (var-set total-members (+ (var-get total-members) u1))
        )
      )
      
      (var-set total-shares (+ (var-get total-shares) amount))
      (record-transaction CONTRACT_OWNER member amount "ISSUANCE")
      
      (ok true)
    )
  )
)

(define-public (distribute-dividends (total-dividend uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (> total-dividend u0) ERR_INVALID_AMOUNT)
    
    (var-set dividend-pool (+ (var-get dividend-pool) total-dividend))
    
    (ok true)
  )
)

(define-public (claim-dividend)
  (let
    (
      (member-data (unwrap! (map-get? members { address: tx-sender }) ERR_NOT_MEMBER))
      (member-shares (get shares member-data))
      (total-supply (var-get total-shares))
      (available-dividends (var-get dividend-pool))
      (member-dividend (/ (* available-dividends member-shares) total-supply))
    )
    (begin
      (asserts! (get is-active member-data) ERR_NOT_MEMBER)
      (asserts! (> member-dividend u0) ERR_INSUFFICIENT_BALANCE)
      
      (var-set dividend-pool (- available-dividends member-dividend))
      
      (ok member-dividend)
    )
  )
)

(define-public (create-proposal (title (string-ascii 100)) (description (string-ascii 500)) (duration uint))
  (let
    (
      (proposal-id (var-get next-proposal-id))
      (member-data (unwrap! (map-get? members { address: tx-sender }) ERR_NOT_MEMBER))
    )
    (begin
      (asserts! (get is-active member-data) ERR_NOT_MEMBER)
      (asserts! (> duration u0) ERR_INVALID_AMOUNT)
      
      (map-set proposals
        { proposal-id: proposal-id }
        {
          title: title,
          description: description,
          proposer: tx-sender,
          created-at: stacks-block-height,
          expires-at: (+ stacks-block-height duration),
          yes-votes: u0,
          no-votes: u0,
          executed: false
        }
      )
      
      (var-set next-proposal-id (+ proposal-id u1))
      
      (ok proposal-id)
    )
  )
)

(define-public (vote-on-proposal (proposal-id uint) (vote bool))
  (let
    (
      (proposal-data (unwrap! (map-get? proposals { proposal-id: proposal-id }) ERR_NOT_FOUND))
      (member-data (unwrap! (map-get? members { address: tx-sender }) ERR_NOT_MEMBER))
      (existing-vote (map-get? proposal-votes { proposal-id: proposal-id, voter: tx-sender }))
      (member-shares (get shares member-data))
      (current-block stacks-block-height)
    )
    (begin
      (asserts! (get is-active member-data) ERR_NOT_MEMBER)
      (asserts! (< current-block (get expires-at proposal-data)) ERR_VOTING_CLOSED)
      (asserts! (is-none existing-vote) ERR_ALREADY_VOTED)
      (asserts! (> member-shares u0) ERR_INSUFFICIENT_SHARES)
      
      (map-set proposal-votes
        { proposal-id: proposal-id, voter: tx-sender }
        { vote: vote, weight: member-shares }
      )
      
      (if vote
        (map-set proposals
          { proposal-id: proposal-id }
          (merge proposal-data { yes-votes: (+ (get yes-votes proposal-data) member-shares) })
        )
        (map-set proposals
          { proposal-id: proposal-id }
          (merge proposal-data { no-votes: (+ (get no-votes proposal-data) member-shares) })
        )
      )
      
      (map-set members
        { address: tx-sender }
        (merge member-data { votes-cast: (+ (get votes-cast member-data) u1) })
      )
      
      (ok true)
    )
  )
)

(define-private (record-transaction (from principal) (to principal) (amount uint) (tx-type (string-ascii 20)))
  (let
    (
      (tx-id (var-get next-tx-id))
    )
    (begin
      (map-set share-transactions
        { tx-id: tx-id }
        {
          from: from,
          to: to,
          amount: amount,
          timestamp: stacks-block-height,
          tx-type: tx-type
        }
      )
      (var-set next-tx-id (+ tx-id u1))
      tx-id
    )
  )
)

(define-read-only (get-member-info (member principal))
  (map-get? members { address: member })
)

(define-read-only (get-total-shares)
  (var-get total-shares)
)

(define-read-only (get-total-members)
  (var-get total-members)
)

(define-read-only (get-co-op-name)
  (var-get co-op-name)
)

(define-read-only (get-dividend-pool)
  (var-get dividend-pool)
)

(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals { proposal-id: proposal-id })
)

(define-read-only (get-transaction (tx-id uint))
  (map-get? share-transactions { tx-id: tx-id })
)

(define-read-only (get-member-dividend-share (member principal))
  (match (map-get? members { address: member })
    member-data
    (let
      (
        (member-shares (get shares member-data))
        (total-supply (var-get total-shares))
        (available-dividends (var-get dividend-pool))
      )
      (if (> total-supply u0)
        (some (/ (* available-dividends member-shares) total-supply))
        none
      )
    )
    none
  )
)

(define-read-only (get-proposal-result (proposal-id uint))
  (match (map-get? proposals { proposal-id: proposal-id })
    proposal-data
    (let
      (
        (yes-votes (get yes-votes proposal-data))
        (no-votes (get no-votes proposal-data))
        (total-votes (+ yes-votes no-votes))
        (expires-at (get expires-at proposal-data))
        (current-block stacks-block-height)
      )
      (some {
        proposal-id: proposal-id,
        yes-votes: yes-votes,
        no-votes: no-votes,
        total-votes: total-votes,
        passed: (and (>= current-block expires-at) (> yes-votes no-votes)),
        expired: (>= current-block expires-at)
      })
    )
    none
  )
)
