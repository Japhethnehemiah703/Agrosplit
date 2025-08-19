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
(define-constant ERR_POOL_NOT_FOUND (err u109))
(define-constant ERR_DISTRIBUTION_LOCKED (err u110))
(define-constant ERR_ALREADY_CLAIMED (err u111))
(define-constant ERR_POOL_INACTIVE (err u112))
(define-constant ERR_INVALID_PERIOD (err u113))
(define-constant ERR_LOAN_NOT_FOUND (err u114))
(define-constant ERR_LOAN_EXPIRED (err u115))
(define-constant ERR_INSUFFICIENT_COLLATERAL (err u116))
(define-constant ERR_LOAN_ACTIVE (err u117))
(define-constant ERR_NOT_BORROWER (err u118))
(define-constant ERR_NOT_LENDER (err u119))
(define-constant ERR_LOAN_DEFAULTED (err u120))
(define-constant ERR_ALREADY_FUNDED (err u121))
(define-constant ERR_INSUFFICIENT_LENDING_BALANCE (err u122))

(define-data-var total-shares uint u0)
(define-data-var total-members uint u0)
(define-data-var co-op-name (string-ascii 64) "")
(define-data-var dividend-pool uint u0)
(define-data-var next-proposal-id uint u1)
(define-data-var next-pool-id uint u1)
(define-data-var next-loan-id uint u1)
(define-data-var total-lending-pool uint u0)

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

(define-map profit-pools
  { pool-id: uint }
  {
    name: (string-ascii 100),
    total-amount: uint,
    distribution-start: uint,
    vesting-period: uint,
    participation-multiplier: uint,
    is-active: bool,
    created-at: uint,
    min-participation-blocks: uint
  }
)

(define-map pool-member-claims
  { pool-id: uint, member: principal }
  {
    claimed-amount: uint,
    last-claim-block: uint,
    participation-score: uint,
    eligible-amount: uint
  }
)

(define-map member-participation
  { member: principal, period-start: uint }
  {
    blocks-active: uint,
    transactions-count: uint,
    proposals-created: uint,
    votes-cast: uint
  }
)

(define-map loan-requests
  { loan-id: uint }
  {
    borrower: principal,
    amount-requested: uint,
    interest-rate: uint,
    collateral-shares: uint,
    duration-blocks: uint,
    purpose: (string-ascii 200),
    created-at: uint,
    expires-at: uint,
    status: (string-ascii 20),
    lender: (optional principal),
    amount-funded: uint,
    repayment-due: uint,
    total-repayment: uint
  }
)

(define-map member-lending-balances
  { member: principal }
  {
    available-balance: uint,
    locked-in-loans: uint,
    total-lent: uint,
    interest-earned: uint
  }
)

(define-map loan-repayments
  { loan-id: uint, payment-number: uint }
  {
    amount: uint,
    interest-portion: uint,
    principal-portion: uint,
    payment-date: uint,
    remaining-balance: uint
  }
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
      (update-member-participation tx-sender)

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
      (update-member-participation tx-sender)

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
      
      (update-member-participation tx-sender)

          (ok true)
          )
          )
)

(define-public (create-profit-pool (name (string-ascii 100)) (amount uint) (vesting-period uint) (participation-multiplier uint) (min-participation-blocks uint))
  (let
    (
      (pool-id (var-get next-pool-id))
    )
    (begin
      (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
      (asserts! (> amount u0) ERR_INVALID_AMOUNT)
      (asserts! (> vesting-period u0) ERR_INVALID_PERIOD)
      (asserts! (<= participation-multiplier u200) ERR_INVALID_AMOUNT)
      (asserts! (> min-participation-blocks u0) ERR_INVALID_PERIOD)
      
      (map-set profit-pools
        { pool-id: pool-id }
        {
          name: name,
          total-amount: amount,
          distribution-start: stacks-block-height,
          vesting-period: vesting-period,
          participation-multiplier: participation-multiplier,
          is-active: true,
          created-at: stacks-block-height,
          min-participation-blocks: min-participation-blocks
        }
      )
      
      (var-set next-pool-id (+ pool-id u1))
      
      (ok pool-id)
    )
  )
)

(define-public (claim-from-profit-pool (pool-id uint))
  (let
    (
      (pool-data (unwrap! (map-get? profit-pools { pool-id: pool-id }) ERR_POOL_NOT_FOUND))
      (member-data (unwrap! (map-get? members { address: tx-sender }) ERR_NOT_MEMBER))
      (existing-claim (map-get? pool-member-claims { pool-id: pool-id, member: tx-sender }))
      (current-block stacks-block-height)
      (distribution-start (get distribution-start pool-data))
      (vesting-period (get vesting-period pool-data))
      (participation-score (calculate-member-participation-score tx-sender distribution-start))
      (base-share (calculate-member-base-share tx-sender (get total-amount pool-data)))
      (participation-bonus (/ (* base-share (get participation-multiplier pool-data) participation-score) u10000))
      (total-eligible (+ base-share participation-bonus))
      (vested-amount (calculate-vested-amount total-eligible distribution-start vesting-period current-block))
      (already-claimed (match existing-claim claim-data (get claimed-amount claim-data) u0))
      (claimable-amount (- vested-amount already-claimed))
    )
    (begin
      (asserts! (get is-active pool-data) ERR_POOL_INACTIVE)
      (asserts! (get is-active member-data) ERR_NOT_MEMBER)
      (asserts! (>= current-block distribution-start) ERR_DISTRIBUTION_LOCKED)
      (asserts! (> claimable-amount u0) ERR_INSUFFICIENT_BALANCE)
      
      (map-set pool-member-claims
        { pool-id: pool-id, member: tx-sender }
        {
          claimed-amount: vested-amount,
          last-claim-block: current-block,
          participation-score: participation-score,
          eligible-amount: total-eligible
        }
      )
      
      (ok claimable-amount)
    )
  )
)

(define-public (deactivate-profit-pool (pool-id uint))
  (let
    (
      (pool-data (unwrap! (map-get? profit-pools { pool-id: pool-id }) ERR_POOL_NOT_FOUND))
    )
    (begin
      (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
      (asserts! (get is-active pool-data) ERR_POOL_INACTIVE)
      
      (map-set profit-pools
        { pool-id: pool-id }
        (merge pool-data { is-active: false })
      )
      
      (ok true)
    )
  )
)

(define-public (deposit-to-lending-pool (amount uint))
  (let
    (
      (member-data (unwrap! (map-get? members { address: tx-sender }) ERR_NOT_MEMBER))
      (current-balance (map-get? member-lending-balances { member: tx-sender }))
    )
    (begin
      (asserts! (get is-active member-data) ERR_NOT_MEMBER)
      (asserts! (> amount u0) ERR_INVALID_AMOUNT)
      
      (match current-balance
        existing-balance
        (map-set member-lending-balances
          { member: tx-sender }
          (merge existing-balance { 
            available-balance: (+ (get available-balance existing-balance) amount)
          })
        )
        (map-set member-lending-balances
          { member: tx-sender }
          {
            available-balance: amount,
            locked-in-loans: u0,
            total-lent: u0,
            interest-earned: u0
          }
        )
      )
      
      (var-set total-lending-pool (+ (var-get total-lending-pool) amount))
      
      (ok amount)
    )
  )
)

(define-public (withdraw-from-lending-pool (amount uint))
  (let
    (
      (member-data (unwrap! (map-get? members { address: tx-sender }) ERR_NOT_MEMBER))
      (balance-data (unwrap! (map-get? member-lending-balances { member: tx-sender }) ERR_INSUFFICIENT_BALANCE))
      (available-balance (get available-balance balance-data))
    )
    (begin
      (asserts! (get is-active member-data) ERR_NOT_MEMBER)
      (asserts! (> amount u0) ERR_INVALID_AMOUNT)
      (asserts! (>= available-balance amount) ERR_INSUFFICIENT_BALANCE)
      
      (map-set member-lending-balances
        { member: tx-sender }
        (merge balance-data { 
          available-balance: (- available-balance amount)
        })
      )
      
      (var-set total-lending-pool (- (var-get total-lending-pool) amount))
      
      (ok amount)
    )
  )
)

(define-public (create-loan-request (amount uint) (interest-rate uint) (collateral-shares uint) (duration-blocks uint) (purpose (string-ascii 200)))
  (let
    (
      (loan-id (var-get next-loan-id))
      (member-data (unwrap! (map-get? members { address: tx-sender }) ERR_NOT_MEMBER))
      (member-shares (get shares member-data))
      (max-loan-amount (/ (* collateral-shares u8000) u10000))
    )
    (begin
      (asserts! (get is-active member-data) ERR_NOT_MEMBER)
      (asserts! (> amount u0) ERR_INVALID_AMOUNT)
      (asserts! (>= member-shares collateral-shares) ERR_INSUFFICIENT_COLLATERAL)
      (asserts! (<= amount max-loan-amount) ERR_INSUFFICIENT_COLLATERAL)
      (asserts! (<= interest-rate u2000) ERR_INVALID_AMOUNT)
      (asserts! (> duration-blocks u0) ERR_INVALID_PERIOD)
      (asserts! (<= duration-blocks u52560) ERR_INVALID_PERIOD)
      
      (map-set loan-requests
        { loan-id: loan-id }
        {
          borrower: tx-sender,
          amount-requested: amount,
          interest-rate: interest-rate,
          collateral-shares: collateral-shares,
          duration-blocks: duration-blocks,
          purpose: purpose,
          created-at: stacks-block-height,
          expires-at: (+ stacks-block-height u1440),
          status: "PENDING",
          lender: none,
          amount-funded: u0,
          repayment-due: u0,
          total-repayment: u0
        }
      )
      
      (var-set next-loan-id (+ loan-id u1))
      
      (ok loan-id)
    )
  )
)

(define-public (fund-loan (loan-id uint))
  (let
    (
      (loan-data (unwrap! (map-get? loan-requests { loan-id: loan-id }) ERR_LOAN_NOT_FOUND))
      (lender-data (unwrap! (map-get? members { address: tx-sender }) ERR_NOT_MEMBER))
      (lender-balance (unwrap! (map-get? member-lending-balances { member: tx-sender }) ERR_INSUFFICIENT_LENDING_BALANCE))
      (amount-requested (get amount-requested loan-data))
      (available-balance (get available-balance lender-balance))
      (interest-rate (get interest-rate loan-data))
      (duration-blocks (get duration-blocks loan-data))
      (total-repayment (+ amount-requested (/ (* amount-requested interest-rate) u10000)))
      (current-block stacks-block-height)
    )
    (begin
      (asserts! (get is-active lender-data) ERR_NOT_MEMBER)
      (asserts! (is-eq (get status loan-data) "PENDING") ERR_ALREADY_FUNDED)
      (asserts! (< current-block (get expires-at loan-data)) ERR_LOAN_EXPIRED)
      (asserts! (>= available-balance amount-requested) ERR_INSUFFICIENT_LENDING_BALANCE)
      (asserts! (not (is-eq tx-sender (get borrower loan-data))) ERR_NOT_LENDER)
      
      (map-set loan-requests
        { loan-id: loan-id }
        (merge loan-data {
          status: "ACTIVE",
          lender: (some tx-sender),
          amount-funded: amount-requested,
          repayment-due: (+ current-block duration-blocks),
          total-repayment: total-repayment
        })
      )
      
      (map-set member-lending-balances
        { member: tx-sender }
        (merge lender-balance {
          available-balance: (- available-balance amount-requested),
          locked-in-loans: (+ (get locked-in-loans lender-balance) amount-requested),
          total-lent: (+ (get total-lent lender-balance) amount-requested)
        })
      )
      
      (ok true)
    )
  )
)

(define-public (repay-loan (loan-id uint) (amount uint))
  (let
    (
      (loan-data (unwrap! (map-get? loan-requests { loan-id: loan-id }) ERR_LOAN_NOT_FOUND))
      (borrower-data (unwrap! (map-get? members { address: tx-sender }) ERR_NOT_MEMBER))
      (lender (unwrap! (get lender loan-data) ERR_NOT_LENDER))
      (lender-balance (unwrap! (map-get? member-lending-balances { member: lender }) ERR_NOT_LENDER))
      (amount-funded (get amount-funded loan-data))
      (total-repayment (get total-repayment loan-data))
      (remaining-debt (- total-repayment amount-funded))
      (interest-portion (if (> remaining-debt u0) (if (<= amount remaining-debt) amount remaining-debt) u0))
      (principal-portion (- amount interest-portion))
      (new-amount-funded (- amount-funded principal-portion))
      (current-block stacks-block-height)
    )
    (begin
      (asserts! (is-eq tx-sender (get borrower loan-data)) ERR_NOT_BORROWER)
      (asserts! (is-eq (get status loan-data) "ACTIVE") ERR_LOAN_NOT_FOUND)
      (asserts! (> amount u0) ERR_INVALID_AMOUNT)
      (asserts! (<= amount remaining-debt) ERR_INVALID_AMOUNT)
      
      (map-set member-lending-balances
        { member: lender }
        (merge lender-balance {
          available-balance: (+ (get available-balance lender-balance) amount),
          locked-in-loans: (- (get locked-in-loans lender-balance) principal-portion),
          interest-earned: (+ (get interest-earned lender-balance) interest-portion)
        })
      )
      
      (if (is-eq new-amount-funded u0)
        (map-set loan-requests
          { loan-id: loan-id }
          (merge loan-data {
            status: "REPAID",
            amount-funded: new-amount-funded
          })
        )
        (map-set loan-requests
          { loan-id: loan-id }
          (merge loan-data {
            amount-funded: new-amount-funded
          })
        )
      )
      
      (ok {
        principal-paid: principal-portion,
        interest-paid: interest-portion,
        remaining-balance: new-amount-funded
      })
    )
  )
)

(define-public (liquidate-defaulted-loan (loan-id uint))
  (let
    (
      (loan-data (unwrap! (map-get? loan-requests { loan-id: loan-id }) ERR_LOAN_NOT_FOUND))
      (borrower (get borrower loan-data))
      (lender (unwrap! (get lender loan-data) ERR_NOT_LENDER))
      (borrower-data (unwrap! (map-get? members { address: borrower }) ERR_NOT_MEMBER))
      (lender-balance (unwrap! (map-get? member-lending-balances { member: lender }) ERR_NOT_LENDER))
      (collateral-shares (get collateral-shares loan-data))
      (amount-funded (get amount-funded loan-data))
      (current-block stacks-block-height)
      (repayment-due (get repayment-due loan-data))
    )
    (begin
      (asserts! (is-eq (get status loan-data) "ACTIVE") ERR_LOAN_NOT_FOUND)
      (asserts! (> current-block repayment-due) ERR_LOAN_ACTIVE)
      (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
      
      (map-set members
        { address: borrower }
        (merge borrower-data {
          shares: (- (get shares borrower-data) collateral-shares)
        })
      )
      
      (map-set member-lending-balances
        { member: lender }
        (merge lender-balance {
          locked-in-loans: (- (get locked-in-loans lender-balance) amount-funded)
        })
      )
      
      (map-set loan-requests
        { loan-id: loan-id }
        (merge loan-data {
          status: "DEFAULTED"
        })
      )
      
      (var-set total-shares (- (var-get total-shares) collateral-shares))
      
      (ok collateral-shares)
    )
  )
)

(define-public (cancel-loan-request (loan-id uint))
  (let
    (
      (loan-data (unwrap! (map-get? loan-requests { loan-id: loan-id }) ERR_LOAN_NOT_FOUND))
    )
    (begin
      (asserts! (is-eq tx-sender (get borrower loan-data)) ERR_NOT_BORROWER)
      (asserts! (is-eq (get status loan-data) "PENDING") ERR_LOAN_ACTIVE)
      
      (map-set loan-requests
        { loan-id: loan-id }
        (merge loan-data {
          status: "CANCELLED"
        })
      )
      
      (ok true)
    )
  )
)

(define-private (update-member-participation (member principal))
  (let
    (
      (current-block stacks-block-height)
      (period-start (/ current-block u1000))
      (participation-key { member: member, period-start: (* period-start u1000) })
      (existing-participation (map-get? member-participation participation-key))
    )
    (match existing-participation
      current-data
      (map-set member-participation
        participation-key
        (merge current-data { 
          blocks-active: (+ (get blocks-active current-data) u1),
          transactions-count: (+ (get transactions-count current-data) u1)
        })
      )
      (map-set member-participation
        participation-key
        {
          blocks-active: u1,
          transactions-count: u1,
          proposals-created: u0,
          votes-cast: u0
        }
      )
    )
  )
)

(define-private (calculate-member-participation-score (member principal) (period-start uint))
  (let
    (
      (participation-period (/ period-start u1000))
      (participation-key { member: member, period-start: (* participation-period u1000) })
      (participation-data (map-get? member-participation participation-key))
    )
    (match participation-data
      data
      (let
        (
          (blocks-score (* (get blocks-active data) u25))
          (transactions-score (* (get transactions-count data) u50))
          (proposals-score (* (get proposals-created data) u100))
          (votes-score (* (get votes-cast data) u75))
          (total-score (+ blocks-score (+ transactions-score (+ proposals-score votes-score))))
        )
        (if (> total-score u1000) u1000 total-score)
      )
      u0
    )
  )
)

(define-private (calculate-member-base-share (member principal) (total-pool-amount uint))
  (let
    (
      (member-data (map-get? members { address: member }))
      (total-supply (var-get total-shares))
    )
    (match member-data
      member-info
      (if (> total-supply u0)
        (/ (* total-pool-amount (get shares member-info)) total-supply)
        u0
      )
      u0
    )
  )
)

(define-private (calculate-vested-amount (total-eligible uint) (start-block uint) (vesting-period uint) (current-block uint))
  (let
    (
      (blocks-elapsed (- current-block start-block))
      (vesting-ratio (if (>= blocks-elapsed vesting-period) u100 (/ (* blocks-elapsed u100) vesting-period)))
    )
    (/ (* total-eligible vesting-ratio) u100)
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

(define-read-only (get-profit-pool (pool-id uint))
  (map-get? profit-pools { pool-id: pool-id })
)

(define-read-only (get-member-pool-claim (pool-id uint) (member principal))
  (map-get? pool-member-claims { pool-id: pool-id, member: member })
)

(define-read-only (get-member-participation-info (member principal) (period-start uint))
  (map-get? member-participation { member: member, period-start: period-start })
)

(define-read-only (calculate-member-profit-share (pool-id uint) (member principal))
  (match (map-get? profit-pools { pool-id: pool-id })
    pool-data
    (let
      (
        (distribution-start (get distribution-start pool-data))
        (participation-score (calculate-member-participation-score member distribution-start))
        (base-share (calculate-member-base-share member (get total-amount pool-data)))
        (participation-bonus (/ (* base-share (get participation-multiplier pool-data) participation-score) u10000))
        (total-eligible (+ base-share participation-bonus))
        (current-block stacks-block-height)
        (vested-amount (calculate-vested-amount total-eligible distribution-start (get vesting-period pool-data) current-block))
        (existing-claim (map-get? pool-member-claims { pool-id: pool-id, member: member }))
        (already-claimed (match existing-claim claim-data (get claimed-amount claim-data) u0))
        (claimable-amount (- vested-amount already-claimed))
      )
      (some {
        total-eligible: total-eligible,
        vested-amount: vested-amount,
        already-claimed: already-claimed,
        claimable-amount: claimable-amount,
        participation-score: participation-score,
        base-share: base-share,
        participation-bonus: participation-bonus
      })
    )
    none
  )
)

(define-read-only (get-pool-summary (pool-id uint))
  (match (map-get? profit-pools { pool-id: pool-id })
    pool-data
    (let
      (
        (current-block stacks-block-height)
        (distribution-start (get distribution-start pool-data))
        (vesting-period (get vesting-period pool-data))
        (vesting-end (+ distribution-start vesting-period))
        (progress-percentage (if (>= current-block vesting-end) 
          u100 
          (/ (* (- current-block distribution-start) u100) vesting-period)
        ))
      )
      (some {
        pool-id: pool-id,
        name: (get name pool-data),
        total-amount: (get total-amount pool-data),
        is-active: (get is-active pool-data),
        vesting-progress: progress-percentage,
        blocks-remaining: (if (> vesting-end current-block) (- vesting-end current-block) u0),
        distribution-start: distribution-start,
        vesting-end: vesting-end
      })
    )
    none
  )
)

(define-read-only (get-loan-request (loan-id uint))
  (map-get? loan-requests { loan-id: loan-id })
)

(define-read-only (get-member-lending-balance (member principal))
  (map-get? member-lending-balances { member: member })
)

(define-read-only (get-total-lending-pool)
  (var-get total-lending-pool)
)

(define-read-only (calculate-loan-health (loan-id uint))
  (match (map-get? loan-requests { loan-id: loan-id })
    loan-data
    (let
      (
        (current-block stacks-block-height)
        (repayment-due (get repayment-due loan-data))
        (amount-funded (get amount-funded loan-data))
        (total-repayment (get total-repayment loan-data))
        (collateral-shares (get collateral-shares loan-data))
        (borrower (get borrower loan-data))
        (borrower-data (map-get? members { address: borrower }))
      )
      (match borrower-data
        member-info
        (let
          (
            (current-shares (get shares member-info))
            (collateral-ratio (if (> amount-funded u0) (/ (* collateral-shares u10000) amount-funded) u0))
            (blocks-overdue (if (> current-block repayment-due) (- current-block repayment-due) u0))
            (health-score (if (is-eq (get status loan-data) "ACTIVE")
              (if (> current-block repayment-due) u0 
                (if (>= collateral-ratio u8000) u100 
                  (/ (* collateral-ratio u100) u8000)))
              u0))
          )
          (some {
            loan-id: loan-id,
            health-score: health-score,
            collateral-ratio: collateral-ratio,
            blocks-overdue: blocks-overdue,
            is-healthy: (>= health-score u50),
            remaining-balance: amount-funded,
            collateral-value: collateral-shares
          })
        )
        none
      )
    )
    none
  )
)

(define-read-only (get-available-loans)
  (let
    (
      (current-block stacks-block-height)
    )
    (ok "Available loans can be queried by checking loan-requests map with PENDING status")
  )
)

(define-read-only (calculate-max-borrowable (member principal))
  (match (map-get? members { address: member })
    member-data
    (let
      (
        (member-shares (get shares member-data))
        (max-collateral-value (/ (* member-shares u8000) u10000))
      )
      (some {
        member: member,
        total-shares: member-shares,
        max-borrowable-amount: max-collateral-value,
        collateral-ratio: u8000
      })
    )
    none
  )
)

(define-read-only (get-lending-pool-stats)
  (ok {
    total-pool-size: (var-get total-lending-pool),
    next-loan-id: (var-get next-loan-id)
  })
)



