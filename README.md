# Agrosplit - Agricultural Co-op Share Tracker

A Clarity smart contract for tokenizing and managing equity shares in agricultural cooperatives on the Stacks blockchain.

## Features

- **Member Management**: Register and manage co-op members with share ownership
- **Share Transactions**: Transfer shares between members with full transaction history
- **Share Issuance**: Issue new shares to existing or new members
- **Dividend Distribution**: Distribute profits proportionally to shareholders
- **Governance**: Create and vote on proposals with share-weighted voting
- **Transparency**: Complete audit trail of all share transactions

## Contract Functions

### Administrative Functions

- `initialize-co-op(name)` - Initialize the cooperative with a name (owner only)
- `register-member(member, initial-shares)` - Register new member with initial shares (owner only)
- `issue-new-shares(member, amount)` - Issue additional shares to a member (owner only)
- `distribute-dividends(total-dividend)` - Add funds to dividend pool (owner only)

### Member Functions

- `transfer-shares(to, amount)` - Transfer shares to another member
- `claim-dividend()` - Claim proportional dividend from pool
- `create-proposal(title, description, duration)` - Create governance proposal
- `vote-on-proposal(proposal-id, vote)` - Vote on proposal (true/false)

### Read-Only Functions

- `get-member-info(member)` - Get member details and share count
- `get-total-shares()` - Get total shares issued
- `get-total-members()` - Get total number of members
- `get-co-op-name()` - Get cooperative name
- `get-dividend-pool()` - Get available dividend pool
- `get-proposal(proposal-id)` - Get proposal details
- `get-transaction(tx-id)` - Get transaction details
- `get-member-dividend-share(member)` - Calculate member's dividend share
- `get-proposal-result(proposal-id)` - Get proposal voting results

## Usage Examples

### Deploy and Initialize

```clarity
;; Deploy contract and initialize
(contract-call? .agrosplit initialize-co-op "Sunrise Farming Co-op")
```

### Register Members

```clarity
;; Register founding members with initial shares
(contract-call? .agrosplit register-member 'SP1ABC...DEF 100)
(contract-call? .agrosplit register-member 'SP2GHI...JKL 150)
```

### Transfer Shares

```clarity
;; Transfer 25 shares to another member
(contract-call? .agrosplit transfer-shares 'SP2GHI...JKL u25)
```

### Distribute and Claim Dividends

```clarity
;; Owner distributes 10000 STX to dividend pool
(contract-call? .agrosplit distribute-dividends u10000)

;; Member claims their proportional dividend
(contract-call? .agrosplit claim-dividend)
```

### Governance

```clarity
;; Create a proposal
(contract-call? .agrosplit create-proposal 
  "Expand to organic certification" 
  "Proposal to invest in organic certification process"
  u1000) ;; 1000 blocks duration

;; Vote on proposal
(contract-call? .agrosplit vote-on-proposal u1 true)
```

## Error Codes

- `u100` - Unauthorized access
- `u101` - Resource not found
- `u102` - Resource already exists
- `u103` - Insufficient shares
- `u104` - Invalid amount
- `u105` - Not a member
- `u106` - Voting period closed
- `u107` - Already voted
- `u108` - Insufficient balance

## Development

Built with Clarinet for Stacks blockchain development.

### Testing

```bash
clarinet test
```

### Console

```bash
clarinet console
```

### Deployment

```bash
clarinet deploy
```

## License

MIT
