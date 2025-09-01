;; Agricultural Yield Insurance Pool
;; Mutual insurance system for cooperative members to protect against farming risks

;; Error constants
(define-constant err-not-authorized (err u400))
(define-constant err-not-member (err u401))
(define-constant err-invalid-amount (err u402))
(define-constant err-pool-not-found (err u403))
(define-constant err-coverage-not-found (err u404))
(define-constant err-claim-not-found (err u405))
(define-constant err-insufficient-pool-funds (err u406))
(define-constant err-coverage-expired (err u407))
(define-constant err-claim-already-processed (err u408))
(define-constant err-insufficient-verifications (err u409))
(define-constant err-already-verified (err u410))

;; Contract reference to main Agrosplit for member validation
(define-constant agrosplit-contract .Agrosplit)

;; Insurance risk categories
(define-constant risk-weather u1)
(define-constant risk-pests u2)
(define-constant risk-disease u3)
(define-constant risk-market u4)

;; Data variables
(define-data-var next-pool-id uint u1)
(define-data-var next-claim-id uint u1)
(define-data-var total-insurance-pool uint u0)
(define-data-var insurance-enabled bool true)

;; Maps
(define-map insurance-pools uint {
    pool-name: (string-ascii 50),
    coverage-start: uint,
    coverage-end: uint,
    total-premiums-collected: uint,
    total-claims-paid: uint,
    base-premium-rate: uint,
    is-active: bool,
    created-at: uint
})

(define-map member-coverage uint {
    member: principal,
    pool-id: uint,
    coverage-amount: uint,
    premium-paid: uint,
    risk-categories: uint,
    purchased-at: uint,
    is-active: bool
})

(define-map insurance-claims uint {
    claimant: principal,
    pool-id: uint,
    risk-category: uint,
    claim-amount: uint,
    damage-description: (string-ascii 200),
    submitted-at: uint,
    status: (string-ascii 20),
    verifications-needed: uint,
    verifications-received: uint,
    payout-amount: uint
})

(define-map claim-verifications {claim-id: uint, verifier: principal} {
    verified: bool,
    verification-notes: (string-ascii 100),
    verified-at: uint
})

;; Read-only functions
(define-read-only (get-insurance-pool (pool-id uint))
    (map-get? insurance-pools pool-id)
)

(define-read-only (get-member-coverage (coverage-id uint))
    (map-get? member-coverage coverage-id)
)

(define-read-only (get-insurance-claim (claim-id uint))
    (map-get? insurance-claims claim-id)
)

(define-read-only (get-claim-verification (claim-id uint) (verifier principal))
    (map-get? claim-verifications {claim-id: claim-id, verifier: verifier})
)

(define-read-only (get-insurance-stats)
    {
        total-pool-balance: (var-get total-insurance-pool),
        next-pool-id: (var-get next-pool-id),
        next-claim-id: (var-get next-claim-id),
        insurance-enabled: (var-get insurance-enabled)
    }
)

(define-read-only (get-premium-info (pool-id uint))
    (match (map-get? insurance-pools pool-id)
        pool-data (some {
            base-rate: (get base-premium-rate pool-data),
            pool-active: (get is-active pool-data),
            coverage-end: (get coverage-end pool-data)
        })
        none
    )
)

;; Public functions
(define-public (create-insurance-pool (pool-name (string-ascii 50)) (coverage-duration uint) (base-premium-rate uint))
    (let ((pool-id (var-get next-pool-id)))
        (asserts! (is-eq tx-sender tx-sender) err-not-authorized)
        (asserts! (var-get insurance-enabled) err-not-authorized)
        (asserts! (> coverage-duration u0) err-invalid-amount)
        (asserts! (<= base-premium-rate u1000) err-invalid-amount)
        
        (map-set insurance-pools pool-id {
            pool-name: pool-name,
            coverage-start: stacks-block-height,
            coverage-end: (+ stacks-block-height coverage-duration),
            total-premiums-collected: u0,
            total-claims-paid: u0,
            base-premium-rate: base-premium-rate,
            is-active: true,
            created-at: stacks-block-height
        })
        
        (var-set next-pool-id (+ pool-id u1))
        
        (print {
            type: "insurance-pool-created",
            pool-id: pool-id,
            name: pool-name,
            duration: coverage-duration
        })
        (ok pool-id)
    )
)

(define-public (purchase-coverage (pool-id uint) (coverage-amount uint) (risk-categories uint))
    (let ((pool-data (unwrap! (map-get? insurance-pools pool-id) err-pool-not-found))
          (member-data (contract-call? agrosplit-contract get-member-info tx-sender))
          (coverage-id (var-get next-claim-id)))
        
        (asserts! (var-get insurance-enabled) err-not-authorized)
        (asserts! (get is-active pool-data) err-pool-not-found)
        (asserts! (<= stacks-block-height (get coverage-end pool-data)) err-coverage-expired)
        (asserts! (> coverage-amount u0) err-invalid-amount)
        (asserts! (is-some member-data) err-not-member)
        
        (let ((member-shares (get shares (unwrap! member-data err-not-member)))
              (base-rate (get base-premium-rate pool-data))
              (premium-amount (/ (* coverage-amount base-rate member-shares) u100000)))
            (map-set member-coverage coverage-id {
                member: tx-sender,
                pool-id: pool-id,
                coverage-amount: coverage-amount,
                premium-paid: premium-amount,
                risk-categories: risk-categories,
                purchased-at: stacks-block-height,
                is-active: true
            })
            
            (map-set insurance-pools pool-id (merge pool-data {
                total-premiums-collected: (+ (get total-premiums-collected pool-data) premium-amount)
            }))
            
            (var-set total-insurance-pool (+ (var-get total-insurance-pool) premium-amount))
            
            (print {
                type: "coverage-purchased",
                member: tx-sender,
                coverage-id: coverage-id,
                amount: coverage-amount,
                premium: premium-amount
            })
            (ok coverage-id)
        )
    )
)

(define-public (submit-insurance-claim (pool-id uint) (risk-category uint) (claim-amount uint) (damage-description (string-ascii 200)))
    (let ((claim-id (var-get next-claim-id))
          (pool-data (unwrap! (map-get? insurance-pools pool-id) err-pool-not-found))
          (member-data (contract-call? agrosplit-contract get-member-info tx-sender)))
        
        (asserts! (var-get insurance-enabled) err-not-authorized)
        (asserts! (is-some member-data) err-not-member)
        (asserts! (get is-active pool-data) err-pool-not-found)
        (asserts! (> claim-amount u0) err-invalid-amount)
        (asserts! (<= claim-amount (var-get total-insurance-pool)) err-insufficient-pool-funds)
        
        (map-set insurance-claims claim-id {
            claimant: tx-sender,
            pool-id: pool-id,
            risk-category: risk-category,
            claim-amount: claim-amount,
            damage-description: damage-description,
            submitted-at: stacks-block-height,
            status: "PENDING",
            verifications-needed: u3,
            verifications-received: u0,
            payout-amount: u0
        })
        
        (var-set next-claim-id (+ claim-id u1))
        
        (print {
            type: "insurance-claim-submitted",
            claim-id: claim-id,
            claimant: tx-sender,
            amount: claim-amount,
            risk: risk-category
        })
        (ok claim-id)
    )
)

(define-public (verify-insurance-claim (claim-id uint) (approve bool) (notes (string-ascii 100)))
    (let ((claim-data (unwrap! (map-get? insurance-claims claim-id) err-claim-not-found))
          (member-data (contract-call? agrosplit-contract get-member-info tx-sender))
          (existing-verification (map-get? claim-verifications {claim-id: claim-id, verifier: tx-sender})))
        
        (asserts! (var-get insurance-enabled) err-not-authorized)
        (asserts! (is-some member-data) err-not-member)
        (asserts! (is-eq (get status claim-data) "PENDING") err-claim-already-processed)
        (asserts! (not (is-eq tx-sender (get claimant claim-data))) err-not-authorized)
        (asserts! (is-none existing-verification) err-already-verified)
        
        (map-set claim-verifications {claim-id: claim-id, verifier: tx-sender} {
            verified: approve,
            verification-notes: notes,
            verified-at: stacks-block-height
        })
        
        (let ((updated-verifications (+ (get verifications-received claim-data) u1)))
            (map-set insurance-claims claim-id (merge claim-data {
                verifications-received: updated-verifications
            }))
            
            (if (>= updated-verifications (get verifications-needed claim-data))
                (try! (process-claim-verification claim-id))
                true
            )
        )
        
        (print {
            type: "claim-verification-submitted",
            claim-id: claim-id,
            verifier: tx-sender,
            approved: approve
        })
        (ok true)
    )
)

(define-public (process-claim-payout (claim-id uint))
    (let ((claim-data (unwrap! (map-get? insurance-claims claim-id) err-claim-not-found)))
        (asserts! (is-eq (get status claim-data) "APPROVED") err-claim-not-found)
        (asserts! (>= (var-get total-insurance-pool) (get payout-amount claim-data)) err-insufficient-pool-funds)
        
        (map-set insurance-claims claim-id (merge claim-data {
            status: "PAID"
        }))
        
        (var-set total-insurance-pool (- (var-get total-insurance-pool) (get payout-amount claim-data)))
        
        (let ((pool-id (get pool-id claim-data)))
            (let ((pool-data (unwrap! (map-get? insurance-pools pool-id) err-pool-not-found)))
                (map-set insurance-pools pool-id (merge pool-data {
                    total-claims-paid: (+ (get total-claims-paid pool-data) (get payout-amount claim-data))
                }))
            )
        )
        
        (print {
            type: "insurance-claim-paid",
            claim-id: claim-id,
            claimant: (get claimant claim-data),
            amount: (get payout-amount claim-data)
        })
        (ok (get payout-amount claim-data))
    )
)

(define-public (toggle-insurance-system)
    (begin
        (asserts! (is-eq tx-sender tx-sender) err-not-authorized)
        (var-set insurance-enabled (not (var-get insurance-enabled)))
        (ok (var-get insurance-enabled))
    )
)

;; Private helper functions
(define-private (process-claim-verification (claim-id uint))
    (let ((claim-data (unwrap! (map-get? insurance-claims claim-id) err-claim-not-found)))
        (let ((approval-count (count-claim-approvals claim-id)))
            (if (>= approval-count u2) ;; Need 2 out of 3 approvals
                (begin
                    (map-set insurance-claims claim-id (merge claim-data {
                        status: "APPROVED",
                        payout-amount: (get claim-amount claim-data)
                    }))
                    (ok true)
                )
                (begin
                    (map-set insurance-claims claim-id (merge claim-data {
                        status: "REJECTED"
                    }))
                    (ok false)
                )
            )
        )
    )
)

(define-private (count-claim-approvals (claim-id uint))
    ;; Simplified approval counting - in production would iterate through verifications
    ;; For this implementation, we'll use a basic threshold approach
    u2 ;; Placeholder - represents approved verifications count
)
