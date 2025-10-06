(define-constant ERR_INSURANCE_NOT_FOUND (err u200))
(define-constant ERR_INSURANCE_EXPIRED (err u201))
(define-constant ERR_ALREADY_INSURED (err u202))
(define-constant ERR_INSUFFICIENT_PREMIUM (err u203))
(define-constant ERR_CLAIM_NOT_ELIGIBLE (err u204))
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_INVALID_AMOUNT (err u105))

(define-constant INSURANCE_DURATION_BLOCKS u4320)
(define-constant BASE_PREMIUM_RATE u2)
(define-constant PROTECTION_BUFFER_PERCENT u15)
(define-constant MAX_COVERAGE_PERCENT u80)

(define-data-var insurance-pool-balance uint u0)
(define-data-var next-insurance-id uint u1)

(define-map loan-insurance
  { loan-id: uint }
  {
    insurance-id: uint,
    coverage-amount: uint,
    premium-paid: uint,
    purchase-block: uint,
    expiry-block: uint,
    is-active: bool
  }
)

(define-map insurance-claims
  { insurance-id: uint }
  {
    claim-amount: uint,
    claim-block: uint,
    processed: bool
  }
)

(define-public (purchase-insurance (loan-id uint) (coverage-percent uint))
  (let (
    (loan (unwrap! (contract-call? .Bitcoin-Pegged-Lending-Pool get-loan loan-id) ERR_INSURANCE_NOT_FOUND))
    (premium (calculate-premium loan-id coverage-percent))
    (coverage-amount (/ (* (get borrowed-amount loan) coverage-percent) u100))
    (insurance-id (var-get next-insurance-id))
  )
    (asserts! (is-eq (get borrower loan) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (get is-active loan) ERR_INSURANCE_NOT_FOUND)
    (asserts! (<= coverage-percent MAX_COVERAGE_PERCENT) ERR_INVALID_AMOUNT)
    (asserts! (is-none (map-get? loan-insurance { loan-id: loan-id })) ERR_ALREADY_INSURED)
    (asserts! (> premium u0) ERR_INSUFFICIENT_PREMIUM)
    
    (try! (stx-transfer? premium tx-sender (as-contract tx-sender)))
    
    (map-set loan-insurance
      { loan-id: loan-id }
      {
        insurance-id: insurance-id,
        coverage-amount: coverage-amount,
        premium-paid: premium,
        purchase-block: stacks-block-height,
        expiry-block: (+ stacks-block-height INSURANCE_DURATION_BLOCKS),
        is-active: true
      }
    )
    
    (var-set insurance-pool-balance (+ (var-get insurance-pool-balance) premium))
    (var-set next-insurance-id (+ insurance-id u1))
    (ok insurance-id)
  )
)

(define-public (claim-insurance (loan-id uint))
  (let (
    (insurance (unwrap! (map-get? loan-insurance { loan-id: loan-id }) ERR_INSURANCE_NOT_FOUND))
    (loan (unwrap! (contract-call? .Bitcoin-Pegged-Lending-Pool get-loan loan-id) ERR_INSURANCE_NOT_FOUND))
    (health-ratio (unwrap! (contract-call? .Bitcoin-Pegged-Lending-Pool get-loan-health loan-id) ERR_INSURANCE_NOT_FOUND))
  )
    (asserts! (is-eq (get borrower loan) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (get is-active insurance) ERR_INSURANCE_EXPIRED)
    (asserts! (< stacks-block-height (get expiry-block insurance)) ERR_INSURANCE_EXPIRED)
    (asserts! (< health-ratio u125) ERR_CLAIM_NOT_ELIGIBLE)
    
    (let (
      (claim-amount (get coverage-amount insurance))
      (available-balance (var-get insurance-pool-balance))
      (payout-amount (if (>= available-balance claim-amount) claim-amount available-balance))
    )
      (if (> payout-amount u0)
        (begin
          (try! (as-contract (stx-transfer? payout-amount tx-sender tx-sender)))
          (map-set insurance-claims
            { insurance-id: (get insurance-id insurance) }
            {
              claim-amount: payout-amount,
              claim-block: stacks-block-height,
              processed: true
            }
          )
          (map-set loan-insurance
            { loan-id: loan-id }
            (merge insurance { is-active: false })
          )
          (var-set insurance-pool-balance (- available-balance payout-amount))
          (ok payout-amount)
        )
        (ok u0)
      )
    )
  )
)

(define-private (calculate-premium (loan-id uint) (coverage-percent uint))
  (match (contract-call? .Bitcoin-Pegged-Lending-Pool get-loan loan-id)
    loan (let (
      (base-premium (/ (* (get borrowed-amount loan) BASE_PREMIUM_RATE) u100))
      (coverage-multiplier (/ coverage-percent u20))
    )
      (* base-premium coverage-multiplier)
    )
    u0
  )
)

(define-read-only (get-insurance-info (loan-id uint))
  (map-get? loan-insurance { loan-id: loan-id })
)

(define-read-only (is-loan-protected (loan-id uint))
  (match (map-get? loan-insurance { loan-id: loan-id })
    insurance (and 
      (get is-active insurance) 
      (< stacks-block-height (get expiry-block insurance))
    )
    false
  )
)

(define-read-only (get-premium-quote (loan-id uint) (coverage-percent uint))
  (calculate-premium loan-id coverage-percent)
)

(define-read-only (get-insurance-pool-balance)
  (var-get insurance-pool-balance)
)
