(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_LOAN_NOT_FOUND (err u102))
(define-constant ERR_INVALID_AMOUNT (err u105))
(define-constant ERR_INSUFFICIENT_HEALTH (err u400))
(define-constant ERR_EXCESSIVE_WITHDRAWAL (err u401))

(define-constant SAFE_WITHDRAWAL_RATIO u160)
(define-constant MIN_REBALANCE_AMOUNT u100000)

(define-data-var total-rebalancing-volume uint u0)

(define-map rebalancing-history
  { loan-id: uint, action-id: uint }
  {
    action-type: (string-ascii 10),
    amount: uint,
    timestamp: uint,
    health-before: uint,
    health-after: uint
  }
)

(define-map loan-rebalancing-stats
  { loan-id: uint }
  {
    total-actions: uint,
    total-added: uint,
    total-withdrawn: uint,
    last-action: uint
  }
)

(define-public (add-collateral (loan-id uint) (amount uint))
  (let (
    (loan (unwrap! (contract-call? .Bitcoin-Pegged-Lending-Pool get-loan loan-id) ERR_LOAN_NOT_FOUND))
    (health-before (unwrap! (contract-call? .Bitcoin-Pegged-Lending-Pool get-loan-health loan-id) ERR_LOAN_NOT_FOUND))
  )
    (asserts! (is-eq (get borrower loan) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (get is-active loan) ERR_LOAN_NOT_FOUND)
    (asserts! (>= amount MIN_REBALANCE_AMOUNT) ERR_INVALID_AMOUNT)
    
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    (let (
      (stats (get-rebalancing-stats loan-id))
      (action-id (get total-actions stats))
      (btc-price (contract-call? .Bitcoin-Pegged-Lending-Pool get-btc-price))
      (new-collateral (+ (get collateral-amount loan) amount))
      (total-debt (+ (get borrowed-amount loan) (get interest-accrued loan)))
      (health-after (/ (* (* new-collateral btc-price) u100) total-debt))
    )
      (map-set rebalancing-history
        { loan-id: loan-id, action-id: action-id }
        {
          action-type: "add",
          amount: amount,
          timestamp: stacks-block-height,
          health-before: health-before,
          health-after: health-after
        }
      )
      
      (map-set loan-rebalancing-stats
        { loan-id: loan-id }
        {
          total-actions: (+ action-id u1),
          total-added: (+ (get total-added stats) amount),
          total-withdrawn: (get total-withdrawn stats),
          last-action: stacks-block-height
        }
      )
      
      (var-set total-rebalancing-volume (+ (var-get total-rebalancing-volume) amount))
      (ok health-after)
    )
  )
)

(define-public (withdraw-collateral (loan-id uint) (amount uint))
  (let (
    (loan (unwrap! (contract-call? .Bitcoin-Pegged-Lending-Pool get-loan loan-id) ERR_LOAN_NOT_FOUND))
    (health-before (unwrap! (contract-call? .Bitcoin-Pegged-Lending-Pool get-loan-health loan-id) ERR_LOAN_NOT_FOUND))
    (max-withdrawal (calculate-max-withdrawal loan-id))
  )
    (asserts! (is-eq (get borrower loan) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (get is-active loan) ERR_LOAN_NOT_FOUND)
    (asserts! (>= amount MIN_REBALANCE_AMOUNT) ERR_INVALID_AMOUNT)
    (asserts! (<= amount max-withdrawal) ERR_EXCESSIVE_WITHDRAWAL)
    
    (try! (as-contract (stx-transfer? amount tx-sender tx-sender)))
    
    (let (
      (stats (get-rebalancing-stats loan-id))
      (action-id (get total-actions stats))
      (btc-price (contract-call? .Bitcoin-Pegged-Lending-Pool get-btc-price))
      (new-collateral (- (get collateral-amount loan) amount))
      (total-debt (+ (get borrowed-amount loan) (get interest-accrued loan)))
      (health-after (/ (* (* new-collateral btc-price) u100) total-debt))
    )
      (asserts! (>= health-after SAFE_WITHDRAWAL_RATIO) ERR_INSUFFICIENT_HEALTH)
      
      (map-set rebalancing-history
        { loan-id: loan-id, action-id: action-id }
        {
          action-type: "withdraw",
          amount: amount,
          timestamp: stacks-block-height,
          health-before: health-before,
          health-after: health-after
        }
      )
      
      (map-set loan-rebalancing-stats
        { loan-id: loan-id }
        {
          total-actions: (+ action-id u1),
          total-added: (get total-added stats),
          total-withdrawn: (+ (get total-withdrawn stats) amount),
          last-action: stacks-block-height
        }
      )
      
      (var-set total-rebalancing-volume (+ (var-get total-rebalancing-volume) amount))
      (ok health-after)
    )
  )
)

(define-read-only (calculate-max-withdrawal (loan-id uint))
  (match (contract-call? .Bitcoin-Pegged-Lending-Pool get-loan loan-id)
    loan (let (
      (btc-price (contract-call? .Bitcoin-Pegged-Lending-Pool get-btc-price))
      (total-debt (+ (get borrowed-amount loan) (get interest-accrued loan)))
      (required-collateral (/ (* total-debt SAFE_WITHDRAWAL_RATIO) (* btc-price u100)))
      (current-collateral (get collateral-amount loan))
    )
      (if (> current-collateral required-collateral)
        (- current-collateral required-collateral)
        u0
      )
    )
    u0
  )
)

(define-private (get-rebalancing-stats (loan-id uint))
  (default-to
    { total-actions: u0, total-added: u0, total-withdrawn: u0, last-action: u0 }
    (map-get? loan-rebalancing-stats { loan-id: loan-id })
  )
)

(define-read-only (get-rebalancing-info (loan-id uint))
  (map-get? loan-rebalancing-stats { loan-id: loan-id })
)

(define-read-only (get-rebalancing-action (loan-id uint) (action-id uint))
  (map-get? rebalancing-history { loan-id: loan-id, action-id: action-id })
)

(define-read-only (get-total-volume)
  (var-get total-rebalancing-volume)
)

(define-read-only (can-withdraw (loan-id uint) (amount uint))
  (<= amount (calculate-max-withdrawal loan-id))
)
