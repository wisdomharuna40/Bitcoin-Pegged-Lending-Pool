(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_INSUFFICIENT_COLLATERAL (err u101))
(define-constant ERR_LOAN_NOT_FOUND (err u102))
(define-constant ERR_INSUFFICIENT_BALANCE (err u103))
(define-constant ERR_LOAN_HEALTHY (err u104))
(define-constant ERR_INVALID_AMOUNT (err u105))
(define-constant ERR_POOL_INSUFFICIENT (err u106))
(define-constant WARNING_THRESHOLD u130)
(define-constant CRITICAL_THRESHOLD u125)
(define-constant MAX_TRACKED_LOANS u50)

(define-constant EXTENSION_FEE_RATE u3)
(define-constant EXTENSION_DURATION u1440)
(define-constant MAX_EXTENSIONS u3)
(define-constant ERR_EXTENSION_LIMIT (err u107))
(define-constant ERR_EXTENSION_FEE (err u108))

(define-data-var alert-counter uint u0)
(define-data-var liquidation-queue-size uint u0)

(define-constant COLLATERAL_RATIO u150)
(define-constant LIQUIDATION_THRESHOLD u120)
(define-constant INTEREST_RATE u5)
(define-constant LIQUIDATION_PENALTY u10)

(define-data-var total-pool-balance uint u0)
(define-data-var next-loan-id uint u1)
(define-data-var btc-price uint u50000)

(define-map loans
  { loan-id: uint }
  {
    borrower: principal,
    collateral-amount: uint,
    borrowed-amount: uint,
    interest-accrued: uint,
    last-update: uint,
    is-active: bool
  }
)

(define-map user-loans
  { user: principal }
  { loan-ids: (list 10 uint) }
)

(define-map pool-deposits
  { depositor: principal }
  { amount: uint, last-deposit: uint }
)

(define-fungible-token lending-token)

(define-public (deposit-to-pool (amount uint))
  (begin
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (map-set pool-deposits
      { depositor: tx-sender }
      {
        amount: (+ amount (get-user-deposit tx-sender)),
        last-deposit: stacks-block-height
      }
    )
    (var-set total-pool-balance (+ (var-get total-pool-balance) amount))
    (ft-mint? lending-token amount tx-sender)
  )
)

(define-public (withdraw-from-pool (amount uint))
  (let (
    (user-deposit (get-user-deposit tx-sender))
  )
    (asserts! (>= user-deposit amount) ERR_INSUFFICIENT_BALANCE)
    (asserts! (>= (var-get total-pool-balance) amount) ERR_POOL_INSUFFICIENT)
    (try! (ft-burn? lending-token amount tx-sender))
    (try! (as-contract (stx-transfer? amount tx-sender tx-sender)))
    (map-set pool-deposits
      { depositor: tx-sender }
      {
        amount: (- user-deposit amount),
        last-deposit: stacks-block-height
      }
    )
    (var-set total-pool-balance (- (var-get total-pool-balance) amount))
    (ok true)
  )
)

(define-public (create-loan (collateral-amount uint) (borrow-amount uint))
  (let (
    (loan-id (var-get next-loan-id))
    (required-collateral (/ (* borrow-amount COLLATERAL_RATIO) u100))
    (collateral-value (* collateral-amount (var-get btc-price)))
  )
    (asserts! (> collateral-amount u0) ERR_INVALID_AMOUNT)
    (asserts! (> borrow-amount u0) ERR_INVALID_AMOUNT)
    (asserts! (>= collateral-value required-collateral) ERR_INSUFFICIENT_COLLATERAL)
    (asserts! (>= (var-get total-pool-balance) borrow-amount) ERR_POOL_INSUFFICIENT)
    
    (try! (stx-transfer? collateral-amount tx-sender (as-contract tx-sender)))
    (try! (as-contract (stx-transfer? borrow-amount tx-sender tx-sender)))
    
    (map-set loans
      { loan-id: loan-id }
      {
        borrower: tx-sender,
        collateral-amount: collateral-amount,
        borrowed-amount: borrow-amount,
        interest-accrued: u0,
        last-update: stacks-block-height,
        is-active: true
      }
    )
    
    (update-user-loans tx-sender loan-id)
    (var-set next-loan-id (+ loan-id u1))
    (var-set total-pool-balance (- (var-get total-pool-balance) borrow-amount))
    (ok loan-id)
  )
)

(define-public (repay-loan (loan-id uint) (amount uint))
  (let (
    (loan (unwrap! (map-get? loans { loan-id: loan-id }) ERR_LOAN_NOT_FOUND))
    (updated-loan (update-loan-interest loan))
    (total-debt (+ (get borrowed-amount updated-loan) (get interest-accrued updated-loan)))
  )
    (asserts! (get is-active loan) ERR_LOAN_NOT_FOUND)
    (asserts! (is-eq (get borrower loan) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    
    (if (>= amount total-debt)
      (begin
        (try! (stx-transfer? total-debt tx-sender (as-contract tx-sender)))
        (try! (as-contract (stx-transfer? (get collateral-amount loan) tx-sender tx-sender)))
        (map-set loans
          { loan-id: loan-id }
          (merge updated-loan { is-active: false })
        )
        (var-set total-pool-balance (+ (var-get total-pool-balance) (get borrowed-amount updated-loan)))
        (ok true)
      )
      (begin
        (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
        (let (
          (remaining-debt (- total-debt amount))
          (principal-payment (if (>= amount (get borrowed-amount updated-loan)) 
                               (get borrowed-amount updated-loan) 
                               amount))
          (interest-payment (- amount principal-payment))
        )
          (map-set loans
            { loan-id: loan-id }
            (merge updated-loan {
              borrowed-amount: (- (get borrowed-amount updated-loan) principal-payment),
              interest-accrued: (- (get interest-accrued updated-loan) interest-payment),
              last-update: stacks-block-height
            })
          )
          (var-set total-pool-balance (+ (var-get total-pool-balance) principal-payment))
          (ok true)
        )
      )
    )
  )
)
(define-public (liquidate-loan (loan-id uint))
  (let (
    (loan (unwrap! (map-get? loans { loan-id: loan-id }) ERR_LOAN_NOT_FOUND))
    (updated-loan (update-loan-interest loan))
    (collateral-value (* (get collateral-amount updated-loan) (var-get btc-price)))
    (total-debt (+ (get borrowed-amount updated-loan) (get interest-accrued updated-loan)))
    (liquidation-threshold-value (/ (* total-debt LIQUIDATION_THRESHOLD) u100))
  )
    (asserts! (get is-active loan) ERR_LOAN_NOT_FOUND)
    (asserts! (< collateral-value liquidation-threshold-value) ERR_LOAN_HEALTHY)
    
    (let (
      (penalty-amount (/ (* (get collateral-amount updated-loan) LIQUIDATION_PENALTY) u100))
      (liquidator-reward penalty-amount)
      (remaining-collateral (- (get collateral-amount updated-loan) penalty-amount))
    )
      (try! (as-contract (stx-transfer? liquidator-reward tx-sender tx-sender)))
      (map-set loans
        { loan-id: loan-id }
        (merge updated-loan { 
          is-active: false,
          collateral-amount: remaining-collateral
        })
      )
      (var-set total-pool-balance (+ (var-get total-pool-balance) (get borrowed-amount updated-loan)))
      (ok true)
    )
  )
)

(define-public (update-btc-price (new-price uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (var-set btc-price new-price)
    (ok true)
  )
)

(define-private (update-loan-interest (loan { borrower: principal, collateral-amount: uint, borrowed-amount: uint, interest-accrued: uint, last-update: uint, is-active: bool }))
  (let (
    (blocks-passed (- stacks-block-height (get last-update loan)))
    (interest-increment (/ (* (get borrowed-amount loan) INTEREST_RATE blocks-passed) (* u100 u144)))
  )
    (merge loan {
      interest-accrued: (+ (get interest-accrued loan) interest-increment),
      last-update: stacks-block-height
    })
  )
)

(define-private (update-user-loans (user principal) (loan-id uint))
  (let (
    (current-loans (default-to { loan-ids: (list) } (map-get? user-loans { user: user })))
  )
    (map-set user-loans
      { user: user }
      { loan-ids: (unwrap-panic (as-max-len? (append (get loan-ids current-loans) loan-id) u10)) }
    )
  )
)

(define-private (get-user-deposit (user principal))
  (default-to u0 (get amount (map-get? pool-deposits { depositor: user })))
)

(define-read-only (get-loan (loan-id uint))
  (map-get? loans { loan-id: loan-id })
)

(define-read-only (get-user-loans-list (user principal))
  (map-get? user-loans { user: user })
)

(define-read-only (get-pool-balance)
  (var-get total-pool-balance)
)

(define-read-only (get-btc-price)
  (var-get btc-price)
)

(define-read-only (get-loan-health (loan-id uint))
  (match (map-get? loans { loan-id: loan-id })
    loan (let (
      (updated-loan (update-loan-interest loan))
      (collateral-value (* (get collateral-amount updated-loan) (var-get btc-price)))
      (total-debt (+ (get borrowed-amount updated-loan) (get interest-accrued updated-loan)))
    )
      (some (/ (* collateral-value u100) total-debt))
    )
    none
  )
)

(define-read-only (calculate-max-borrow (collateral-amount uint))
  (/ (* collateral-amount (var-get btc-price)) COLLATERAL_RATIO)
)


(define-map loan-alerts
  { loan-id: uint }
  {
    alert-level: uint,
    last-check: uint,
    health-ratio: uint
  }
)

(define-map liquidation-queue
  { position: uint }
  { loan-id: uint }
)

(define-map alert-registry
  { alert-id: uint }
  {
    loan-id: uint,
    borrower: principal,
    alert-type: uint,
    triggered-at: uint
  }
)

(define-public (register-loan-monitoring (loan-id uint))
  (let (
    (loan (unwrap! (map-get? loans { loan-id: loan-id }) ERR_LOAN_NOT_FOUND))
    (health-ratio (unwrap! (get-loan-health loan-id) ERR_LOAN_NOT_FOUND))
  )
    (asserts! (get is-active loan) ERR_LOAN_NOT_FOUND)
    (asserts! (is-eq (get borrower loan) tx-sender) ERR_UNAUTHORIZED)
    
    (map-set loan-alerts
      { loan-id: loan-id }
      {
        alert-level: u0,
        last-check: stacks-block-height,
        health-ratio: health-ratio
      }
    )
    (ok true)
  )
)

(define-public (update-loan-alerts (loan-id uint))
  (let (
    (loan (unwrap! (map-get? loans { loan-id: loan-id }) ERR_LOAN_NOT_FOUND))
    (health-ratio (unwrap! (get-loan-health loan-id) ERR_LOAN_NOT_FOUND))
    (current-alert (map-get? loan-alerts { loan-id: loan-id }))
  )
    (begin
      (asserts! (get is-active loan) ERR_LOAN_NOT_FOUND)
      
      (let (
        (new-alert-level (if (< health-ratio CRITICAL_THRESHOLD) 
                           u2 
                           (if (< health-ratio WARNING_THRESHOLD) u1 u0)))
        (alert-id (var-get alert-counter))
      )
        (let (
          (alert-result (if (> new-alert-level u0)
            (begin
              (map-set alert-registry
                { alert-id: alert-id }
                {
                  loan-id: loan-id,
                  borrower: (get borrower loan),
                  alert-type: new-alert-level,
                  triggered-at: stacks-block-height
                }
              )
              (var-set alert-counter (+ alert-id u1))
              (if (is-eq new-alert-level u2)
                (add-to-liquidation-queue loan-id)
                (ok true)
              )
            )
            (ok true)
          ))
        )
          (map-set loan-alerts
            { loan-id: loan-id }
            {
              alert-level: new-alert-level,
              last-check: stacks-block-height,
              health-ratio: health-ratio
            }
          )
          (ok true)
        )
      )
    )
  )
)

(define-private (add-to-liquidation-queue (loan-id uint))
  (let (
    (queue-position (var-get liquidation-queue-size))
  )
    (if (< queue-position MAX_TRACKED_LOANS)
      (begin
        (map-set liquidation-queue
          { position: queue-position }
          { loan-id: loan-id }
        )
        (var-set liquidation-queue-size (+ queue-position u1))
        (ok true)
      )
      (ok false)
    )
  )
)

(define-read-only (get-loan-alert (loan-id uint))
  (map-get? loan-alerts { loan-id: loan-id })
)

(define-read-only (get-liquidation-candidates)
  (var-get liquidation-queue-size)
)

(define-read-only (get-alert-details (alert-id uint))
  (map-get? alert-registry { alert-id: alert-id })
)

(define-read-only (get-liquidation-queue-item (position uint))
  (map-get? liquidation-queue { position: position })
)


(define-map loan-extensions
  { loan-id: uint }
  {
    extensions-used: uint,
    last-extension: uint,
    total-extension-fees: uint
  }
)

(define-public (extend-loan (loan-id uint))
  (let (
    (loan (unwrap! (map-get? loans { loan-id: loan-id }) ERR_LOAN_NOT_FOUND))
    (extension-data (get-loan-extension-data loan-id))
    (extension-fee (calculate-extension-fee loan-id))
    (extensions-used (get extensions-used extension-data))
  )
    (asserts! (get is-active loan) ERR_LOAN_NOT_FOUND)
    (asserts! (is-eq (get borrower loan) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (< extensions-used MAX_EXTENSIONS) ERR_EXTENSION_LIMIT)
    (asserts! (> extension-fee u0) ERR_EXTENSION_FEE)
    
    (try! (stx-transfer? extension-fee tx-sender (as-contract tx-sender)))
    
    (map-set loan-extensions
      { loan-id: loan-id }
      {
        extensions-used: (+ extensions-used u1),
        last-extension: stacks-block-height,
        total-extension-fees: (+ (get total-extension-fees extension-data) extension-fee)
      }
    )
    
    (var-set total-pool-balance (+ (var-get total-pool-balance) extension-fee))
    (ok true)
  )
)

(define-private (calculate-extension-fee (loan-id uint))
  (match (map-get? loans { loan-id: loan-id })
    loan (let (
      (borrowed-amount (get borrowed-amount loan))
      (base-fee (/ (* borrowed-amount EXTENSION_FEE_RATE) u100))
    )
      base-fee
    )
    u0
  )
)

(define-private (get-loan-extension-data (loan-id uint))
  (default-to 
    { extensions-used: u0, last-extension: u0, total-extension-fees: u0 }
    (map-get? loan-extensions { loan-id: loan-id })
  )
)

(define-read-only (get-extension-info (loan-id uint))
  (map-get? loan-extensions { loan-id: loan-id })
)

(define-read-only (can-extend-loan (loan-id uint))
  (let (
    (extension-data (get-loan-extension-data loan-id))
  )
    (< (get extensions-used extension-data) MAX_EXTENSIONS)
  )
)

(define-read-only (get-extension-fee (loan-id uint))
  (calculate-extension-fee loan-id)
)