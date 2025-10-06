(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_INVALID_AMOUNT (err u105))
(define-constant ERR_SELF_REFERRAL (err u300))
(define-constant ERR_ALREADY_REFERRED (err u301))
(define-constant ERR_INSUFFICIENT_REWARDS (err u302))

(define-constant REFERRAL_REWARD_RATE u10)
(define-constant MIN_WITHDRAWAL u1000000)

(define-data-var total-referral-pool uint u0)
(define-data-var total-rewards-distributed uint u0)

(define-map referral-links
  { referrer: principal }
  {
    total-referrals: uint,
    total-earnings: uint,
    pending-rewards: uint,
    joined-at: uint
  }
)

(define-map user-referrers
  { user: principal }
  { referred-by: principal }
)

(define-map referral-activity
  { referrer: principal, referee: principal }
  {
    total-activity-value: uint,
    rewards-earned: uint,
    last-activity: uint
  }
)

(define-public (register-referral (referrer principal))
  (let (
    (existing-referrer (map-get? user-referrers { user: tx-sender }))
  )
    (asserts! (not (is-eq tx-sender referrer)) ERR_SELF_REFERRAL)
    (asserts! (is-none existing-referrer) ERR_ALREADY_REFERRED)
    
    (map-set user-referrers
      { user: tx-sender }
      { referred-by: referrer }
    )
    
    (let (
      (referrer-data (get-referrer-data referrer))
    )
      (map-set referral-links
        { referrer: referrer }
        (merge referrer-data {
          total-referrals: (+ (get total-referrals referrer-data) u1)
        })
      )
    )
    (ok true)
  )
)

(define-public (record-referral-activity (user principal) (activity-value uint))
  (let (
    (referrer-record (map-get? user-referrers { user: user }))
  )
    (match referrer-record
      record (let (
        (referrer (get referred-by record))
        (reward-amount (/ (* activity-value REFERRAL_REWARD_RATE) u100))
        (referrer-data (get-referrer-data referrer))
        (activity-data (get-activity-data referrer user))
      )
        (map-set referral-links
          { referrer: referrer }
          (merge referrer-data {
            total-earnings: (+ (get total-earnings referrer-data) reward-amount),
            pending-rewards: (+ (get pending-rewards referrer-data) reward-amount)
          })
        )
        
        (map-set referral-activity
          { referrer: referrer, referee: user }
          (merge activity-data {
            total-activity-value: (+ (get total-activity-value activity-data) activity-value),
            rewards-earned: (+ (get rewards-earned activity-data) reward-amount),
            last-activity: stacks-block-height
          })
        )
        
        (var-set total-referral-pool (+ (var-get total-referral-pool) reward-amount))
        (ok reward-amount)
      )
      (ok u0)
    )
  )
)

(define-public (claim-rewards)
  (let (
    (referrer-data (get-referrer-data tx-sender))
    (pending (get pending-rewards referrer-data))
  )
    (asserts! (>= pending MIN_WITHDRAWAL) ERR_INSUFFICIENT_REWARDS)
    (asserts! (>= (var-get total-referral-pool) pending) ERR_INSUFFICIENT_REWARDS)
    
    (try! (as-contract (stx-transfer? pending tx-sender tx-sender)))
    
    (map-set referral-links
      { referrer: tx-sender }
      (merge referrer-data { pending-rewards: u0 })
    )
    
    (var-set total-referral-pool (- (var-get total-referral-pool) pending))
    (var-set total-rewards-distributed (+ (var-get total-rewards-distributed) pending))
    (ok pending)
  )
)

(define-public (fund-referral-pool (amount uint))
  (begin
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (var-set total-referral-pool (+ (var-get total-referral-pool) amount))
    (ok true)
  )
)

(define-private (get-referrer-data (referrer principal))
  (default-to
    { total-referrals: u0, total-earnings: u0, pending-rewards: u0, joined-at: stacks-block-height }
    (map-get? referral-links { referrer: referrer })
  )
)

(define-private (get-activity-data (referrer principal) (referee principal))
  (default-to
    { total-activity-value: u0, rewards-earned: u0, last-activity: stacks-block-height }
    (map-get? referral-activity { referrer: referrer, referee: referee })
  )
)

(define-read-only (get-referrer-info (referrer principal))
  (map-get? referral-links { referrer: referrer })
)

(define-read-only (get-user-referrer (user principal))
  (map-get? user-referrers { user: user })
)

(define-read-only (get-referral-stats (referrer principal) (referee principal))
  (map-get? referral-activity { referrer: referrer, referee: referee })
)

(define-read-only (get-pending-rewards (referrer principal))
  (get pending-rewards (get-referrer-data referrer))
)

(define-read-only (get-total-pool)
  (var-get total-referral-pool)
)

(define-read-only (can-claim (referrer principal))
  (>= (get pending-rewards (get-referrer-data referrer)) MIN_WITHDRAWAL)
)
