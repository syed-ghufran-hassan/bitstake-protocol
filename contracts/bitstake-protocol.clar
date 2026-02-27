;; ============================================================
;; BitStake Protocol - Production Refactored
;; ============================================================

;; ================= ERRORS =================

(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-ZERO-AMOUNT (err u101))
(define-constant ERR-NO-STAKE (err u102))
(define-constant ERR-TOO-EARLY (err u103))
(define-constant ERR-INVALID-RATE (err u104))
(define-constant ERR-INSUFFICIENT-REWARDS (err u105))
(define-constant ERR-INVALID-PERIOD (err u106))
(define-constant ERR-OWNER-UNCHANGED (err u107))

;; ================= CONSTANTS =================

(define-constant BPS-DENOMINATOR u10000)
(define-constant BLOCKS-PER-YEAR u52560) ;; ~365 days

(define-constant SBTC-CONTRACT
  'ST1F7QA2MDF17S807EPA36TSS8AMEFY4KA9TVGWXT.sbtc-token)

;; ================= STORAGE =================

(define-map stakes
  { staker: principal }
  {
    amount: uint,
    last-claim-height: uint,
  }
)

(define-map rewards-claimed
  { staker: principal }
  { amount: uint }
)

(define-data-var reward-rate uint u50) ;; 0.50% default (50 BPS)
(define-data-var reward-pool uint u0)
(define-data-var min-stake-period uint u1440)
(define-data-var total-staked uint u0)
(define-data-var contract-owner principal tx-sender)

;; ============================================================
;; INTERNAL HELPERS
;; ============================================================

(define-private (accrue-rewards (user principal))
  (match (map-get? stakes { staker: user })
    stake-data
      (let (
            (amount (get amount stake-data))
            (blocks (- stacks-block-height
                       (get last-claim-height stake-data)))
            (yearly-reward (/ (* amount (var-get reward-rate))
                              BPS-DENOMINATOR))
            (reward (/ (* yearly-reward blocks) BLOCKS-PER-YEAR))
           )
        reward
      )
    u0
  )
)

(define-private (update-claimed (user principal) (amount uint))
  (match (map-get? rewards-claimed { staker: user })
    prev
      (map-set rewards-claimed { staker: user }
        { amount: (+ amount (get amount prev)) })
    (map-set rewards-claimed { staker: user }
      { amount: amount })
  )
)

;; ============================================================
;; ADMIN
;; ============================================================

(define-public (set-contract-owner (new-owner principal))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner))
              ERR-NOT-AUTHORIZED)
    (asserts! (not (is-eq new-owner (var-get contract-owner)))
              ERR-OWNER-UNCHANGED)
    (var-set contract-owner new-owner)
    (ok true)
  )
)

(define-public (set-reward-rate (new-rate uint))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner))
              ERR-NOT-AUTHORIZED)
    (asserts! (<= new-rate u2000) ERR-INVALID-RATE) ;; Max 20%
    (var-set reward-rate new-rate)
    (ok true)
  )
)

(define-public (set-min-stake-period (new-period uint))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner))
              ERR-NOT-AUTHORIZED)
    (asserts! (> new-period u0) ERR-INVALID-PERIOD)
    (var-set min-stake-period new-period)
    (ok true)
  )
)

(define-public (add-to-reward-pool (amount uint))
  (begin
    (asserts! (> amount u0) ERR-ZERO-AMOUNT)

    (try!
      (contract-call? SBTC-CONTRACT
        transfer amount tx-sender (as-contract tx-sender) none))

    (var-set reward-pool (+ (var-get reward-pool) amount))
    (ok true)
  )
)

;; ============================================================
;; STAKING
;; ============================================================

(define-public (stake (amount uint))
  (begin
    (asserts! (> amount u0) ERR-ZERO-AMOUNT)

    (try!
      (contract-call? SBTC-CONTRACT
        transfer amount tx-sender (as-contract tx-sender) none))

    (match (map-get? stakes { staker: tx-sender })
      prev
        (map-set stakes { staker: tx-sender }
          {
            amount: (+ amount (get amount prev)),
            last-claim-height: stacks-block-height,
          })
      (map-set stakes { staker: tx-sender }
        {
          amount: amount,
          last-claim-height: stacks-block-height,
        })
    )

    (var-set total-staked (+ (var-get total-staked) amount))
    (ok true)
  )
)

(define-public (claim-rewards)
  (let (
        (stake-data (unwrap!
                      (map-get? stakes { staker: tx-sender })
                      ERR-NO-STAKE))
        (reward (accrue-rewards tx-sender))
       )
    (asserts! (> reward u0) ERR-NO-STAKE)
    (asserts! (<= reward (var-get reward-pool))
              ERR-INSUFFICIENT-REWARDS)

    (var-set reward-pool (- (var-get reward-pool) reward))

    (update-claimed tx-sender reward)

    (map-set stakes { staker: tx-sender }
      {
        amount: (get amount stake-data),
        last-claim-height: stacks-block-height,
      })

    (as-contract
      (try!
        (contract-call? SBTC-CONTRACT
          transfer reward (as-contract tx-sender)
          tx-sender none)))

    (ok reward)
  )
)

(define-public (unstake (amount uint))
  (let (
        (stake-data (unwrap!
                      (map-get? stakes { staker: tx-sender })
                      ERR-NO-STAKE))
        (staked-amount (get amount stake-data))
        (duration (- stacks-block-height
                     (get last-claim-height stake-data)))
       )
    (asserts! (> amount u0) ERR-ZERO-AMOUNT)
    (asserts! (>= staked-amount amount) ERR-NO-STAKE)
    (asserts! (>= duration (var-get min-stake-period))
              ERR-TOO-EARLY)

    ;; Accrue & distribute rewards first
    (let ((reward (accrue-rewards tx-sender)))
      (when (> reward u0)
        (asserts! (<= reward (var-get reward-pool))
                  ERR-INSUFFICIENT-REWARDS)
        (var-set reward-pool (- (var-get reward-pool) reward))
        (update-claimed tx-sender reward)
      )
    )

    ;; Update stake
    (if (> staked-amount amount)
        (map-set stakes { staker: tx-sender }
          {
            amount: (- staked-amount amount),
            last-claim-height: stacks-block-height,
          })
        (map-delete stakes { staker: tx-sender })
    )

    (var-set total-staked (- (var-get total-staked) amount))

    (as-contract
      (try!
        (contract-call? SBTC-CONTRACT
          transfer amount (as-contract tx-sender)
          tx-sender none)))

    (ok true)
  )
)

;; ============================================================
;; READ ONLY
;; ============================================================

(define-read-only (get-stake-info (user principal))
  (map-get? stakes { staker: user })
)

(define-read-only (get-total-staked)
  (var-get total-staked)
)

(define-read-only (get-reward-pool)
  (var-get reward-pool)
)

(define-read-only (get-reward-rate)
  (var-get reward-rate)
)

(define-read-only (get-current-apy-bps)
  (var-get reward-rate)
)
