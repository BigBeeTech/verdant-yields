;; ========== CONSTANTS ==========

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-OWNER (err u100))
(define-constant ERR-ZERO-AMOUNT (err u101))
(define-constant ERR-INSUFFICIENT-STAKE (err u102))
(define-constant ERR-PAUSED (err u103))
(define-constant ERR-NO-REWARDS (err u104))
(define-constant ERR-OVERFLOW (err u105))

;; ========== DATA VARS ==========

(define-data-var reward-rate uint u10)         ;; reward tokens per block per 1000 staked
(define-data-var total-staked uint u0)         ;; total LP tokens in contract
(define-data-var paused bool false)            ;; emergency pause switch
(define-data-var last-update-block uint u0)    ;; last block rewards were updated
(define-data-var reward-per-token-acc uint u0) ;; accumulated reward per token (scaled 1e6)

;; ========== DATA MAPS ==========

(define-map farmer-stakes
  principal
  {
    amount: uint,
    reward-debt: uint,   ;; reward-per-token snapshot at last interaction
    pending-rewards: uint
  }
)

;; ========== READ-ONLY HELPERS ==========

(define-read-only (get-farmer (who principal))
  (default-to
    { amount: u0, reward-debt: u0, pending-rewards: u0 }
    (map-get? farmer-stakes who)
  )
)

(define-read-only (get-total-staked) (var-get total-staked))
(define-read-only (get-reward-rate) (var-get reward-rate))
(define-read-only (get-paused) (var-get paused))

(define-read-only (compute-reward-per-token)
  (let (
    (ts (var-get total-staked))
    (blocks (- stacks-block-height (var-get last-update-block)))
    (rpt (var-get reward-per-token-acc))
  )
    (if (is-eq ts u0)
      rpt
      (+ rpt (/ (* blocks (var-get reward-rate) u1000000) ts))
    )
  )
)

(define-read-only (pending-harvest (who principal))
  (let (
    (farmer (get-farmer who))
    (rpt (compute-reward-per-token))
    (earned (/ (* (get amount farmer) (- rpt (get reward-debt farmer))) u1000000))
  )
    (+ earned (get pending-rewards farmer))
  )
)

;; ========== INTERNAL UPDATERS ==========

(define-private (update-pool)
  (let ((rpt (compute-reward-per-token)))
    (var-set reward-per-token-acc rpt)
    (var-set last-update-block stacks-block-height)
  )
)

(define-private (update-farmer-rewards (who principal))
  (let (
    (farmer (get-farmer who))
    (rpt (var-get reward-per-token-acc))
    (earned (/ (* (get amount farmer) (- rpt (get reward-debt farmer))) u1000000))
  )
    (map-set farmer-stakes who
      (merge farmer {
        pending-rewards: (+ (get pending-rewards farmer) earned),
        reward-debt: rpt
      })
    )
  )
)

;; ========== PUBLIC FUNCTIONS ==========

(define-public (stake (amount uint))
  (begin
    (asserts! (not (var-get paused)) ERR-PAUSED)
    (asserts! (> amount u0) ERR-ZERO-AMOUNT)
    (update-pool)
    (update-farmer-rewards tx-sender)
    (let ((farmer (get-farmer tx-sender)))
      (map-set farmer-stakes tx-sender
        (merge farmer { amount: (+ (get amount farmer) amount) })
      )
    )
    (var-set total-staked (+ (var-get total-staked) amount))
    (ok true)
  )
)

(define-public (unstake (amount uint))
  (begin
    (asserts! (not (var-get paused)) ERR-PAUSED)
    (asserts! (> amount u0) ERR-ZERO-AMOUNT)
    (let ((farmer (get-farmer tx-sender)))
      (asserts! (>= (get amount farmer) amount) ERR-INSUFFICIENT-STAKE)
      (update-pool)
      (update-farmer-rewards tx-sender)
      (map-set farmer-stakes tx-sender
        (merge (get-farmer tx-sender) { amount: (- (get amount farmer) amount) })
      )
      (var-set total-staked (- (var-get total-staked) amount))
      (ok true)
    )
  )
)

(define-public (harvest)
  (begin
    (asserts! (not (var-get paused)) ERR-PAUSED)
    (update-pool)
    (update-farmer-rewards tx-sender)
    (let (
      (farmer (get-farmer tx-sender))
      (rewards (get pending-rewards (get-farmer tx-sender)))
    )
      (asserts! (> rewards u0) ERR-NO-REWARDS)
      (map-set farmer-stakes tx-sender
        (merge farmer { pending-rewards: u0 })
      )
      ;; In production: transfer reward tokens to tx-sender here
      (ok rewards)
    )
  )
)

;; ========== OWNER FUNCTIONS ==========

(define-public (set-reward-rate (new-rate uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-OWNER)
    (update-pool)
    (var-set reward-rate new-rate)
    (ok true)
  )
)

(define-public (set-paused (state bool))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-OWNER)
    (var-set paused state)
    (ok true)
  )
)