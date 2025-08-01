;; Insurance Premium Prediction Markets
;; Crowdsourced risk assessment for insurance pricing

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_MARKET_NOT_FOUND (err u101))
(define-constant ERR_MARKET_EXPIRED (err u102))
(define-constant ERR_INSUFFICIENT_FUNDS (err u103))
(define-constant ERR_INVALID_PREDICTION (err u104))
(define-constant ERR_MARKET_NOT_RESOLVED (err u105))
(define-constant ERR_ALREADY_PREDICTED (err u106))
(define-constant ERR_MARKET_ALREADY_RESOLVED (err u107))
(define-constant ERR_INVALID_OUTCOME (err u108))

;; Data Variables
(define-data-var market-counter uint u0)
(define-data-var platform-fee-rate uint u250) ;; 2.5% = 250 basis points

;; Data Maps
(define-map markets 
  { market-id: uint }
  {
    creator: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    risk-category: (string-ascii 50),
    expiry-block: uint,
    resolution-block: uint,
    total-pool: uint,
    resolved: bool,
    actual-outcome: (optional uint), ;; Premium amount in basis points
    created-at: uint
  }
)

(define-map predictions
  { market-id: uint, predictor: principal }
  {
    predicted-premium: uint, ;; In basis points (1% = 100 bp)
    stake-amount: uint,
    timestamp: uint
  }
)

(define-map market-participants
  { market-id: uint }
  { participant-count: uint }
)

(define-map user-balances
  { user: principal }
  { balance: uint }
)

(define-map market-outcomes
  { market-id: uint, outcome-range: uint }
  { 
    total-stake: uint,
    participant-count: uint 
  }
)

;; Read-only functions
(define-read-only (get-market (market-id uint))
  (map-get? markets { market-id: market-id })
)

(define-read-only (get-prediction (market-id uint) (predictor principal))
  (map-get? predictions { market-id: market-id, predictor: predictor })
)

(define-read-only (get-market-counter)
  (var-get market-counter)
)

(define-read-only (get-user-balance (user principal))
  (default-to u0 (get balance (map-get? user-balances { user: user })))
)

(define-read-only (get-platform-fee-rate)
  (var-get platform-fee-rate)
)

(define-read-only (get-outcome-stats (market-id uint) (outcome-range uint))
  (map-get? market-outcomes { market-id: market-id, outcome-range: outcome-range })
)

(define-read-only (calculate-outcome-range (premium uint))
  ;; Group premiums into ranges (0-500bp, 500-1000bp, 1000-1500bp, etc.)
  (/ premium u500)
)

(define-read-only (is-market-active (market-id uint))
  (match (get-market market-id)
    market-data 
    (let ((current-block block-height))
      (and 
        (< current-block (get expiry-block market-data))
        (not (get resolved market-data))
      )
    )
    false
  )
)

;; Private functions
(define-private (transfer-stx (amount uint) (from principal) (to principal))
  (stx-transfer? amount from to)
)

(define-private (calculate-platform-fee (amount uint))
  (/ (* amount (var-get platform-fee-rate)) u10000)
)

(define-private (update-user-balance (user principal) (amount uint) (add bool))
  (let ((current-balance (get-user-balance user)))
    (if add
      (begin
        (map-set user-balances { user: user } { balance: (+ current-balance amount) })
        (ok true)
      )
      (if (>= current-balance amount)
        (begin
          (map-set user-balances { user: user } { balance: (- current-balance amount) })
          (ok true)
        )
        ERR_INSUFFICIENT_FUNDS
      )
    )
  )
)

;; Public functions

;; Create a new prediction market
(define-public (create-market 
  (title (string-ascii 100))
  (description (string-ascii 500))
  (risk-category (string-ascii 50))
  (duration-blocks uint)
)
  (let 
    (
      (market-id (+ (var-get market-counter) u1))
      (expiry-block (+ block-height duration-blocks))
    )
    (map-insert markets
      { market-id: market-id }
      {
        creator: tx-sender,
        title: title,
        description: description,
        risk-category: risk-category,
        expiry-block: expiry-block,
        resolution-block: u0,
        total-pool: u0,
        resolved: false,
        actual-outcome: none,
        created-at: block-height
      }
    )
    (map-insert market-participants
      { market-id: market-id }
      { participant-count: u0 }
    )
    (var-set market-counter market-id)
    (ok market-id)
  )
)

;; Make a prediction
(define-public (make-prediction (market-id uint) (predicted-premium uint) (stake-amount uint))
  (let 
    (
      (market-data (unwrap! (get-market market-id) ERR_MARKET_NOT_FOUND))
      (existing-prediction (get-prediction market-id tx-sender))
      (outcome-range (calculate-outcome-range predicted-premium))
      (current-outcome-stats (default-to 
        { total-stake: u0, participant-count: u0 }
        (get-outcome-stats market-id outcome-range)
      ))
      (current-participants (default-to 
        { participant-count: u0 }
        (map-get? market-participants { market-id: market-id })
      ))
    )
    
    ;; Validate market is active
    (asserts! (is-market-active market-id) ERR_MARKET_EXPIRED)
    
    ;; Validate prediction parameters
    (asserts! (and (> predicted-premium u0) (<= predicted-premium u10000)) ERR_INVALID_PREDICTION)
    (asserts! (> stake-amount u0) ERR_INSUFFICIENT_FUNDS)
    
    ;; Check if user already made a prediction
    (asserts! (is-none existing-prediction) ERR_ALREADY_PREDICTED)
    
    ;; Transfer stake from user
    (try! (transfer-stx stake-amount tx-sender (as-contract tx-sender)))
    
    ;; Record prediction
    (map-insert predictions
      { market-id: market-id, predictor: tx-sender }
      {
        predicted-premium: predicted-premium,
        stake-amount: stake-amount,
        timestamp: block-height
      }
    )
    
    ;; Update market total pool
    (map-set markets
      { market-id: market-id }
      (merge market-data { total-pool: (+ (get total-pool market-data) stake-amount) })
    )
    
    ;; Update outcome statistics
    (map-set market-outcomes
      { market-id: market-id, outcome-range: outcome-range }
      {
        total-stake: (+ (get total-stake current-outcome-stats) stake-amount),
        participant-count: (+ (get participant-count current-outcome-stats) u1)
      }
    )
    
    ;; Update participant count
    (map-set market-participants
      { market-id: market-id }
      { participant-count: (+ (get participant-count current-participants) u1) }
    )
    
    (ok true)
  )
)

;; Resolve market with actual outcome
(define-public (resolve-market (market-id uint) (actual-premium uint))
  (let ((market-data (unwrap! (get-market market-id) ERR_MARKET_NOT_FOUND)))
    
    ;; Only market creator or contract owner can resolve
    (asserts! (or (is-eq tx-sender (get creator market-data)) 
                  (is-eq tx-sender CONTRACT_OWNER)) ERR_UNAUTHORIZED)
    
    ;; Market must be expired and not already resolved
    (asserts! (>= block-height (get expiry-block market-data)) ERR_MARKET_EXPIRED)
    (asserts! (not (get resolved market-data)) ERR_MARKET_ALREADY_RESOLVED)
    
    ;; Validate actual outcome
    (asserts! (and (> actual-premium u0) (<= actual-premium u10000)) ERR_INVALID_OUTCOME)
    
    ;; Update market as resolved
    (map-set markets
      { market-id: market-id }
      (merge market-data 
        { 
          resolved: true, 
          actual-outcome: (some actual-premium),
          resolution-block: block-height
        }
      )
    )
    
    (ok true)
  )
)

;; Claim rewards for accurate predictions
(define-public (claim-rewards (market-id uint))
  (let 
    (
      (market-data (unwrap! (get-market market-id) ERR_MARKET_NOT_FOUND))
      (user-prediction (unwrap! (get-prediction market-id tx-sender) ERR_MARKET_NOT_FOUND))
      (actual-premium (unwrap! (get actual-outcome market-data) ERR_MARKET_NOT_RESOLVED))
      (predicted-premium (get predicted-premium user-prediction))
      (stake-amount (get stake-amount user-prediction))
      (accuracy-threshold u100) ;; 1% threshold for "accurate" prediction
      (total-pool (get total-pool market-data))
      (platform-fee (calculate-platform-fee total-pool))
      (reward-pool (- total-pool platform-fee))
    )
    
    ;; Market must be resolved
    (asserts! (get resolved market-data) ERR_MARKET_NOT_RESOLVED)
    
    ;; Calculate accuracy and rewards
    (let 
      (
        (prediction-diff (if (> predicted-premium actual-premium)
                          (- predicted-premium actual-premium)
                          (- actual-premium predicted-premium)))
        (is-accurate (<= prediction-diff accuracy-threshold))
      )
      
      (if is-accurate
        (let 
          (
            (base-reward stake-amount)
            (accuracy-bonus (/ (* stake-amount u20) u100)) ;; 20% bonus for accurate predictions
            (total-reward (+ base-reward accuracy-bonus))
          )
          
          ;; Transfer rewards to user
          (try! (as-contract (transfer-stx total-reward tx-sender tx-sender)))
          (try! (update-user-balance tx-sender total-reward true))
          
          (ok total-reward)
        )
        ;; Inaccurate prediction - only return partial stake
        (let ((partial-return (/ (* stake-amount u70) u100))) ;; Return 70% of stake
          (try! (as-contract (transfer-stx partial-return tx-sender tx-sender)))
          (try! (update-user-balance tx-sender partial-return true))
          
          (ok partial-return)
        )
      )
    )
  )
)

;; Administrative function to update platform fee
(define-public (set-platform-fee-rate (new-rate uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (<= new-rate u1000) ERR_INVALID_PREDICTION) ;; Max 10%
    (var-set platform-fee-rate new-rate)
    (ok true)
  )
)

;; Withdraw platform fees (contract owner only)
(define-public (withdraw-platform-fees (amount uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (as-contract (transfer-stx amount tx-sender CONTRACT_OWNER))
  )
)