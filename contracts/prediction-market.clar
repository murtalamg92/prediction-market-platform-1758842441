;; Prediction Market Platform Contract
;; Create markets, place bets, and resolve outcomes using external data oracles

;; Constants
(define-constant ERR-NOT-AUTHORIZED (err u401))
(define-constant ERR-MARKET-NOT-FOUND (err u402))
(define-constant ERR-INVALID-BET (err u403))
(define-constant ERR-MARKET-CLOSED (err u404))
(define-constant ERR-ALREADY-RESOLVED (err u405))
(define-constant ERR-INSUFFICIENT-BALANCE (err u406))
(define-constant ERR-INVALID-OUTCOME (err u407))

(define-constant MIN-BET-AMOUNT u100)
(define-constant PLATFORM-FEE u5) ;; 5%

;; Data Variables
(define-data-var next-market-id uint u1)
(define-data-var total-markets uint u0)
(define-data-var total-bets uint u0)
(define-data-var platform-revenue uint u0)

;; Data Maps
(define-map markets
  { market-id: uint }
  {
    creator: principal,
    question: (string-ascii 200),
    description: (string-ascii 500),
    resolution-date: uint,
    total-pool: uint,
    outcome-a-pool: uint,
    outcome-b-pool: uint,
    resolved: bool,
    winning-outcome: (optional bool),
    created-at: uint,
    status: (string-ascii 20)
  }
)

(define-map bets
  { bet-id: uint }
  {
    market-id: uint,
    bettor: principal,
    outcome: bool,
    amount: uint,
    odds: uint,
    timestamp: uint,
    claimed: bool
  }
)

(define-map user-bets
  { user: principal, bet-index: uint }
  { bet-id: uint }
)

(define-map user-bet-counts
  { user: principal }
  { count: uint }
)

(define-map market-outcomes
  { market-id: uint, outcome: bool }
  {
    total-amount: uint,
    bet-count: uint
  }
)

;; Private Functions
(define-private (increment-user-bet-count (user principal))
  (let (
    (current-count (default-to u0 (get count (map-get? user-bet-counts { user: user }))))
    (new-count (+ current-count u1))
  )
    (map-set user-bet-counts { user: user } { count: new-count })
    new-count
  )
)

(define-private (add-user-bet (user principal) (bet-id uint))
  (let (
    (bet-index (- (increment-user-bet-count user) u1))
  )
    (map-set user-bets { user: user, bet-index: bet-index } { bet-id: bet-id })
    (ok bet-index)
  )
)

(define-private (calculate-odds (outcome-pool uint) (total-pool uint))
  (if (> total-pool u0)
    (/ (* u10000 total-pool) outcome-pool)
    u10000
  )
)

(define-private (calculate-platform-fee (amount uint))
  (/ (* amount PLATFORM-FEE) u100)
)

;; Public Functions
(define-public (create-market (question (string-ascii 200)) (description (string-ascii 500)) (resolution-date uint))
  (let (
    (market-id (var-get next-market-id))
    (creator tx-sender)
  )
    (asserts! (> (len question) u0) ERR-INVALID-BET)
    (asserts! (> resolution-date stacks-block-height) ERR-INVALID-BET)
    
    (map-set markets
      { market-id: market-id }
      {
        creator: creator,
        question: question,
        description: description,
        resolution-date: resolution-date,
        total-pool: u0,
        outcome-a-pool: u0,
        outcome-b-pool: u0,
        resolved: false,
        winning-outcome: none,
        created-at: stacks-block-height,
        status: "active"
      }
    )
    
    ;; Initialize outcome pools
    (map-set market-outcomes
      { market-id: market-id, outcome: true }
      { total-amount: u0, bet-count: u0 }
    )
    (map-set market-outcomes
      { market-id: market-id, outcome: false }
      { total-amount: u0, bet-count: u0 }
    )
    
    (var-set next-market-id (+ market-id u1))
    (var-set total-markets (+ (var-get total-markets) u1))
    
    (ok market-id)
  )
)

(define-public (place-bet (market-id uint) (outcome bool) (amount uint))
  (let (
    (market-data (unwrap! (map-get? markets { market-id: market-id }) ERR-MARKET-NOT-FOUND))
    (bettor tx-sender)
    (bet-id (+ (var-get total-bets) u1))
    (platform-fee (calculate-platform-fee amount))
    (bet-amount (- amount platform-fee))
  )
    (asserts! (>= amount MIN-BET-AMOUNT) ERR-INVALID-BET)
    (asserts! (is-eq (get status market-data) "active") ERR-MARKET-CLOSED)
    (asserts! (not (get resolved market-data)) ERR-ALREADY-RESOLVED)
    (asserts! (< stacks-block-height (get resolution-date market-data)) ERR-MARKET-CLOSED)
    
    ;; Calculate current odds
    (let (
      (current-outcome-pool (if outcome (get outcome-a-pool market-data) (get outcome-b-pool market-data)))
      (current-odds (calculate-odds (+ current-outcome-pool bet-amount) (+ (get total-pool market-data) bet-amount)))
    )
      ;; Record bet
      (map-set bets
        { bet-id: bet-id }
        {
          market-id: market-id,
          bettor: bettor,
          outcome: outcome,
          amount: bet-amount,
          odds: current-odds,
          timestamp: stacks-block-height,
          claimed: false
        }
      )
      
      ;; Add to user's bets
      (unwrap-panic (add-user-bet bettor bet-id))
      
      ;; Update market pools
      (map-set markets
        { market-id: market-id }
        (merge market-data {
          total-pool: (+ (get total-pool market-data) bet-amount),
          outcome-a-pool: (if outcome 
                           (+ (get outcome-a-pool market-data) bet-amount)
                           (get outcome-a-pool market-data)),
          outcome-b-pool: (if (not outcome)
                           (+ (get outcome-b-pool market-data) bet-amount)
                           (get outcome-b-pool market-data))
        })
      )
      
      ;; Update outcome stats
      (let (
        (outcome-stats (default-to { total-amount: u0, bet-count: u0 }
                         (map-get? market-outcomes { market-id: market-id, outcome: outcome })))
      )
        (map-set market-outcomes
          { market-id: market-id, outcome: outcome }
          {
            total-amount: (+ (get total-amount outcome-stats) bet-amount),
            bet-count: (+ (get bet-count outcome-stats) u1)
          }
        )
      )
      
      ;; Update global counters
      (var-set total-bets bet-id)
      (var-set platform-revenue (+ (var-get platform-revenue) platform-fee))
      
      (ok bet-id)
    )
  )
)

(define-public (resolve-market (market-id uint) (winning-outcome bool))
  (let (
    (market-data (unwrap! (map-get? markets { market-id: market-id }) ERR-MARKET-NOT-FOUND))
  )
    (asserts! (is-eq tx-sender (get creator market-data)) ERR-NOT-AUTHORIZED)
    (asserts! (not (get resolved market-data)) ERR-ALREADY-RESOLVED)
    (asserts! (>= stacks-block-height (get resolution-date market-data)) ERR-MARKET-CLOSED)
    
    (map-set markets
      { market-id: market-id }
      (merge market-data {
        resolved: true,
        winning-outcome: (some winning-outcome),
        status: "resolved"
      })
    )
    
    (ok true)
  )
)

(define-public (claim-winnings (bet-id uint))
  (let (
    (bet-data (unwrap! (map-get? bets { bet-id: bet-id }) ERR-INVALID-BET))
    (market-data (unwrap! (map-get? markets { market-id: (get market-id bet-data) }) ERR-MARKET-NOT-FOUND))
    (bettor (get bettor bet-data))
  )
    (asserts! (is-eq tx-sender bettor) ERR-NOT-AUTHORIZED)
    (asserts! (get resolved market-data) ERR-MARKET-CLOSED)
    (asserts! (not (get claimed bet-data)) ERR-ALREADY-RESOLVED)
    
    ;; Check if bet won
    (let (
      (winning-outcome (unwrap! (get winning-outcome market-data) ERR-INVALID-OUTCOME))
      (bet-won (is-eq (get outcome bet-data) winning-outcome))
    )
      (if bet-won
        (let (
          (winning-pool (if winning-outcome (get outcome-a-pool market-data) (get outcome-b-pool market-data)))
          (total-pool (get total-pool market-data))
          (bet-amount (get amount bet-data))
          (winnings (if (> winning-pool u0) 
                      (/ (* bet-amount total-pool) winning-pool) 
                      u0))
        )
          ;; Mark as claimed
          (map-set bets
            { bet-id: bet-id }
            (merge bet-data { claimed: true })
          )
          
          (ok winnings)
        )
        ;; Bet lost, no winnings
        (begin
          (map-set bets
            { bet-id: bet-id }
            (merge bet-data { claimed: true })
          )
          (ok u0)
        )
      )
    )
  )
)

;; Read-only Functions
(define-read-only (get-market (market-id uint))
  (map-get? markets { market-id: market-id })
)

(define-read-only (get-bet (bet-id uint))
  (map-get? bets { bet-id: bet-id })
)

(define-read-only (get-user-bet (user principal) (bet-index uint))
  (map-get? user-bets { user: user, bet-index: bet-index })
)

(define-read-only (get-user-bet-count (user principal))
  (default-to u0 (get count (map-get? user-bet-counts { user: user })))
)

(define-read-only (get-market-outcome-stats (market-id uint) (outcome bool))
  (map-get? market-outcomes { market-id: market-id, outcome: outcome })
)

(define-read-only (get-current-odds (market-id uint) (outcome bool))
  (match (map-get? markets { market-id: market-id })
    market-data
    (let (
      (outcome-pool (if outcome (get outcome-a-pool market-data) (get outcome-b-pool market-data)))
      (total-pool (get total-pool market-data))
    )
      (if (> outcome-pool u0)
        (calculate-odds outcome-pool total-pool)
        u10000
      )
    )
    u0
  )
)

(define-read-only (get-platform-stats)
  {
    total-markets: (var-get total-markets),
    total-bets: (var-get total-bets),
    platform-revenue: (var-get platform-revenue),
    next-market-id: (var-get next-market-id)
  }
)

