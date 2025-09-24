;; Automated Dividend Distribution Contract
;; Proportional profit sharing to micro-investors with reinvestment options and exit mechanisms

;; Constants and Error Codes
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u3001))
(define-constant ERR-INVALID-INVESTMENT (err u3002))
(define-constant ERR-INSUFFICIENT-FUNDS (err u3003))
(define-constant ERR-BUSINESS-NOT-FOUND (err u3004))
(define-constant ERR-ALREADY-INVESTED (err u3005))
(define-constant ERR-NO-INVESTMENT-FOUND (err u3006))
(define-constant ERR-INVALID-AMOUNT (err u3007))
(define-constant ERR-DISTRIBUTION-NOT-READY (err u3008))
(define-constant ERR-ALREADY-CLAIMED (err u3009))
(define-constant ERR-WITHDRAWAL-LOCKED (err u3010))

;; Investment and Distribution Constants
(define-constant MIN-INVESTMENT u1000000) ;; 1 STX minimum
(define-constant PLATFORM-FEE-RATE u250) ;; 2.5% platform fee (250/10000)
(define-constant WITHDRAWAL-LOCK-PERIOD u4320) ;; 30 days in blocks
(define-constant MAX-INVESTORS-PER-BUSINESS u100)

;; Data Variables
(define-data-var next-investment-id uint u1)
(define-data-var total-platform-fees uint u0)
(define-data-var emergency-stop bool false)

;; Data Maps
(define-map business-investments
  { business-id: uint }
  {
    total-invested: uint,
    total-investors: uint,
    funding-goal: uint,
    funding-deadline: uint,
    is-active: bool,
    is-funded: bool,
    total-dividends-paid: uint,
    dividend-periods: uint,
    business-owner: principal
  }
)

(define-map investor-positions
  { business-id: uint, investor: principal }
  {
    investment-amount: uint,
    ownership-percentage: uint,
    total-dividends-received: uint,
    invested-at: uint,
    is-active: bool,
    reinvestment-enabled: bool,
    withdrawal-requested: bool,
    withdrawal-request-time: uint
  }
)

(define-map dividend-distributions
  { business-id: uint, distribution-id: uint }
  {
    total-profit: uint,
    distribution-amount: uint,
    platform-fee: uint,
    distributed-at: uint,
    period-start: uint,
    period-end: uint,
    investors-paid: uint,
    is-complete: bool
  }
)

(define-map investor-dividend-claims
  { business-id: uint, distribution-id: uint, investor: principal }
  {
    dividend-amount: uint,
    claimed: bool,
    claimed-at: uint,
    reinvested: bool
  }
)

(define-map business-metrics
  { business-id: uint }
  {
    total-distributions: uint,
    avg-dividend-yield: uint,
    last-distribution-date: uint,
    performance-score: uint,
    investor-satisfaction: uint
  }
)

(define-map investor-profiles
  { investor: principal }
  {
    total-investments: uint,
    active-investments: uint,
    total-dividends-earned: uint,
    portfolio-value: uint,
    risk-tolerance: (string-ascii 20),
    auto-reinvest: bool
  }
)

(define-map withdrawal-requests
  { business-id: uint, investor: principal }
  {
    requested-amount: uint,
    request-time: uint,
    approval-deadline: uint,
    approved: bool,
    processed: bool
  }
)

;; Read-only Functions
(define-read-only (get-business-investment-info (business-id uint))
  (map-get? business-investments { business-id: business-id })
)

(define-read-only (get-investor-position (business-id uint) (investor principal))
  (map-get? investor-positions { business-id: business-id, investor: investor })
)

(define-read-only (get-dividend-distribution (business-id uint) (distribution-id uint))
  (map-get? dividend-distributions { business-id: business-id, distribution-id: distribution-id })
)

(define-read-only (get-dividend-claim (business-id uint) (distribution-id uint) (investor principal))
  (map-get? investor-dividend-claims { business-id: business-id, distribution-id: distribution-id, investor: investor })
)

(define-read-only (get-investor-profile (investor principal))
  (map-get? investor-profiles { investor: investor })
)

(define-read-only (calculate-ownership-percentage (business-id uint) (investment-amount uint))
  (match (get-business-investment-info business-id)
    business-info (let
                    (
                      (total-invested (get total-invested business-info))
                      (new-total (+ total-invested investment-amount))
                    )
                    (if (> new-total u0)
                      (ok (/ (* investment-amount u10000) new-total))
                      (err u0)))
    (err u0)
  )
)

(define-read-only (calculate-dividend-amount (business-id uint) (investor principal) (total-profit uint))
  (match (get-investor-position business-id investor)
    position (let
               (
                 (ownership-pct (get ownership-percentage position))
                 (dividend-amount (/ (* total-profit ownership-pct) u10000))
               )
               (ok dividend-amount))
    (err ERR-NO-INVESTMENT-FOUND)
  )
)

(define-read-only (get-total-platform-fees)
  (var-get total-platform-fees)
)

(define-read-only (is-emergency-stopped)
  (var-get emergency-stop)
)

;; Public Functions
(define-public (create-investment-opportunity (business-id uint)
                                             (funding-goal uint)
                                             (funding-deadline uint)
                                             (business-owner principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (> funding-goal u0) ERR-INVALID-INVESTMENT)
    (asserts! (> funding-deadline stacks-block-height) ERR-INVALID-INVESTMENT)
    (asserts! (is-none (get-business-investment-info business-id)) ERR-BUSINESS-NOT-FOUND)
    
    (map-set business-investments
      { business-id: business-id }
      {
        total-invested: u0,
        total-investors: u0,
        funding-goal: funding-goal,
        funding-deadline: funding-deadline,
        is-active: true,
        is-funded: false,
        total-dividends-paid: u0,
        dividend-periods: u0,
        business-owner: business-owner
      }
    )
    
    (map-set business-metrics
      { business-id: business-id }
      {
        total-distributions: u0,
        avg-dividend-yield: u0,
        last-distribution-date: u0,
        performance-score: u0,
        investor-satisfaction: u0
      }
    )
    
    (ok true)
  )
)

(define-public (invest-in-business (business-id uint) (investment-amount uint))
  (let
    (
      (business-info (unwrap! (get-business-investment-info business-id) ERR-BUSINESS-NOT-FOUND))
    )
    (asserts! (not (var-get emergency-stop)) ERR-NOT-AUTHORIZED)
    (asserts! (>= investment-amount MIN-INVESTMENT) ERR-INVALID-AMOUNT)
    (asserts! (get is-active business-info) ERR-INVALID-INVESTMENT)
    (asserts! (not (get is-funded business-info)) ERR-INVALID-INVESTMENT)
    (asserts! (<= stacks-block-height (get funding-deadline business-info)) ERR-INVALID-INVESTMENT)
    (asserts! (is-none (get-investor-position business-id tx-sender)) ERR-ALREADY-INVESTED)
    (asserts! (< (get total-investors business-info) MAX-INVESTORS-PER-BUSINESS) ERR-INVALID-INVESTMENT)
    
    (let
      (
        (new-total-invested (+ (get total-invested business-info) investment-amount))
        (ownership-pct (unwrap! (calculate-ownership-percentage business-id investment-amount) ERR-INVALID-INVESTMENT))
      )
      ;; Transfer investment amount
      (try! (stx-transfer? investment-amount tx-sender (as-contract tx-sender)))
      
      ;; Record investor position
      (map-set investor-positions
        { business-id: business-id, investor: tx-sender }
        {
          investment-amount: investment-amount,
          ownership-percentage: ownership-pct,
          total-dividends-received: u0,
          invested-at: stacks-block-height,
          is-active: true,
          reinvestment-enabled: false,
          withdrawal-requested: false,
          withdrawal-request-time: u0
        }
      )
      
      ;; Update business investment info
      (map-set business-investments
        { business-id: business-id }
        (merge business-info
          {
            total-invested: new-total-invested,
            total-investors: (+ (get total-investors business-info) u1),
            is-funded: (>= new-total-invested (get funding-goal business-info))
          }
        )
      )
      
      ;; Update or create investor profile
      (match (get-investor-profile tx-sender)
        profile (map-set investor-profiles
                  { investor: tx-sender }
                  (merge profile
                    {
                      total-investments: (+ (get total-investments profile) investment-amount),
                      active-investments: (+ (get active-investments profile) u1),
                      portfolio-value: (+ (get portfolio-value profile) investment-amount)
                    }
                  ))
        (map-set investor-profiles
          { investor: tx-sender }
          {
            total-investments: investment-amount,
            active-investments: u1,
            total-dividends-earned: u0,
            portfolio-value: investment-amount,
            risk-tolerance: "medium",
            auto-reinvest: false
          }
        )
      )
      
      (ok true)
    )
  )
)

(define-public (distribute-dividends (business-id uint) (total-profit uint) (distribution-id uint))
  (let
    (
      (business-info (unwrap! (get-business-investment-info business-id) ERR-BUSINESS-NOT-FOUND))
      (platform-fee (/ (* total-profit PLATFORM-FEE-RATE) u10000))
      (distribution-amount (- total-profit platform-fee))
    )
    (asserts! (or (is-eq tx-sender CONTRACT-OWNER) 
                 (is-eq tx-sender (get business-owner business-info))) ERR-NOT-AUTHORIZED)
    (asserts! (> total-profit u0) ERR-INVALID-AMOUNT)
    (asserts! (get is-funded business-info) ERR-DISTRIBUTION-NOT-READY)
    (asserts! (is-none (get-dividend-distribution business-id distribution-id)) ERR-ALREADY-CLAIMED)
    
    ;; Record the distribution
    (map-set dividend-distributions
      { business-id: business-id, distribution-id: distribution-id }
      {
        total-profit: total-profit,
        distribution-amount: distribution-amount,
        platform-fee: platform-fee,
        distributed-at: stacks-block-height,
        period-start: (- stacks-block-height u144), ;; Approximate 1 day period
        period-end: stacks-block-height,
        investors-paid: u0,
        is-complete: false
      }
    )
    
    ;; Update platform fees
    (var-set total-platform-fees (+ (var-get total-platform-fees) platform-fee))
    
    ;; Update business metrics
    (map-set business-investments
      { business-id: business-id }
      (merge business-info
        {
          total-dividends-paid: (+ (get total-dividends-paid business-info) distribution-amount),
          dividend-periods: (+ (get dividend-periods business-info) u1)
        }
      )
    )
    
    (ok true)
  )
)

(define-public (claim-dividend (business-id uint) (distribution-id uint))
  (let
    (
      (position (unwrap! (get-investor-position business-id tx-sender) ERR-NO-INVESTMENT-FOUND))
      (distribution (unwrap! (get-dividend-distribution business-id distribution-id) ERR-DISTRIBUTION-NOT-READY))
    )
    (asserts! (not (var-get emergency-stop)) ERR-NOT-AUTHORIZED)
    (asserts! (get is-active position) ERR-NO-INVESTMENT-FOUND)
    (asserts! (is-none (get-dividend-claim business-id distribution-id tx-sender)) ERR-ALREADY-CLAIMED)
    
    (let
      (
        (dividend-amount (unwrap! (calculate-dividend-amount business-id tx-sender (get distribution-amount distribution)) ERR-INVALID-AMOUNT))
        (should-reinvest (get reinvestment-enabled position))
      )
      ;; Record the claim
      (map-set investor-dividend-claims
        { business-id: business-id, distribution-id: distribution-id, investor: tx-sender }
        {
          dividend-amount: dividend-amount,
          claimed: true,
          claimed-at: stacks-block-height,
          reinvested: should-reinvest
        }
      )
      
      ;; Update investor position
      (map-set investor-positions
        { business-id: business-id, investor: tx-sender }
        (merge position { total-dividends-received: (+ (get total-dividends-received position) dividend-amount) })
      )
      
      ;; Update investor profile
      (match (get-investor-profile tx-sender)
        profile (map-set investor-profiles
                  { investor: tx-sender }
                  (merge profile
                    {
                      total-dividends-earned: (+ (get total-dividends-earned profile) dividend-amount),
                      portfolio-value: (if should-reinvest
                                         (+ (get portfolio-value profile) dividend-amount)
                                         (get portfolio-value profile))
                    }
                  ))
        false
      )
      
      ;; Either transfer dividend or reinvest
      (if should-reinvest
        (ok true) ;; Reinvestment logic would go here
        (as-contract (stx-transfer? dividend-amount tx-sender tx-sender)))
    )
  )
)

(define-public (request-withdrawal (business-id uint) (withdrawal-amount uint))
  (let
    (
      (position (unwrap! (get-investor-position business-id tx-sender) ERR-NO-INVESTMENT-FOUND))
    )
    (asserts! (not (var-get emergency-stop)) ERR-NOT-AUTHORIZED)
    (asserts! (get is-active position) ERR-NO-INVESTMENT-FOUND)
    (asserts! (<= withdrawal-amount (get investment-amount position)) ERR-INSUFFICIENT-FUNDS)
    (asserts! (not (get withdrawal-requested position)) ERR-WITHDRAWAL-LOCKED)
    (asserts! (>= (- stacks-block-height (get invested-at position)) WITHDRAWAL-LOCK-PERIOD) ERR-WITHDRAWAL-LOCKED)
    
    ;; Record withdrawal request
    (map-set withdrawal-requests
      { business-id: business-id, investor: tx-sender }
      {
        requested-amount: withdrawal-amount,
        request-time: stacks-block-height,
        approval-deadline: (+ stacks-block-height u144), ;; 1 day approval period
        approved: false,
        processed: false
      }
    )
    
    ;; Update position status
    (map-set investor-positions
      { business-id: business-id, investor: tx-sender }
      (merge position
        {
          withdrawal-requested: true,
          withdrawal-request-time: stacks-block-height
        }
      )
    )
    
    (ok true)
  )
)

(define-public (enable-auto-reinvestment (business-id uint) (enabled bool))
  (let
    (
      (position (unwrap! (get-investor-position business-id tx-sender) ERR-NO-INVESTMENT-FOUND))
    )
    (asserts! (get is-active position) ERR-NO-INVESTMENT-FOUND)
    
    (map-set investor-positions
      { business-id: business-id, investor: tx-sender }
      (merge position { reinvestment-enabled: enabled })
    )
    
    (ok true)
  )
)

(define-public (emergency-stop-toggle)
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (var-set emergency-stop (not (var-get emergency-stop)))
    (ok (var-get emergency-stop))
  )
)

(define-public (withdraw-platform-fees (amount uint) (recipient principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (<= amount (var-get total-platform-fees)) ERR-INSUFFICIENT-FUNDS)
    
    (var-set total-platform-fees (- (var-get total-platform-fees) amount))
    (as-contract (stx-transfer? amount tx-sender recipient))
  )
)
