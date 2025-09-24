;; Business Performance Oracle Contract
;; Integration with business accounting systems for transparent revenue and profit reporting to investors

;; Constants and Error Codes
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u1001))
(define-constant ERR-INVALID-BUSINESS (err u1002))
(define-constant ERR-INVALID-AMOUNT (err u1003))
(define-constant ERR-INVALID-PERIOD (err u1004))
(define-constant ERR-DATA-ALREADY-EXISTS (err u1005))
(define-constant ERR-NO-DATA-FOUND (err u1006))
(define-constant ERR-ORACLE-NOT-AUTHORIZED (err u1007))

;; Data Variables
(define-data-var next-business-id uint u1)
(define-data-var oracle-fee uint u100) ;; Fee in microSTX for oracle services

;; Data Maps
(define-map businesses
  { business-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    description: (string-ascii 500),
    industry: (string-ascii 50),
    registered-at: uint,
    is-active: bool,
    total-revenue: uint,
    total-profit: uint,
    reporting-periods: uint
  }
)

(define-map authorized-oracles
  { oracle: principal }
  {
    is-active: bool,
    authorized-at: uint,
    total-reports: uint
  }
)

(define-map performance-reports
  { business-id: uint, period: uint }
  {
    revenue: uint,
    expenses: uint,
    profit: uint,
    reported-by: principal,
    reported-at: uint,
    verified: bool,
    verification-count: uint
  }
)

(define-map business-metrics
  { business-id: uint }
  {
    avg-monthly-revenue: uint,
    avg-monthly-profit: uint,
    growth-rate: int,
    profitability-ratio: uint,
    last-updated: uint
  }
)

(define-map oracle-verifications
  { business-id: uint, period: uint, oracle: principal }
  {
    verified-at: uint,
    verification-status: bool
  }
)

;; Read-only Functions
(define-read-only (get-business-info (business-id uint))
  (map-get? businesses { business-id: business-id })
)

(define-read-only (get-performance-report (business-id uint) (period uint))
  (map-get? performance-reports { business-id: business-id, period: period })
)

(define-read-only (get-business-metrics (business-id uint))
  (map-get? business-metrics { business-id: business-id })
)

(define-read-only (is-authorized-oracle (oracle principal))
  (match (map-get? authorized-oracles { oracle: oracle })
    oracle-data (get is-active oracle-data)
    false
  )
)

(define-read-only (get-oracle-info (oracle principal))
  (map-get? authorized-oracles { oracle: oracle })
)

(define-read-only (calculate-profit-margin (business-id uint) (period uint))
  (match (get-performance-report business-id period)
    report (if (> (get revenue report) u0)
             (ok (/ (* (get profit report) u10000) (get revenue report)))
             (err u0))
    (err u0)
  )
)

(define-read-only (get-total-businesses)
  (- (var-get next-business-id) u1)
)

;; Public Functions
(define-public (register-business (name (string-ascii 100)) (description (string-ascii 500)) (industry (string-ascii 50)))
  (let
    (
      (business-id (var-get next-business-id))
    )
    (asserts! (> (len name) u0) ERR-INVALID-BUSINESS)
    (asserts! (> (len description) u0) ERR-INVALID-BUSINESS)
    (asserts! (> (len industry) u0) ERR-INVALID-BUSINESS)
    
    (map-set businesses
      { business-id: business-id }
      {
        owner: tx-sender,
        name: name,
        description: description,
        industry: industry,
        registered-at: stacks-block-height,
        is-active: true,
        total-revenue: u0,
        total-profit: u0,
        reporting-periods: u0
      }
    )
    
    (var-set next-business-id (+ business-id u1))
    (ok business-id)
  )
)

(define-public (authorize-oracle (oracle principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (map-set authorized-oracles
      { oracle: oracle }
      {
        is-active: true,
        authorized-at: stacks-block-height,
        total-reports: u0
      }
    )
    (ok true)
  )
)

(define-public (deauthorize-oracle (oracle principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (match (map-get? authorized-oracles { oracle: oracle })
      oracle-data (begin
                    (map-set authorized-oracles
                      { oracle: oracle }
                      (merge oracle-data { is-active: false })
                    )
                    (ok true))
      ERR-NO-DATA-FOUND
    )
  )
)

(define-public (submit-performance-report (business-id uint) (period uint) (revenue uint) (expenses uint))
  (let
    (
      (profit (if (>= revenue expenses) (- revenue expenses) u0))
    )
    (asserts! (is-authorized-oracle tx-sender) ERR-ORACLE-NOT-AUTHORIZED)
    (asserts! (> revenue u0) ERR-INVALID-AMOUNT)
    (asserts! (>= revenue expenses) ERR-INVALID-AMOUNT)
    (asserts! (> period u0) ERR-INVALID-PERIOD)
    (asserts! (is-some (get-business-info business-id)) ERR-INVALID-BUSINESS)
    (asserts! (is-none (get-performance-report business-id period)) ERR-DATA-ALREADY-EXISTS)
    
    ;; Submit the performance report
    (map-set performance-reports
      { business-id: business-id, period: period }
      {
        revenue: revenue,
        expenses: expenses,
        profit: profit,
        reported-by: tx-sender,
        reported-at: stacks-block-height,
        verified: false,
        verification-count: u0
      }
    )
    
    ;; Update business totals
    (match (get-business-info business-id)
      business-info (map-set businesses
                      { business-id: business-id }
                      (merge business-info
                        {
                          total-revenue: (+ (get total-revenue business-info) revenue),
                          total-profit: (+ (get total-profit business-info) profit),
                          reporting-periods: (+ (get reporting-periods business-info) u1)
                        }
                      ))
      false
    )
    
    ;; Update oracle statistics
    (match (get-oracle-info tx-sender)
      oracle-info (map-set authorized-oracles
                    { oracle: tx-sender }
                    (merge oracle-info { total-reports: (+ (get total-reports oracle-info) u1) })
                  )
      false
    )
    
    ;; Update business metrics
    (unwrap-panic (update-business-metrics business-id))
    
    (ok true)
  )
)

(define-public (verify-report (business-id uint) (period uint) (verification-status bool))
  (begin
    (asserts! (is-authorized-oracle tx-sender) ERR-ORACLE-NOT-AUTHORIZED)
    (asserts! (is-some (get-performance-report business-id period)) ERR-NO-DATA-FOUND)
    
    ;; Record the verification
    (map-set oracle-verifications
      { business-id: business-id, period: period, oracle: tx-sender }
      {
        verified-at: stacks-block-height,
        verification-status: verification-status
      }
    )
    
    ;; Update report verification count
    (match (get-performance-report business-id period)
      report (map-set performance-reports
               { business-id: business-id, period: period }
               (merge report
                 {
                   verification-count: (+ (get verification-count report) u1),
                   verified: (>= (+ (get verification-count report) u1) u2)
                 }
               ))
      false
    )
    
    (ok true)
  )
)

(define-public (update-business-status (business-id uint) (is-active bool))
  (begin
    (match (get-business-info business-id)
      business-info (if (is-eq tx-sender (get owner business-info))
                      (begin
                        (map-set businesses
                          { business-id: business-id }
                          (merge business-info { is-active: is-active })
                        )
                        (ok true))
                      ERR-NOT-AUTHORIZED)
      ERR-INVALID-BUSINESS
    )
  )
)

;; Private Functions
(define-private (update-business-metrics (business-id uint))
  (match (get-business-info business-id)
    business-info (let
                    (
                      (periods (get reporting-periods business-info))
                      (avg-revenue (if (> periods u0) (/ (get total-revenue business-info) periods) u0))
                      (avg-profit (if (> periods u0) (/ (get total-profit business-info) periods) u0))
                      (profitability (if (> (get total-revenue business-info) u0)
                                       (/ (* (get total-profit business-info) u10000) (get total-revenue business-info))
                                       u0))
                    )
                    (map-set business-metrics
                      { business-id: business-id }
                      {
                        avg-monthly-revenue: avg-revenue,
                        avg-monthly-profit: avg-profit,
                        growth-rate: 0,
                        profitability-ratio: profitability,
                        last-updated: stacks-block-height
                      }
                    )
                    (ok true))
    (err u0)
  )
)

;; Set oracle fee (only contract owner)
(define-public (set-oracle-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (var-set oracle-fee new-fee)
    (ok true)
  )
)

;; Get oracle fee
(define-read-only (get-oracle-fee)
  (var-get oracle-fee)
)
