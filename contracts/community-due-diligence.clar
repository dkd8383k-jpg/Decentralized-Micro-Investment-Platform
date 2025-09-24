;; Community Due Diligence Contract
;; Crowdsourced business evaluation system with local market knowledge and risk assessment

;; Constants and Error Codes
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u2001))
(define-constant ERR-INVALID-PROPOSAL (err u2002))
(define-constant ERR-PROPOSAL-NOT-FOUND (err u2003))
(define-constant ERR-ALREADY-EVALUATED (err u2004))
(define-constant ERR-EVALUATION-PERIOD-ENDED (err u2005))
(define-constant ERR-INVALID-SCORE (err u2006))
(define-constant ERR-INSUFFICIENT-EVALUATIONS (err u2007))
(define-constant ERR-PROPOSAL-ALREADY-DECIDED (err u2008))
(define-constant ERR-EVALUATOR-NOT-QUALIFIED (err u2009))

;; Constants for evaluation
(define-constant MIN-EVALUATIONS u5)
(define-constant MAX-SCORE u100)
(define-constant EVALUATION-PERIOD u1008) ;; blocks for evaluation period (about 1 week)
(define-constant MIN-EVALUATOR-REPUTATION u50)

;; Data Variables
(define-data-var next-proposal-id uint u1)
(define-data-var platform-fee uint u50) ;; Platform fee in microSTX
(define-data-var min-proposal-deposit uint u1000000) ;; 1 STX minimum deposit

;; Data Maps
(define-map business-proposals
  { proposal-id: uint }
  {
    business-name: (string-ascii 100),
    description: (string-ascii 1000),
    industry: (string-ascii 50),
    funding-requested: uint,
    proposed-by: principal,
    submitted-at: uint,
    evaluation-deadline: uint,
    total-evaluations: uint,
    average-score: uint,
    risk-level: (string-ascii 20),
    status: (string-ascii 20),
    deposit-amount: uint
  }
)

(define-map community-evaluators
  { evaluator: principal }
  {
    reputation-score: uint,
    total-evaluations: uint,
    correct-predictions: uint,
    registered-at: uint,
    is-active: bool,
    expertise-areas: (list 5 (string-ascii 30))
  }
)

(define-map proposal-evaluations
  { proposal-id: uint, evaluator: principal }
  {
    market-knowledge-score: uint,
    financial-viability-score: uint,
    management-team-score: uint,
    competitive-advantage-score: uint,
    overall-score: uint,
    risk-assessment: (string-ascii 20),
    detailed-feedback: (string-ascii 500),
    evaluated-at: uint,
    confidence-level: uint
  }
)

(define-map evaluation-criteria
  { criteria-name: (string-ascii 50) }
  {
    weight: uint,
    description: (string-ascii 200),
    is-active: bool
  }
)

(define-map proposal-votes
  { proposal-id: uint }
  {
    approve-votes: uint,
    reject-votes: uint,
    total-votes: uint,
    voting-deadline: uint,
    final-decision: (string-ascii 20)
  }
)

(define-map evaluator-votes
  { proposal-id: uint, evaluator: principal }
  {
    vote: (string-ascii 10),
    voted-at: uint,
    vote-weight: uint
  }
)

;; Read-only Functions
(define-read-only (get-proposal-info (proposal-id uint))
  (map-get? business-proposals { proposal-id: proposal-id })
)

(define-read-only (get-evaluator-info (evaluator principal))
  (map-get? community-evaluators { evaluator: evaluator })
)

(define-read-only (get-evaluation (proposal-id uint) (evaluator principal))
  (map-get? proposal-evaluations { proposal-id: proposal-id, evaluator: evaluator })
)

(define-read-only (get-proposal-votes-info (proposal-id uint))
  (map-get? proposal-votes { proposal-id: proposal-id })
)

(define-read-only (get-evaluator-vote (proposal-id uint) (evaluator principal))
  (map-get? evaluator-votes { proposal-id: proposal-id, evaluator: evaluator })
)

(define-read-only (is-qualified-evaluator (evaluator principal))
  (match (get-evaluator-info evaluator)
    evaluator-data (and (get is-active evaluator-data)
                       (>= (get reputation-score evaluator-data) MIN-EVALUATOR-REPUTATION))
    false
  )
)

(define-read-only (calculate-proposal-score (proposal-id uint))
  (match (get-proposal-info proposal-id)
    proposal-data (if (>= (get total-evaluations proposal-data) MIN-EVALUATIONS)
                    (ok (get average-score proposal-data))
                    (err ERR-INSUFFICIENT-EVALUATIONS))
    (err ERR-PROPOSAL-NOT-FOUND)
  )
)

(define-read-only (get-total-proposals)
  (- (var-get next-proposal-id) u1)
)

(define-read-only (is-evaluation-period-active (proposal-id uint))
  (match (get-proposal-info proposal-id)
    proposal-data (< stacks-block-height (get evaluation-deadline proposal-data))
    false
  )
)

;; Public Functions
(define-public (register-as-evaluator (expertise-areas (list 5 (string-ascii 30))))
  (begin
    (map-set community-evaluators
      { evaluator: tx-sender }
      {
        reputation-score: u100,
        total-evaluations: u0,
        correct-predictions: u0,
        registered-at: stacks-block-height,
        is-active: true,
        expertise-areas: expertise-areas
      }
    )
    (ok true)
  )
)

(define-public (submit-business-proposal 
               (business-name (string-ascii 100))
               (description (string-ascii 1000))
               (industry (string-ascii 50))
               (funding-requested uint)
               (deposit-amount uint))
  (let
    (
      (proposal-id (var-get next-proposal-id))
      (evaluation-deadline (+ stacks-block-height EVALUATION-PERIOD))
    )
    (asserts! (> (len business-name) u0) ERR-INVALID-PROPOSAL)
    (asserts! (> (len description) u10) ERR-INVALID-PROPOSAL)
    (asserts! (> funding-requested u0) ERR-INVALID-PROPOSAL)
    (asserts! (>= deposit-amount (var-get min-proposal-deposit)) ERR-INVALID-PROPOSAL)
    
    ;; Store the proposal
    (map-set business-proposals
      { proposal-id: proposal-id }
      {
        business-name: business-name,
        description: description,
        industry: industry,
        funding-requested: funding-requested,
        proposed-by: tx-sender,
        submitted-at: stacks-block-height,
        evaluation-deadline: evaluation-deadline,
        total-evaluations: u0,
        average-score: u0,
        risk-level: "pending",
        status: "under-evaluation",
        deposit-amount: deposit-amount
      }
    )
    
    ;; Initialize voting structure
    (map-set proposal-votes
      { proposal-id: proposal-id }
      {
        approve-votes: u0,
        reject-votes: u0,
        total-votes: u0,
        voting-deadline: (+ evaluation-deadline u144), ;; Additional 1 day for voting
        final-decision: "pending"
      }
    )
    
    (var-set next-proposal-id (+ proposal-id u1))
    (ok proposal-id)
  )
)

(define-public (evaluate-proposal (proposal-id uint)
                                 (market-knowledge-score uint)
                                 (financial-viability-score uint)
                                 (management-team-score uint)
                                 (competitive-advantage-score uint)
                                 (risk-assessment (string-ascii 20))
                                 (detailed-feedback (string-ascii 500))
                                 (confidence-level uint))
  (let
    (
      (overall-score (/ (+ market-knowledge-score financial-viability-score 
                          management-team-score competitive-advantage-score) u4))
    )
    (asserts! (is-qualified-evaluator tx-sender) ERR-EVALUATOR-NOT-QUALIFIED)
    (asserts! (<= market-knowledge-score MAX-SCORE) ERR-INVALID-SCORE)
    (asserts! (<= financial-viability-score MAX-SCORE) ERR-INVALID-SCORE)
    (asserts! (<= management-team-score MAX-SCORE) ERR-INVALID-SCORE)
    (asserts! (<= competitive-advantage-score MAX-SCORE) ERR-INVALID-SCORE)
    (asserts! (<= confidence-level MAX-SCORE) ERR-INVALID-SCORE)
    (asserts! (is-evaluation-period-active proposal-id) ERR-EVALUATION-PERIOD-ENDED)
    (asserts! (is-none (get-evaluation proposal-id tx-sender)) ERR-ALREADY-EVALUATED)
    (asserts! (is-some (get-proposal-info proposal-id)) ERR-PROPOSAL-NOT-FOUND)
    
    ;; Store the evaluation
    (map-set proposal-evaluations
      { proposal-id: proposal-id, evaluator: tx-sender }
      {
        market-knowledge-score: market-knowledge-score,
        financial-viability-score: financial-viability-score,
        management-team-score: management-team-score,
        competitive-advantage-score: competitive-advantage-score,
        overall-score: overall-score,
        risk-assessment: risk-assessment,
        detailed-feedback: detailed-feedback,
        evaluated-at: stacks-block-height,
        confidence-level: confidence-level
      }
    )
    
    ;; Update proposal statistics
    (match (get-proposal-info proposal-id)
      proposal-data (let
                      (
                        (new-total-evaluations (+ (get total-evaluations proposal-data) u1))
                        (current-total-score (* (get average-score proposal-data) (get total-evaluations proposal-data)))
                        (new-average-score (/ (+ current-total-score overall-score) new-total-evaluations))
                        (risk-level (if (< new-average-score u40) "high"
                                      (if (< new-average-score u70) "medium" "low")))
                      )
                      (map-set business-proposals
                        { proposal-id: proposal-id }
                        (merge proposal-data
                          {
                            total-evaluations: new-total-evaluations,
                            average-score: new-average-score,
                            risk-level: risk-level
                          }
                        )
                      ))
      false
    )
    
    ;; Update evaluator statistics
    (match (get-evaluator-info tx-sender)
      evaluator-data (map-set community-evaluators
                       { evaluator: tx-sender }
                       (merge evaluator-data 
                         { total-evaluations: (+ (get total-evaluations evaluator-data) u1) }
                       ))
      false
    )
    
    (ok true)
  )
)

(define-public (vote-on-proposal (proposal-id uint) (vote (string-ascii 10)))
  (let
    (
      (evaluator-data (unwrap! (get-evaluator-info tx-sender) ERR-EVALUATOR-NOT-QUALIFIED))
      (vote-weight (get reputation-score evaluator-data))
    )
    (asserts! (is-qualified-evaluator tx-sender) ERR-EVALUATOR-NOT-QUALIFIED)
    (asserts! (or (is-eq vote "approve") (is-eq vote "reject")) ERR-INVALID-PROPOSAL)
    (asserts! (is-some (get-proposal-info proposal-id)) ERR-PROPOSAL-NOT-FOUND)
    (asserts! (is-none (get-evaluator-vote proposal-id tx-sender)) ERR-ALREADY-EVALUATED)
    (asserts! (is-some (get-evaluation proposal-id tx-sender)) ERR-EVALUATOR-NOT-QUALIFIED)
    
    ;; Record the vote
    (map-set evaluator-votes
      { proposal-id: proposal-id, evaluator: tx-sender }
      {
        vote: vote,
        voted-at: stacks-block-height,
        vote-weight: vote-weight
      }
    )
    
    ;; Update vote totals
    (match (get-proposal-votes-info proposal-id)
      vote-data (let
                  (
                    (new-approve (if (is-eq vote "approve") (+ (get approve-votes vote-data) vote-weight) (get approve-votes vote-data)))
                    (new-reject (if (is-eq vote "reject") (+ (get reject-votes vote-data) vote-weight) (get reject-votes vote-data)))
                    (new-total (+ (get total-votes vote-data) vote-weight))
                  )
                  (map-set proposal-votes
                    { proposal-id: proposal-id }
                    (merge vote-data
                      {
                        approve-votes: new-approve,
                        reject-votes: new-reject,
                        total-votes: new-total
                      }
                    )
                  ))
      false
    )
    
    (ok true)
  )
)

(define-public (finalize-proposal-decision (proposal-id uint))
  (let
    (
      (vote-data (unwrap! (get-proposal-votes-info proposal-id) ERR-PROPOSAL-NOT-FOUND))
      (proposal-data (unwrap! (get-proposal-info proposal-id) ERR-PROPOSAL-NOT-FOUND))
    )
    (asserts! (>= stacks-block-height (get voting-deadline vote-data)) ERR-EVALUATION-PERIOD-ENDED)
    (asserts! (is-eq (get final-decision vote-data) "pending") ERR-PROPOSAL-ALREADY-DECIDED)
    (asserts! (>= (get total-evaluations proposal-data) MIN-EVALUATIONS) ERR-INSUFFICIENT-EVALUATIONS)
    
    (let
      (
        (final-decision (if (> (get approve-votes vote-data) (get reject-votes vote-data)) "approved" "rejected"))
        (new-status (if (is-eq final-decision "approved") "approved" "rejected"))
      )
      ;; Update proposal status
      (map-set business-proposals
        { proposal-id: proposal-id }
        (merge proposal-data { status: new-status })
      )
      
      ;; Update vote decision
      (map-set proposal-votes
        { proposal-id: proposal-id }
        (merge vote-data { final-decision: final-decision })
      )
      
      (ok final-decision)
    )
  )
)

(define-public (update-evaluator-reputation (evaluator principal) (reputation-change int))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (match (get-evaluator-info evaluator)
      evaluator-data (let
                       (
                         (current-reputation (get reputation-score evaluator-data))
                         (new-reputation (if (< reputation-change 0)
                                           (if (> (to-uint (- 0 reputation-change)) current-reputation)
                                             u0
                                             (- current-reputation (to-uint (- 0 reputation-change))))
                                           (+ current-reputation (to-uint reputation-change))))
                       )
                       (map-set community-evaluators
                         { evaluator: evaluator }
                         (merge evaluator-data { reputation-score: new-reputation })
                       )
                       (ok new-reputation))
      ERR-PROPOSAL-NOT-FOUND
    )
  )
)

;; Set platform parameters (only contract owner)
(define-public (set-platform-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (var-set platform-fee new-fee)
    (ok true)
  )
)

(define-public (set-min-proposal-deposit (new-deposit uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (var-set min-proposal-deposit new-deposit)
    (ok true)
  )
)
