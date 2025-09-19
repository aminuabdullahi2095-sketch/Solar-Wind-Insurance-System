;; Renewable Claims Processor Smart Contract
;; Automated claim processing for underperformance due to weather conditions or equipment failures
;; Handles insurance policies, claims evaluation, and automated payouts

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u300))
(define-constant ERR-INVALID-DATA (err u301))
(define-constant ERR-POLICY-NOT-FOUND (err u302))
(define-constant ERR-CLAIM-NOT-FOUND (err u303))
(define-constant ERR-INSUFFICIENT-FUNDS (err u304))
(define-constant ERR-CLAIM-ALREADY-PROCESSED (err u305))
(define-constant ERR-POLICY-EXPIRED (err u306))
(define-constant ERR-INVALID-CLAIM (err u307))
(define-constant ERR-THRESHOLD-NOT-MET (err u308))

;; Data Variables
(define-data-var next-policy-id uint u1)
(define-data-var next-claim-id uint u1)
(define-data-var platform-fee-rate uint u250) ;; 2.5% in basis points
(define-data-var min-claim-amount uint u100000000) ;; 100 STX minimum
(define-data-var max-payout-per-claim uint u10000000000000) ;; 10,000 STX maximum

;; Data Maps
(define-map insurance-policies
    { policy-id: uint }
    {
        policy-holder: principal,
        installation-id: uint,
        weather-station-id: uint,
        policy-type: (string-ascii 30), ;; "weather-performance", "equipment-failure", "combined"
        coverage-amount: uint, ;; in microSTX
        premium-paid: uint, ;; in microSTX
        deductible: uint, ;; in microSTX
        start-date: uint,
        end-date: uint,
        active: bool,
        claims-count: uint,
        total-payouts: uint
    }
)

(define-map policy-terms
    { policy-id: uint }
    {
        performance-threshold: uint, ;; percentage * 100 (e.g., 7000 = 70%)
        weather-threshold-days: uint, ;; consecutive days of poor weather
        min-weather-impact: uint, ;; minimum weather severity for claims
        coverage-percentage: uint, ;; percentage of losses covered * 100
        waiting-period: uint, ;; blocks to wait before claim processing
        max-claims-per-period: uint, ;; maximum claims per policy period
        equipment-age-limit: uint ;; maximum equipment age in years
    }
)

(define-map insurance-claims
    { claim-id: uint }
    {
        policy-id: uint,
        claimant: principal,
        claim-type: (string-ascii 30), ;; "weather-underperformance", "equipment-failure", "extreme-weather"
        claim-amount: uint, ;; in microSTX
        evidence-hash: (string-ascii 64), ;; hash of supporting documents
        filing-date: uint,
        evaluation-date: (optional uint),
        payout-date: (optional uint),
        status: (string-ascii 20), ;; "filed", "evaluating", "approved", "rejected", "paid"
        evaluation-result: (optional bool),
        payout-amount: uint,
        evaluator: (optional principal)
    }
)

(define-map claim-evidence
    { claim-id: uint }
    {
        weather-data-period: { start: uint, end: uint },
        performance-data-period: { start: uint, end: uint },
        actual-output: uint, ;; kWh * 1000
        expected-output: uint, ;; kWh * 1000
        weather-impact-score: uint, ;; 0-100 scale
        equipment-failure-evidence: (optional (string-ascii 200)),
        maintenance-records: (list 10 uint), ;; maintenance record IDs
        third-party-assessment: (optional (string-ascii 100))
    }
)

(define-map authorized-evaluators principal bool)
(define-map policy-reserves { policy-id: uint } uint) ;; STX reserved for payouts

;; Authorization Functions
(define-public (add-authorized-evaluator (evaluator principal))
    (begin
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
        (ok (map-set authorized-evaluators evaluator true))
    )
)

(define-public (remove-authorized-evaluator (evaluator principal))
    (begin
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
        (ok (map-delete authorized-evaluators evaluator))
    )
)

(define-read-only (is-authorized-evaluator (evaluator principal))
    (default-to false (map-get? authorized-evaluators evaluator))
)

;; Policy Management
(define-public (create-insurance-policy
    (installation-id uint)
    (weather-station-id uint)
    (policy-type (string-ascii 30))
    (coverage-amount uint)
    (policy-duration uint) ;; in blocks
    (performance-threshold uint)
    (weather-threshold-days uint)
    (coverage-percentage uint)
)
    (let (
        (policy-id (var-get next-policy-id))
        (premium (/ (* coverage-amount u500) u10000)) ;; 5% premium rate
        (policy-fee (/ (* premium (var-get platform-fee-rate)) u10000))
        (net-premium (- premium policy-fee))
    )
        (asserts! (> coverage-amount (var-get min-claim-amount)) ERR-INVALID-DATA)
        (asserts! (<= coverage-amount (var-get max-payout-per-claim)) ERR-INVALID-DATA)
        (asserts! (<= performance-threshold u10000) ERR-INVALID-DATA)
        (asserts! (<= coverage-percentage u10000) ERR-INVALID-DATA)
        (asserts! (> policy-duration u1000) ERR-INVALID-DATA) ;; minimum 1000 blocks
        
        ;; Transfer premium from policy holder
        (try! (stx-transfer? premium tx-sender (as-contract tx-sender)))
        
        ;; Create policy
        (map-set insurance-policies
            { policy-id: policy-id }
            {
                policy-holder: tx-sender,
                installation-id: installation-id,
                weather-station-id: weather-station-id,
                policy-type: policy-type,
                coverage-amount: coverage-amount,
                premium-paid: premium,
                deductible: (/ coverage-amount u20), ;; 5% deductible
                start-date: stacks-block-height,
                end-date: (+ stacks-block-height policy-duration),
                active: true,
                claims-count: u0,
                total-payouts: u0
            }
        )
        
        ;; Set policy terms
        (map-set policy-terms
            { policy-id: policy-id }
            {
                performance-threshold: performance-threshold,
                weather-threshold-days: weather-threshold-days,
                min-weather-impact: u30, ;; 30% minimum weather impact
                coverage-percentage: coverage-percentage,
                waiting-period: u144, ;; ~24 hours in blocks
                max-claims-per-period: u4, ;; max 4 claims per policy
                equipment-age-limit: u10 ;; 10 years max equipment age
            }
        )
        
        ;; Reserve funds for potential payouts
        (map-set policy-reserves { policy-id: policy-id } net-premium)
        
        (var-set next-policy-id (+ policy-id u1))
        (ok policy-id)
    )
)

(define-public (cancel-policy (policy-id uint))
    (let (
        (policy (unwrap! (map-get? insurance-policies { policy-id: policy-id }) ERR-POLICY-NOT-FOUND))
        (reserved-amount (default-to u0 (map-get? policy-reserves { policy-id: policy-id })))
    )
        (asserts! (is-eq tx-sender (get policy-holder policy)) ERR-UNAUTHORIZED)
        (asserts! (get active policy) ERR-INVALID-DATA)
        
        ;; Calculate refund (prorated)
        (let (
            (remaining-blocks (- (get end-date policy) stacks-block-height))
            (total-blocks (- (get end-date policy) (get start-date policy)))
            (refund-amount (/ (* reserved-amount remaining-blocks) total-blocks))
        )
            ;; Deactivate policy
            (map-set insurance-policies
                { policy-id: policy-id }
                (merge policy { active: false })
            )
            
            ;; Refund unused premium
            (and (> refund-amount u0)
                 (try! (as-contract (stx-transfer? refund-amount tx-sender (get policy-holder policy)))))
            
            ;; Clear reserves
            (map-delete policy-reserves { policy-id: policy-id })
            (ok refund-amount)
        )
    )
)

;; Claims Filing and Processing
(define-public (file-claim
    (policy-id uint)
    (claim-type (string-ascii 30))
    (claim-amount uint)
    (evidence-hash (string-ascii 64))
    (weather-period-start uint)
    (weather-period-end uint)
    (actual-output uint)
    (expected-output uint)
)
    (let (
        (policy (unwrap! (map-get? insurance-policies { policy-id: policy-id }) ERR-POLICY-NOT-FOUND))
        (terms (unwrap! (map-get? policy-terms { policy-id: policy-id }) ERR-INVALID-DATA))
        (claim-id (var-get next-claim-id))
    )
        (asserts! (is-eq tx-sender (get policy-holder policy)) ERR-UNAUTHORIZED)
        (asserts! (get active policy) ERR-POLICY-EXPIRED)
        (asserts! (< stacks-block-height (get end-date policy)) ERR-POLICY-EXPIRED)
        (asserts! (< (get claims-count policy) (get max-claims-per-period terms)) ERR-INVALID-CLAIM)
        (asserts! (> claim-amount (get deductible policy)) ERR-INVALID-CLAIM)
        (asserts! (<= claim-amount (get coverage-amount policy)) ERR-INVALID-CLAIM)
        
        ;; Create claim
        (map-set insurance-claims
            { claim-id: claim-id }
            {
                policy-id: policy-id,
                claimant: tx-sender,
                claim-type: claim-type,
                claim-amount: claim-amount,
                evidence-hash: evidence-hash,
                filing-date: stacks-block-height,
                evaluation-date: none,
                payout-date: none,
                status: "filed",
                evaluation-result: none,
                payout-amount: u0,
                evaluator: none
            }
        )
        
        ;; Store evidence
        (map-set claim-evidence
            { claim-id: claim-id }
            {
                weather-data-period: { start: weather-period-start, end: weather-period-end },
                performance-data-period: { start: weather-period-start, end: weather-period-end },
                actual-output: actual-output,
                expected-output: expected-output,
                weather-impact-score: u0, ;; To be calculated by evaluator
                equipment-failure-evidence: none,
                maintenance-records: (list),
                third-party-assessment: none
            }
        )
        
        ;; Update policy claims count
        (map-set insurance-policies
            { policy-id: policy-id }
            (merge policy { claims-count: (+ (get claims-count policy) u1) })
        )
        
        (var-set next-claim-id (+ claim-id u1))
        (ok claim-id)
    )
)

(define-public (evaluate-claim
    (claim-id uint)
    (approved bool)
    (weather-impact-score uint)
    (payout-amount uint)
)
    (let (
        (claim (unwrap! (map-get? insurance-claims { claim-id: claim-id }) ERR-CLAIM-NOT-FOUND))
        (policy (unwrap! (map-get? insurance-policies { policy-id: (get policy-id claim) }) ERR-POLICY-NOT-FOUND))
        (terms (unwrap! (map-get? policy-terms { policy-id: (get policy-id claim) }) ERR-INVALID-DATA))
        (evidence (unwrap! (map-get? claim-evidence { claim-id: claim-id }) ERR-INVALID-DATA))
    )
        (asserts! (is-authorized-evaluator tx-sender) ERR-UNAUTHORIZED)
        (asserts! (is-eq (get status claim) "filed") ERR-CLAIM-ALREADY-PROCESSED)
        (asserts! (>= stacks-block-height (+ (get filing-date claim) (get waiting-period terms))) ERR-INVALID-CLAIM)
        
        ;; Validate claim criteria
        (asserts! (or (not approved) (<= payout-amount (get claim-amount claim))) ERR-INVALID-DATA)
        (asserts! (or (not approved) (>= weather-impact-score (get min-weather-impact terms))) ERR-THRESHOLD-NOT-MET)
        
        ;; Calculate performance shortfall
        (let (
            (performance-ratio (if (> (get expected-output evidence) u0)
                (/ (* (get actual-output evidence) u10000) (get expected-output evidence))
                u0
            ))
            (meets-threshold (< performance-ratio (get performance-threshold terms)))
        )
            (asserts! (or (not approved) meets-threshold) ERR-THRESHOLD-NOT-MET)
            
            ;; Update claim status
            (map-set insurance-claims
                { claim-id: claim-id }
                (merge claim {
                    status: (if approved "approved" "rejected"),
                    evaluation-date: (some stacks-block-height),
                    evaluation-result: (some approved),
                    payout-amount: (if approved payout-amount u0),
                    evaluator: (some tx-sender)
                })
            )
            
            ;; Update evidence with weather impact score
            (map-set claim-evidence
                { claim-id: claim-id }
                (merge evidence { weather-impact-score: weather-impact-score })
            )
            
            (ok approved)
        )
    )
)

(define-public (process-payout (claim-id uint))
    (let (
        (claim (unwrap! (map-get? insurance-claims { claim-id: claim-id }) ERR-CLAIM-NOT-FOUND))
        (policy (unwrap! (map-get? insurance-policies { policy-id: (get policy-id claim) }) ERR-POLICY-NOT-FOUND))
        (reserved-amount (default-to u0 (map-get? policy-reserves { policy-id: (get policy-id claim) })))
    )
        (asserts! (is-eq (get status claim) "approved") ERR-INVALID-CLAIM)
        (asserts! (is-some (get evaluation-result claim)) ERR-INVALID-CLAIM)
        (asserts! (unwrap-panic (get evaluation-result claim)) ERR-INVALID-CLAIM)
        (asserts! (>= reserved-amount (get payout-amount claim)) ERR-INSUFFICIENT-FUNDS)
        
        ;; Process payout
        (try! (as-contract (stx-transfer? (get payout-amount claim) tx-sender (get claimant claim))))
        
        ;; Update claim status
        (map-set insurance-claims
            { claim-id: claim-id }
            (merge claim {
                status: "paid",
                payout-date: (some stacks-block-height)
            })
        )
        
        ;; Update policy total payouts
        (map-set insurance-policies
            { policy-id: (get policy-id claim) }
            (merge policy { total-payouts: (+ (get total-payouts policy) (get payout-amount claim)) })
        )
        
        ;; Update reserves
        (map-set policy-reserves 
            { policy-id: (get policy-id claim) } 
            (- reserved-amount (get payout-amount claim))
        )
        
        (ok (get payout-amount claim))
    )
)

;; Automated Claim Processing
(define-public (auto-evaluate-weather-claim (claim-id uint))
    (let (
        (claim (unwrap! (map-get? insurance-claims { claim-id: claim-id }) ERR-CLAIM-NOT-FOUND))
        (policy (unwrap! (map-get? insurance-policies { policy-id: (get policy-id claim) }) ERR-POLICY-NOT-FOUND))
        (terms (unwrap! (map-get? policy-terms { policy-id: (get policy-id claim) }) ERR-INVALID-DATA))
        (evidence (unwrap! (map-get? claim-evidence { claim-id: claim-id }) ERR-INVALID-DATA))
    )
        ;; This is a simplified automated evaluation
        (asserts! (is-eq (get claim-type claim) "weather-underperformance") ERR-INVALID-CLAIM)
        (asserts! (is-eq (get status claim) "filed") ERR-CLAIM-ALREADY-PROCESSED)
        
        (let (
            (performance-ratio (if (> (get expected-output evidence) u0)
                (/ (* (get actual-output evidence) u10000) (get expected-output evidence))
                u0
            ))
            (shortfall-percentage (if (< performance-ratio (get performance-threshold terms))
                (- (get performance-threshold terms) performance-ratio)
                u0
            ))
            (payout-amount (if (> shortfall-percentage u0)
                (/ (* (get claim-amount claim) shortfall-percentage) u10000)
                u0
            ))
            (approved (and (> shortfall-percentage u0) (> payout-amount (get deductible policy))))
        )
            ;; Auto-approve if criteria met
            (if approved
                (begin
                    (map-set insurance-claims
                        { claim-id: claim-id }
                        (merge claim {
                            status: "approved",
                            evaluation-date: (some stacks-block-height),
                            evaluation-result: (some true),
                            payout-amount: payout-amount,
                            evaluator: (some (as-contract tx-sender))
                        })
                    )
                    (ok payout-amount)
                )
                (begin
                    (map-set insurance-claims
                        { claim-id: claim-id }
                        (merge claim {
                            status: "rejected",
                            evaluation-date: (some stacks-block-height),
                            evaluation-result: (some false),
                            evaluator: (some (as-contract tx-sender))
                        })
                    )
                    (ok u0)
                )
            )
        )
    )
)

;; Read Functions
(define-read-only (get-policy (policy-id uint))
    (map-get? insurance-policies { policy-id: policy-id })
)

(define-read-only (get-policy-terms (policy-id uint))
    (map-get? policy-terms { policy-id: policy-id })
)

(define-read-only (get-claim (claim-id uint))
    (map-get? insurance-claims { claim-id: claim-id })
)

(define-read-only (get-claim-evidence (claim-id uint))
    (map-get? claim-evidence { claim-id: claim-id })
)

(define-read-only (get-policy-reserves (policy-id uint))
    (map-get? policy-reserves { policy-id: policy-id })
)

(define-read-only (calculate-premium 
    (coverage-amount uint)
    (risk-score uint) ;; 0-100
    (policy-duration uint)
)
    (let (
        (base-rate u500) ;; 5% base rate
        (risk-adjustment (/ (* risk-score u100) u100)) ;; risk multiplier
        (duration-factor (/ policy-duration u8640)) ;; normalize to ~60 days
        (adjusted-rate (+ base-rate risk-adjustment))
    )
        (ok (/ (* (* coverage-amount adjusted-rate) duration-factor) u10000))
    )
)

;; Utility Functions
(define-read-only (get-contract-info)
    {
        next-policy-id: (var-get next-policy-id),
        next-claim-id: (var-get next-claim-id),
        platform-fee-rate: (var-get platform-fee-rate),
        min-claim-amount: (var-get min-claim-amount),
        max-payout-per-claim: (var-get max-payout-per-claim),
        contract-owner: CONTRACT-OWNER
    }
)

;; title: renewable-claims-processor
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

