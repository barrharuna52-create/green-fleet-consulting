;; Green Fleet Assessment Contract
;; Transportation platform for vehicle assessment and alternative fuel planning

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-data (err u103))
(define-constant err-already-exists (err u104))

;; Data Variables
(define-data-var assessment-counter uint u0)
(define-data-var conversion-counter uint u0)

;; Data Maps
(define-map fleet-assessments
    { assessment-id: uint }
    {
        fleet-owner: principal,
        consultant: principal,
        vehicle-count: uint,
        current-fuel-type: (string-ascii 50),
        total-emissions: uint,
        completed: bool,
        timestamp: uint
    }
)

(define-map fuel-evaluations
    { assessment-id: uint, fuel-type: (string-ascii 50) }
    {
        estimated-cost: uint,
        emission-reduction: uint,
        feasibility-score: uint,
        recommended: bool
    }
)

(define-map conversion-plans
    { plan-id: uint }
    {
        assessment-id: uint,
        target-fuel: (string-ascii 50),
        vehicles-to-convert: uint,
        estimated-timeline: uint,
        total-cost: uint,
        status: (string-ascii 20)
    }
)

(define-map consultant-clients
    { consultant: principal }
    { client-list: (list 15 principal) }
)

;; Assessment Functions
(define-public (create-assessment 
    (fleet-owner principal) 
    (vehicle-count uint) 
    (current-fuel (string-ascii 50)) 
    (emissions uint))
    (let
        (
            (assessment-id (+ (var-get assessment-counter) u1))
            (current-clients (default-to { client-list: (list) }
                (map-get? consultant-clients { consultant: tx-sender })))
        )
        (asserts! (> vehicle-count u0) err-invalid-data)
        (map-set fleet-assessments
            { assessment-id: assessment-id }
            {
                fleet-owner: fleet-owner,
                consultant: tx-sender,
                vehicle-count: vehicle-count,
                current-fuel-type: current-fuel,
                total-emissions: emissions,
                completed: false,
                timestamp: stacks-block-height
            }
        )
        (map-set consultant-clients
            { consultant: tx-sender }
            { client-list: (unwrap-panic (as-max-len? 
                (append (get client-list current-clients) fleet-owner) u15)) }
        )
        (var-set assessment-counter assessment-id)
        (ok assessment-id)
    )
)

(define-public (add-fuel-evaluation
    (assessment-id uint)
    (fuel-type (string-ascii 50))
    (cost uint)
    (emission-reduction uint)
    (feasibility uint)
    (recommended bool))
    (let
        (
            (assessment (unwrap! (map-get? fleet-assessments { assessment-id: assessment-id }) err-not-found))
        )
        (asserts! (is-eq tx-sender (get consultant assessment)) err-unauthorized)
        (asserts! (not (get completed assessment)) err-invalid-data)
        (map-set fuel-evaluations
            { assessment-id: assessment-id, fuel-type: fuel-type }
            {
                estimated-cost: cost,
                emission-reduction: emission-reduction,
                feasibility-score: feasibility,
                recommended: recommended
            }
        )
        (ok true)
    )
)

(define-public (complete-assessment (assessment-id uint))
    (let
        (
            (assessment (unwrap! (map-get? fleet-assessments { assessment-id: assessment-id }) err-not-found))
        )
        (asserts! (is-eq tx-sender (get consultant assessment)) err-unauthorized)
        (map-set fleet-assessments
            { assessment-id: assessment-id }
            (merge assessment { completed: true })
        )
        (ok true)
    )
)

;; Conversion Planning Functions
(define-public (create-conversion-plan
    (assessment-id uint)
    (target-fuel (string-ascii 50))
    (vehicles uint)
    (timeline uint)
    (cost uint))
    (let
        (
            (assessment (unwrap! (map-get? fleet-assessments { assessment-id: assessment-id }) err-not-found))
            (plan-id (+ (var-get conversion-counter) u1))
        )
        (asserts! (is-eq tx-sender (get consultant assessment)) err-unauthorized)
        (asserts! (get completed assessment) err-invalid-data)
        (asserts! (<= vehicles (get vehicle-count assessment)) err-invalid-data)
        (map-set conversion-plans
            { plan-id: plan-id }
            {
                assessment-id: assessment-id,
                target-fuel: target-fuel,
                vehicles-to-convert: vehicles,
                estimated-timeline: timeline,
                total-cost: cost,
                status: "planned"
            }
        )
        (var-set conversion-counter plan-id)
        (ok plan-id)
    )
)

(define-public (update-plan-status (plan-id uint) (new-status (string-ascii 20)))
    (let
        (
            (plan (unwrap! (map-get? conversion-plans { plan-id: plan-id }) err-not-found))
            (assessment (unwrap! (map-get? fleet-assessments 
                { assessment-id: (get assessment-id plan) }) err-not-found))
        )
        (asserts! (or 
            (is-eq tx-sender (get consultant assessment))
            (is-eq tx-sender (get fleet-owner assessment))) err-unauthorized)
        (map-set conversion-plans
            { plan-id: plan-id }
            (merge plan { status: new-status })
        )
        (ok true)
    )
)

;; Read-only Functions
(define-read-only (get-assessment (assessment-id uint))
    (ok (map-get? fleet-assessments { assessment-id: assessment-id }))
)

(define-read-only (get-fuel-evaluation (assessment-id uint) (fuel-type (string-ascii 50)))
    (ok (map-get? fuel-evaluations { assessment-id: assessment-id, fuel-type: fuel-type }))
)

(define-read-only (get-conversion-plan (plan-id uint))
    (ok (map-get? conversion-plans { plan-id: plan-id }))
)

(define-read-only (get-consultant-clients (consultant principal))
    (ok (map-get? consultant-clients { consultant: consultant }))
)

(define-read-only (get-assessment-count)
    (ok (var-get assessment-counter))
)

