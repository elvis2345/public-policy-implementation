(define-map policy-initiatives
    { id: uint }
    {
        title: (string-ascii 200),
        description: (string-ascii 500),
        agency: principal,
        priority-level: uint,
        status: (string-ascii 20),
        assigned-consultant: (optional principal)
    }
)

(define-map implementation-plans
    { initiative-id: uint }
    {
        strategy: (string-ascii 400),
        timeline: uint,
        budget: uint,
        stakeholder-requirements: (string-ascii 300),
        success-metrics: (string-ascii 200),
        status: (string-ascii 20)
    }
)

(define-map stakeholder-engagement
    { initiative-id: uint, stakeholder: principal }
    {
        role: (string-ascii 100),
        engagement-level: (string-ascii 20),
        feedback: (string-ascii 300),
        approval-status: bool
    }
)

(define-map outcome-measurements
    { initiative-id: uint, metric-id: uint }
    {
        metric-name: (string-ascii 100),
        target-value: uint,
        actual-value: uint,
        measurement-date: uint,
        verified: bool
    }
)

(define-data-var next-initiative-id uint u1)
(define-data-var next-metric-id uint u1)

(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_INITIATIVE_NOT_FOUND (err u101))
(define-constant ERR_PLAN_EXISTS (err u102))
(define-constant ERR_STAKEHOLDER_EXISTS (err u103))

(define-public (create-policy-initiative (title (string-ascii 200)) (description (string-ascii 500)) (priority-level uint))
    (let ((initiative-id (var-get next-initiative-id)))
        (map-set policy-initiatives
            { id: initiative-id }
            {
                title: title,
                description: description,
                agency: tx-sender,
                priority-level: priority-level,
                status: "planning",
                assigned-consultant: none
            }
        )
        (var-set next-initiative-id (+ initiative-id u1))
        (ok initiative-id)
    )
)

(define-public (assign-implementation-consultant (initiative-id uint) (consultant principal))
    (match (map-get? policy-initiatives { id: initiative-id })
        initiative
            (if (is-eq (get agency initiative) tx-sender)
                (begin
                    (map-set policy-initiatives
                        { id: initiative-id }
                        (merge initiative { assigned-consultant: (some consultant), status: "assigned" })
                    )
                    (ok true)
                )
                ERR_NOT_AUTHORIZED
            )
        ERR_INITIATIVE_NOT_FOUND
    )
)

(define-public (develop-implementation-plan (initiative-id uint) (strategy (string-ascii 400)) (timeline uint) (budget uint) (stakeholder-requirements (string-ascii 300)) (success-metrics (string-ascii 200)))
    (match (map-get? policy-initiatives { id: initiative-id })
        initiative
            (if (or (is-eq (get agency initiative) tx-sender) (is-eq (get assigned-consultant initiative) (some tx-sender)))
                (if (is-none (map-get? implementation-plans { initiative-id: initiative-id }))
                    (begin
                        (map-set implementation-plans
                            { initiative-id: initiative-id }
                            {
                                strategy: strategy,
                                timeline: timeline,
                                budget: budget,
                                stakeholder-requirements: stakeholder-requirements,
                                success-metrics: success-metrics,
                                status: "draft"
                            }
                        )
                        (map-set policy-initiatives
                            { id: initiative-id }
                            (merge initiative { status: "planning" })
                        )
                        (ok true)
                    )
                    ERR_PLAN_EXISTS
                )
                ERR_NOT_AUTHORIZED
            )
        ERR_INITIATIVE_NOT_FOUND
    )
)

(define-public (engage-stakeholder (initiative-id uint) (stakeholder principal) (role (string-ascii 100)) (engagement-level (string-ascii 20)))
    (match (map-get? policy-initiatives { id: initiative-id })
        initiative
            (if (or (is-eq (get agency initiative) tx-sender) (is-eq (get assigned-consultant initiative) (some tx-sender)))
                (if (is-none (map-get? stakeholder-engagement { initiative-id: initiative-id, stakeholder: stakeholder }))
                    (begin
                        (map-set stakeholder-engagement
                            { initiative-id: initiative-id, stakeholder: stakeholder }
                            {
                                role: role,
                                engagement-level: engagement-level,
                                feedback: "",
                                approval-status: false
                            }
                        )
                        (ok true)
                    )
                    ERR_STAKEHOLDER_EXISTS
                )
                ERR_NOT_AUTHORIZED
            )
        ERR_INITIATIVE_NOT_FOUND
    )
)

(define-public (record-stakeholder-feedback (initiative-id uint) (feedback (string-ascii 300)) (approval bool))
    (match (map-get? stakeholder-engagement { initiative-id: initiative-id, stakeholder: tx-sender })
        engagement
            (begin
                (map-set stakeholder-engagement
                    { initiative-id: initiative-id, stakeholder: tx-sender }
                    (merge engagement { feedback: feedback, approval-status: approval })
                )
                (ok true)
            )
        ERR_INITIATIVE_NOT_FOUND
    )
)

(define-public (measure-outcome (initiative-id uint) (metric-name (string-ascii 100)) (target-value uint) (actual-value uint))
    (match (map-get? policy-initiatives { id: initiative-id })
        initiative
            (if (or (is-eq (get agency initiative) tx-sender) (is-eq (get assigned-consultant initiative) (some tx-sender)))
                (let ((metric-id (var-get next-metric-id)))
                    (map-set outcome-measurements
                        { initiative-id: initiative-id, metric-id: metric-id }
                        {
                            metric-name: metric-name,
                            target-value: target-value,
                            actual-value: actual-value,
                            measurement-date: u0,
                            verified: false
                        }
                    )
                    (var-set next-metric-id (+ metric-id u1))
                    (ok metric-id)
                )
                ERR_NOT_AUTHORIZED
            )
        ERR_INITIATIVE_NOT_FOUND
    )
)

(define-read-only (get-policy-initiative (id uint))
    (map-get? policy-initiatives { id: id })
)

(define-read-only (get-implementation-plan (initiative-id uint))
    (map-get? implementation-plans { initiative-id: initiative-id })
)

(define-read-only (get-stakeholder-engagement (initiative-id uint) (stakeholder principal))
    (map-get? stakeholder-engagement { initiative-id: initiative-id, stakeholder: stakeholder })
)

(define-read-only (get-outcome-measurement (initiative-id uint) (metric-id uint))
    (map-get? outcome-measurements { initiative-id: initiative-id, metric-id: metric-id })
)

