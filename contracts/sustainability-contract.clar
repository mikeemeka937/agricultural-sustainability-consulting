(define-map farm-assessments
    { id: uint }
    {
        farm-name: (string-ascii 200),
        location: (string-ascii 100),
        farmer: principal,
        acreage: uint,
        current-practices: (string-ascii 300),
        sustainability-score: uint,
        status: (string-ascii 20),
        consultant: (optional principal)
    }
)

(define-map conservation-recommendations
    { assessment-id: uint }
    {
        practices: (string-ascii 500),
        implementation-cost: uint,
        expected-benefits: (string-ascii 300),
        timeline: uint,
        priority-level: uint,
        status: (string-ascii 20)
    }
)

(define-map implementation-support
    { assessment-id: uint, support-type: (string-ascii 50) }
    {
        description: (string-ascii 300),
        cost: uint,
        provider: principal,
        completion-status: bool,
        verification-notes: (string-ascii 200)
    }
)

(define-map impact-measurements
    { assessment-id: uint, measurement-id: uint }
    {
        metric-type: (string-ascii 100),
        baseline-value: uint,
        current-value: uint,
        improvement-percentage: uint,
        measurement-date: uint,
        verified: bool
    }
)

(define-data-var next-assessment-id uint u1)
(define-data-var next-measurement-id uint u1)

(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_ASSESSMENT_NOT_FOUND (err u101))
(define-constant ERR_RECOMMENDATION_EXISTS (err u102))
(define-constant ERR_SUPPORT_EXISTS (err u103))

(define-public (register-farm-assessment (farm-name (string-ascii 200)) (location (string-ascii 100)) (acreage uint) (current-practices (string-ascii 300)))
    (let ((assessment-id (var-get next-assessment-id)))
        (map-set farm-assessments
            { id: assessment-id }
            {
                farm-name: farm-name,
                location: location,
                farmer: tx-sender,
                acreage: acreage,
                current-practices: current-practices,
                sustainability-score: u0,
                status: "assessment",
                consultant: none
            }
        )
        (var-set next-assessment-id (+ assessment-id u1))
        (ok assessment-id)
    )
)

(define-public (assign-consultant (assessment-id uint) (consultant principal) (sustainability-score uint))
    (match (map-get? farm-assessments { id: assessment-id })
        assessment
            (if (is-eq (get farmer assessment) tx-sender)
                (begin
                    (map-set farm-assessments
                        { id: assessment-id }
                        (merge assessment { consultant: (some consultant), sustainability-score: sustainability-score, status: "consulting" })
                    )
                    (ok true)
                )
                ERR_NOT_AUTHORIZED
            )
        ERR_ASSESSMENT_NOT_FOUND
    )
)

(define-public (develop-recommendations (assessment-id uint) (practices (string-ascii 500)) (implementation-cost uint) (expected-benefits (string-ascii 300)) (timeline uint) (priority-level uint))
    (match (map-get? farm-assessments { id: assessment-id })
        assessment
            (if (is-eq (get consultant assessment) (some tx-sender))
                (if (is-none (map-get? conservation-recommendations { assessment-id: assessment-id }))
                    (begin
                        (map-set conservation-recommendations
                            { assessment-id: assessment-id }
                            {
                                practices: practices,
                                implementation-cost: implementation-cost,
                                expected-benefits: expected-benefits,
                                timeline: timeline,
                                priority-level: priority-level,
                                status: "draft"
                            }
                        )
                        (map-set farm-assessments
                            { id: assessment-id }
                            (merge assessment { status: "recommendations" })
                        )
                        (ok true)
                    )
                    ERR_RECOMMENDATION_EXISTS
                )
                ERR_NOT_AUTHORIZED
            )
        ERR_ASSESSMENT_NOT_FOUND
    )
)

(define-public (provide-implementation-support (assessment-id uint) (support-type (string-ascii 50)) (description (string-ascii 300)) (cost uint))
    (match (map-get? farm-assessments { id: assessment-id })
        assessment
            (if (or (is-eq (get farmer assessment) tx-sender) (is-eq (get consultant assessment) (some tx-sender)))
                (if (is-none (map-get? implementation-support { assessment-id: assessment-id, support-type: support-type }))
                    (begin
                        (map-set implementation-support
                            { assessment-id: assessment-id, support-type: support-type }
                            {
                                description: description,
                                cost: cost,
                                provider: tx-sender,
                                completion-status: false,
                                verification-notes: ""
                            }
                        )
                        (ok true)
                    )
                    ERR_SUPPORT_EXISTS
                )
                ERR_NOT_AUTHORIZED
            )
        ERR_ASSESSMENT_NOT_FOUND
    )
)

(define-public (record-impact-measurement (assessment-id uint) (metric-type (string-ascii 100)) (baseline-value uint) (current-value uint))
    (match (map-get? farm-assessments { id: assessment-id })
        assessment
            (if (or (is-eq (get farmer assessment) tx-sender) (is-eq (get consultant assessment) (some tx-sender)))
                (let 
                    (
                        (measurement-id (var-get next-measurement-id))
                        (improvement (if (> current-value baseline-value)
                                       (/ (* (- current-value baseline-value) u100) baseline-value)
                                       u0))
                    )
                    (map-set impact-measurements
                        { assessment-id: assessment-id, measurement-id: measurement-id }
                        {
                            metric-type: metric-type,
                            baseline-value: baseline-value,
                            current-value: current-value,
                            improvement-percentage: improvement,
                            measurement-date: u0,
                            verified: false
                        }
                    )
                    (var-set next-measurement-id (+ measurement-id u1))
                    (ok measurement-id)
                )
                ERR_NOT_AUTHORIZED
            )
        ERR_ASSESSMENT_NOT_FOUND
    )
)

(define-read-only (get-farm-assessment (id uint))
    (map-get? farm-assessments { id: id })
)

(define-read-only (get-conservation-recommendations (assessment-id uint))
    (map-get? conservation-recommendations { assessment-id: assessment-id })
)

(define-read-only (get-implementation-support (assessment-id uint) (support-type (string-ascii 50)))
    (map-get? implementation-support { assessment-id: assessment-id, support-type: support-type })
)

(define-read-only (get-impact-measurement (assessment-id uint) (measurement-id uint))
    (map-get? impact-measurements { assessment-id: assessment-id, measurement-id: measurement-id })
)

