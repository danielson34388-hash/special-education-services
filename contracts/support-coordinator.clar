;; Special Education Support Coordination Platform
;; Manages evaluation coordination, IEP management, therapy scheduling, and progress monitoring

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-student-not-found (err u101))
(define-constant err-unauthorized-access (err u102))
(define-constant err-evaluation-not-found (err u103))
(define-constant err-iep-not-found (err u104))
(define-constant err-therapy-not-found (err u105))
(define-constant err-invalid-status (err u106))

;; Data Variables
(define-data-var student-counter uint u0)
(define-data-var evaluation-counter uint u0)
(define-data-var iep-counter uint u0)
(define-data-var therapy-counter uint u0)

;; Data Maps
(define-map students
    { student-id: uint }
    {
        name: (string-ascii 100),
        guardian: principal,
        date-of-birth: uint,
        grade-level: uint,
        disability-category: (string-ascii 50),
        enrollment-date: uint,
        current-status: (string-ascii 20),
        case-manager: principal
    }
)

(define-map evaluations
    { evaluation-id: uint }
    {
        student-id: uint,
        evaluation-type: (string-ascii 50),
        evaluator: principal,
        scheduled-date: uint,
        completion-date: uint,
        status: (string-ascii 20),
        results-summary: (string-ascii 300),
        recommendations: uint,
        next-evaluation-due: uint
    }
)

(define-map iep-plans
    { iep-id: uint }
    {
        student-id: uint,
        plan-year: uint,
        goals-count: uint,
        services-hours: uint,
        placement-setting: (string-ascii 50),
        created-date: uint,
        annual-review-date: uint,
        status: (string-ascii 20),
        team-lead: principal
    }
)

(define-map therapy-sessions
    { therapy-id: uint }
    {
        student-id: uint,
        therapy-type: (string-ascii 30),
        therapist: principal,
        scheduled-date: uint,
        session-duration: uint,
        status: (string-ascii 20),
        progress-notes: (string-ascii 200),
        attendance-status: (string-ascii 20)
    }
)

(define-map progress-monitoring
    { student-id: uint, goal-id: uint }
    {
        goal-description: (string-ascii 200),
        baseline-score: uint,
        current-score: uint,
        target-score: uint,
        measurement-date: uint,
        progress-rate: uint,
        mastery-status: (string-ascii 20)
    }
)

(define-map service-providers
    { provider: principal }
    {
        name: (string-ascii 100),
        specialty: (string-ascii 50),
        certification: (string-ascii 100),
        active-caseload: uint,
        max-caseload: uint
    }
)

;; Public Functions
(define-public (register-student (name (string-ascii 100)) (guardian principal) 
                                (date-of-birth uint) (grade-level uint) (disability-category (string-ascii 50)))
    (let
        (
            (student-id (+ (var-get student-counter) u1))
        )
        (map-set students
            { student-id: student-id }
            {
                name: name,
                guardian: guardian,
                date-of-birth: date-of-birth,
                grade-level: grade-level,
                disability-category: disability-category,
                enrollment-date: stacks-block-height,
                current-status: "enrolled",
                case-manager: tx-sender
            }
        )
        
        (var-set student-counter student-id)
        (ok student-id)
    )
)

(define-public (schedule-evaluation (student-id uint) (evaluation-type (string-ascii 50)) 
                                   (evaluator principal) (scheduled-date uint))
    (let
        (
            (student (unwrap! (map-get? students { student-id: student-id }) err-student-not-found))
            (evaluation-id (+ (var-get evaluation-counter) u1))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        (map-set evaluations
            { evaluation-id: evaluation-id }
            {
                student-id: student-id,
                evaluation-type: evaluation-type,
                evaluator: evaluator,
                scheduled-date: scheduled-date,
                completion-date: u0,
                status: "scheduled",
                results-summary: "",
                recommendations: u0,
                next-evaluation-due: (+ scheduled-date u26280) ;; ~6 months
            }
        )
        
        (var-set evaluation-counter evaluation-id)
        (ok evaluation-id)
    )
)

(define-public (complete-evaluation (evaluation-id uint) (results-summary (string-ascii 300)) (recommendations uint))
    (let
        (
            (evaluation (unwrap! (map-get? evaluations { evaluation-id: evaluation-id }) err-evaluation-not-found))
        )
        (asserts! (is-eq (get evaluator evaluation) tx-sender) err-unauthorized-access)
        
        (map-set evaluations
            { evaluation-id: evaluation-id }
            (merge evaluation {
                completion-date: stacks-block-height,
                status: "completed",
                results-summary: results-summary,
                recommendations: recommendations
            })
        )
        
        (ok true)
    )
)

(define-public (create-iep (student-id uint) (goals-count uint) (services-hours uint) 
                          (placement-setting (string-ascii 50)))
    (let
        (
            (student (unwrap! (map-get? students { student-id: student-id }) err-student-not-found))
            (iep-id (+ (var-get iep-counter) u1))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        (map-set iep-plans
            { iep-id: iep-id }
            {
                student-id: student-id,
                plan-year: stacks-block-height,
                goals-count: goals-count,
                services-hours: services-hours,
                placement-setting: placement-setting,
                created-date: stacks-block-height,
                annual-review-date: (+ stacks-block-height u52560), ;; ~1 year
                status: "active",
                team-lead: tx-sender
            }
        )
        
        (var-set iep-counter iep-id)
        (ok iep-id)
    )
)

(define-public (schedule-therapy (student-id uint) (therapy-type (string-ascii 30)) 
                                (therapist principal) (scheduled-date uint) (duration uint))
    (let
        (
            (student (unwrap! (map-get? students { student-id: student-id }) err-student-not-found))
            (therapy-id (+ (var-get therapy-counter) u1))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        (map-set therapy-sessions
            { therapy-id: therapy-id }
            {
                student-id: student-id,
                therapy-type: therapy-type,
                therapist: therapist,
                scheduled-date: scheduled-date,
                session-duration: duration,
                status: "scheduled",
                progress-notes: "",
                attendance-status: "pending"
            }
        )
        
        (var-set therapy-counter therapy-id)
        (ok therapy-id)
    )
)

(define-public (update-therapy-progress (therapy-id uint) (progress-notes (string-ascii 200)) 
                                       (attendance-status (string-ascii 20)))
    (let
        (
            (therapy (unwrap! (map-get? therapy-sessions { therapy-id: therapy-id }) err-therapy-not-found))
        )
        (asserts! (is-eq (get therapist therapy) tx-sender) err-unauthorized-access)
        
        (map-set therapy-sessions
            { therapy-id: therapy-id }
            (merge therapy {
                status: "completed",
                progress-notes: progress-notes,
                attendance-status: attendance-status
            })
        )
        
        (ok true)
    )
)

(define-public (monitor-progress (student-id uint) (goal-id uint) (goal-description (string-ascii 200)) 
                                (baseline-score uint) (current-score uint) (target-score uint))
    (let
        (
            (student (unwrap! (map-get? students { student-id: student-id }) err-student-not-found))
            (progress-rate (if (> current-score baseline-score)
                             (/ (* (- current-score baseline-score) u100) (- target-score baseline-score))
                             u0))
            (mastery-status (if (>= current-score target-score) "mastered" "in-progress"))
        )
        (asserts! (is-eq (get case-manager student) tx-sender) err-unauthorized-access)
        
        (map-set progress-monitoring
            { student-id: student-id, goal-id: goal-id }
            {
                goal-description: goal-description,
                baseline-score: baseline-score,
                current-score: current-score,
                target-score: target-score,
                measurement-date: stacks-block-height,
                progress-rate: progress-rate,
                mastery-status: mastery-status
            }
        )
        
        (ok progress-rate)
    )
)

(define-public (register-service-provider (name (string-ascii 100)) (specialty (string-ascii 50)) 
                                         (certification (string-ascii 100)) (max-caseload uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        (map-set service-providers
            { provider: tx-sender }
            {
                name: name,
                specialty: specialty,
                certification: certification,
                active-caseload: u0,
                max-caseload: max-caseload
            }
        )
        
        (ok true)
    )
)

;; Read-only Functions
(define-read-only (get-student (student-id uint))
    (map-get? students { student-id: student-id })
)

(define-read-only (get-evaluation (evaluation-id uint))
    (map-get? evaluations { evaluation-id: evaluation-id })
)

(define-read-only (get-iep (iep-id uint))
    (map-get? iep-plans { iep-id: iep-id })
)

(define-read-only (get-therapy-session (therapy-id uint))
    (map-get? therapy-sessions { therapy-id: therapy-id })
)

(define-read-only (get-progress-data (student-id uint) (goal-id uint))
    (map-get? progress-monitoring { student-id: student-id, goal-id: goal-id })
)

(define-read-only (get-service-provider (provider principal))
    (map-get? service-providers { provider: provider })
)

(define-read-only (get-student-counter)
    (var-get student-counter)
)
