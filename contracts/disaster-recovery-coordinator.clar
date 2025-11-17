;; Disaster Recovery Coordinator
;; Platform for coordinating long-term community rebuilding and resilience planning

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_PROJECT_NOT_FOUND (err u101))
(define-constant ERR_INVALID_DATA (err u102))
(define-constant ERR_RESOURCE_NOT_FOUND (err u103))
(define-constant ERR_ALREADY_EXISTS (err u104))
(define-constant ERR_INVALID_STATUS (err u105))

;; Data Variables
(define-data-var total-projects uint u0)
(define-data-var total-volunteers uint u0)
(define-data-var total-resources-allocated uint u0)
(define-data-var next-resource-id uint u1)
(define-data-var next-assessment-id uint u1)

;; Data Maps
(define-map recovery-projects uint {
    title: (string-ascii 100),
    description: (string-ascii 500),
    coordinator: principal,
    project-type: (string-ascii 30),
    target-beneficiaries: uint,
    current-beneficiaries: uint,
    start-date: uint,
    target-completion: uint,
    status: (string-ascii 20),
    priority-level: uint,
    budget-allocated: uint,
    budget-spent: uint
})

(define-map project-volunteers {project-id: uint, volunteer: principal} {
    hours-contributed: uint,
    tasks-completed: uint,
    joined-at: uint
})

(define-map volunteer-registry principal {
    name: (string-ascii 50),
    total-hours: uint,
    projects-joined: uint,
    specialization: (string-ascii 50),
    active: bool
})

(define-map resource-inventory uint {
    resource-type: (string-ascii 50),
    quantity: uint,
    unit: (string-ascii 20),
    allocated-to-project: (optional uint),
    donor: principal,
    added-at: uint,
    status: (string-ascii 20)
})

(define-map needs-assessment uint {
    location: (string-ascii 100),
    assessment-type: (string-ascii 50),
    severity: uint,
    assessed-by: principal,
    assessed-at: uint,
    priority: uint,
    addressed: bool
})

(define-map resilience-initiatives uint {
    title: (string-ascii 100),
    description: (string-ascii 300),
    initiative-type: (string-ascii 50),
    coordinator: principal,
    participants: uint,
    start-date: uint,
    active: bool
})

(define-map project-milestones {project-id: uint, milestone-num: uint} {
    description: (string-ascii 200),
    completed: bool,
    completed-at: (optional uint)
})

;; Read-only functions
(define-read-only (get-project (project-id uint))
    (map-get? recovery-projects project-id)
)

(define-read-only (get-volunteer (volunteer principal))
    (map-get? volunteer-registry volunteer)
)

(define-read-only (get-volunteer-contribution (project-id uint) (volunteer principal))
    (map-get? project-volunteers {project-id: project-id, volunteer: volunteer})
)

(define-read-only (get-resource (resource-id uint))
    (map-get? resource-inventory resource-id)
)

(define-read-only (get-needs-assessment (assessment-id uint))
    (map-get? needs-assessment assessment-id)
)

(define-read-only (get-resilience-initiative (initiative-id uint))
    (map-get? resilience-initiatives initiative-id)
)

(define-read-only (get-total-projects)
    (var-get total-projects)
)

(define-read-only (get-total-volunteers)
    (var-get total-volunteers)
)

(define-read-only (get-milestone (project-id uint) (milestone-num uint))
    (map-get? project-milestones {project-id: project-id, milestone-num: milestone-num})
)

;; Public functions

;; Create recovery project
(define-public (create-recovery-project
    (title (string-ascii 100))
    (description (string-ascii 500))
    (project-type (string-ascii 30))
    (target-beneficiaries uint)
    (target-completion uint)
    (priority-level uint))
    (begin
        (asserts! (> target-beneficiaries u0) ERR_INVALID_DATA)
        (asserts! (<= priority-level u10) ERR_INVALID_DATA)
        (let ((project-id (+ (var-get total-projects) u1)))
            (map-set recovery-projects project-id {
                title: title,
                description: description,
                coordinator: tx-sender,
                project-type: project-type,
                target-beneficiaries: target-beneficiaries,
                current-beneficiaries: u0,
                start-date: stacks-block-height,
                target-completion: target-completion,
                status: "planning",
                priority-level: priority-level,
                budget-allocated: u0,
                budget-spent: u0
            })
            (var-set total-projects project-id)
            (ok project-id)
        )
    )
)

;; Register as volunteer
(define-public (register-volunteer
    (name (string-ascii 50))
    (specialization (string-ascii 50)))
    (begin
        (asserts! (is-none (map-get? volunteer-registry tx-sender)) ERR_ALREADY_EXISTS)
        (map-set volunteer-registry tx-sender {
            name: name,
            total-hours: u0,
            projects-joined: u0,
            specialization: specialization,
            active: true
        })
        (var-set total-volunteers (+ (var-get total-volunteers) u1))
        (ok true)
    )
)

;; Join recovery project
(define-public (join-project (project-id uint))
    (let (
        (project (unwrap! (map-get? recovery-projects project-id) ERR_PROJECT_NOT_FOUND))
        (volunteer-data (unwrap! (map-get? volunteer-registry tx-sender) ERR_UNAUTHORIZED))
        (existing-contribution (map-get? project-volunteers {project-id: project-id, volunteer: tx-sender}))
    )
        (asserts! (is-none existing-contribution) ERR_ALREADY_EXISTS)
        
        (map-set project-volunteers {project-id: project-id, volunteer: tx-sender} {
            hours-contributed: u0,
            tasks-completed: u0,
            joined-at: stacks-block-height
        })
        
        (map-set volunteer-registry tx-sender (merge volunteer-data {
            projects-joined: (+ (get projects-joined volunteer-data) u1)
        }))
        (ok true)
    )
)

;; Log volunteer hours
(define-public (log-volunteer-hours (project-id uint) (hours uint))
    (let (
        (contribution (unwrap! (map-get? project-volunteers {project-id: project-id, volunteer: tx-sender}) ERR_UNAUTHORIZED))
        (volunteer-data (unwrap! (map-get? volunteer-registry tx-sender) ERR_UNAUTHORIZED))
    )
        (map-set project-volunteers {project-id: project-id, volunteer: tx-sender} (merge contribution {
            hours-contributed: (+ (get hours-contributed contribution) hours)
        }))
        
        (map-set volunteer-registry tx-sender (merge volunteer-data {
            total-hours: (+ (get total-hours volunteer-data) hours)
        }))
        (ok true)
    )
)

;; Add resource to inventory
(define-public (add-resource
    (resource-type (string-ascii 50))
    (quantity uint)
    (unit (string-ascii 20)))
    (begin
        (asserts! (> quantity u0) ERR_INVALID_DATA)
        (let ((resource-id (var-get next-resource-id)))
            (map-set resource-inventory resource-id {
                resource-type: resource-type,
                quantity: quantity,
                unit: unit,
                allocated-to-project: none,
                donor: tx-sender,
                added-at: stacks-block-height,
                status: "available"
            })
            (var-set next-resource-id (+ resource-id u1))
            (var-set total-resources-allocated (+ (var-get total-resources-allocated) quantity))
            (ok resource-id)
        )
    )
)

;; Allocate resource to project
(define-public (allocate-resource (resource-id uint) (project-id uint))
    (let (
        (resource (unwrap! (map-get? resource-inventory resource-id) ERR_RESOURCE_NOT_FOUND))
        (project (unwrap! (map-get? recovery-projects project-id) ERR_PROJECT_NOT_FOUND))
    )
        (asserts! (is-eq (get status resource) "available") ERR_INVALID_STATUS)
        
        (map-set resource-inventory resource-id (merge resource {
            allocated-to-project: (some project-id),
            status: "allocated"
        }))
        (ok true)
    )
)

;; Submit needs assessment
(define-public (submit-needs-assessment
    (location (string-ascii 100))
    (assessment-type (string-ascii 50))
    (severity uint)
    (priority uint))
    (begin
        (asserts! (<= severity u10) ERR_INVALID_DATA)
        (asserts! (<= priority u10) ERR_INVALID_DATA)
        (let ((assessment-id (var-get next-assessment-id)))
            (map-set needs-assessment assessment-id {
                location: location,
                assessment-type: assessment-type,
                severity: severity,
                assessed-by: tx-sender,
                assessed-at: stacks-block-height,
                priority: priority,
                addressed: false
            })
            (var-set next-assessment-id (+ assessment-id u1))
            (ok assessment-id)
        )
    )
)

;; Update project status
(define-public (update-project-status (project-id uint) (new-status (string-ascii 20)))
    (let ((project (unwrap! (map-get? recovery-projects project-id) ERR_PROJECT_NOT_FOUND)))
        (asserts! (is-eq tx-sender (get coordinator project)) ERR_UNAUTHORIZED)
        
        (map-set recovery-projects project-id (merge project {
            status: new-status
        }))
        (ok true)
    )
)

;; Update beneficiary count
(define-public (update-beneficiaries (project-id uint) (count uint))
    (let ((project (unwrap! (map-get? recovery-projects project-id) ERR_PROJECT_NOT_FOUND)))
        (asserts! (is-eq tx-sender (get coordinator project)) ERR_UNAUTHORIZED)
        
        (map-set recovery-projects project-id (merge project {
            current-beneficiaries: count
        }))
        (ok true)
    )
)

;; Create resilience initiative
(define-public (create-resilience-initiative
    (title (string-ascii 100))
    (description (string-ascii 300))
    (initiative-type (string-ascii 50)))
    (begin
        (let ((initiative-id (+ (var-get total-projects) u1000)))
            (map-set resilience-initiatives initiative-id {
                title: title,
                description: description,
                initiative-type: initiative-type,
                coordinator: tx-sender,
                participants: u0,
                start-date: stacks-block-height,
                active: true
            })
            (ok initiative-id)
        )
    )
)

;; Add project milestone
(define-public (add-milestone (project-id uint) (milestone-num uint) (description (string-ascii 200)))
    (let ((project (unwrap! (map-get? recovery-projects project-id) ERR_PROJECT_NOT_FOUND)))
        (asserts! (is-eq tx-sender (get coordinator project)) ERR_UNAUTHORIZED)
        
        (map-set project-milestones {project-id: project-id, milestone-num: milestone-num} {
            description: description,
            completed: false,
            completed-at: none
        })
        (ok true)
    )
)

;; Complete milestone
(define-public (complete-milestone (project-id uint) (milestone-num uint))
    (let (
        (project (unwrap! (map-get? recovery-projects project-id) ERR_PROJECT_NOT_FOUND))
        (milestone (unwrap! (map-get? project-milestones {project-id: project-id, milestone-num: milestone-num}) ERR_INVALID_DATA))
    )
        (asserts! (is-eq tx-sender (get coordinator project)) ERR_UNAUTHORIZED)
        
        (map-set project-milestones {project-id: project-id, milestone-num: milestone-num} (merge milestone {
            completed: true,
            completed-at: (some stacks-block-height)
        }))
        (ok true)
    )
)

