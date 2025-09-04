;; title: enrollment-system
;; version: 1.0
;; summary: Preschool enrollment management system for childcare centers
;; description: Handles applications, waiting lists, tuition billing, and milestone tracking

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_CHILD_NOT_FOUND (err u101))
(define-constant ERR_APPLICATION_NOT_FOUND (err u102))
(define-constant ERR_ALREADY_ENROLLED (err u103))
(define-constant ERR_INSUFFICIENT_PAYMENT (err u104))
(define-constant ERR_INVALID_AGE (err u105))
(define-constant ERR_CAPACITY_FULL (err u106))

(define-constant APPLICATION_STATUS_PENDING u0)
(define-constant APPLICATION_STATUS_APPROVED u1)
(define-constant APPLICATION_STATUS_WAITLISTED u2)
(define-constant APPLICATION_STATUS_REJECTED u3)

;; data vars
(define-data-var next-child-id uint u1)
(define-data-var next-application-id uint u1)
(define-data-var enrollment-capacity uint u50)
(define-data-var current-enrollment uint u0)
(define-data-var monthly-tuition uint u500000000) ;; 5 STX in microSTX

;; data maps
(define-map children
    { child-id: uint }
    {
        name: (string-ascii 50),
        age-months: uint,
        parent: principal,
        enrollment-date: (optional uint),
        tuition-balance: uint,
        active: bool
    }
)

(define-map applications
    { application-id: uint }
    {
        child-id: uint,
        parent: principal,
        application-date: uint,
        status: uint,
        priority-score: uint
    }
)

(define-map milestones
    { child-id: uint, milestone-type: (string-ascii 30) }
    {
        achieved: bool,
        achievement-date: (optional uint),
        notes: (string-ascii 200)
    }
)

(define-map waiting-list
    { position: uint }
    { application-id: uint }
)

(define-map parent-children
    { parent: principal }
    { child-ids: (list 10 uint) }
)

;; public functions

(define-public (submit-application (child-name (string-ascii 50)) (child-age-months uint))
    (let (
        (child-id (var-get next-child-id))
        (app-id (var-get next-application-id))
        (priority (+ child-age-months (if (>= child-age-months u24) u10 u0)))
        (current-children (default-to (list) (get child-ids (map-get? parent-children { parent: tx-sender }))))
    )
        (asserts! (and (>= child-age-months u18) (<= child-age-months u60)) ERR_INVALID_AGE)
        
        (begin
            ;; Create child record
            (map-set children
                { child-id: child-id }
                {
                    name: child-name,
                    age-months: child-age-months,
                    parent: tx-sender,
                    enrollment-date: none,
                    tuition-balance: u0,
                    active: false
                }
            )
            
            ;; Create application
            (map-set applications
                { application-id: app-id }
                {
                    child-id: child-id,
                    parent: tx-sender,
                    application-date: stacks-block-height,
                    status: (if (< (var-get current-enrollment) (var-get enrollment-capacity))
                        APPLICATION_STATUS_APPROVED
                        APPLICATION_STATUS_WAITLISTED
                    ),
                    priority-score: priority
                }
            )
            
            ;; Update parent-children mapping
            (map-set parent-children
                { parent: tx-sender }
                { child-ids: (unwrap! (as-max-len? (append current-children child-id) u10) (err u999)) }
            )
            
            ;; If waitlisted, add to waiting list
            (if (>= (var-get current-enrollment) (var-get enrollment-capacity))
                (unwrap-panic (add-to-waiting-list app-id))
                true
            )
            
            (var-set next-child-id (+ child-id u1))
            (var-set next-application-id (+ app-id u1))
            
            (ok { child-id: child-id, application-id: app-id })
        )
    )
)

(define-public (approve-application (application-id uint))
    (let (
        (app (unwrap! (map-get? applications { application-id: application-id }) ERR_APPLICATION_NOT_FOUND))
        (child-id (get child-id app))
        (child-data (unwrap! (map-get? children { child-id: child-id }) ERR_CHILD_NOT_FOUND))
    )
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
        (asserts! (< (var-get current-enrollment) (var-get enrollment-capacity)) ERR_CAPACITY_FULL)
        
        ;; Update application status
        (map-set applications
            { application-id: application-id }
            (merge app { status: APPLICATION_STATUS_APPROVED })
        )
        
        ;; Activate child and set enrollment date
        (map-set children
            { child-id: child-id }
            (merge child-data {
                active: true,
                enrollment-date: (some stacks-block-height)
            })
        )
        
        ;; Increase enrollment count
        (var-set current-enrollment (+ (var-get current-enrollment) u1))
        
        (ok true)
    )
)

(define-public (pay-tuition (child-id uint) (amount uint))
    (let (
        (child-data (unwrap! (map-get? children { child-id: child-id }) ERR_CHILD_NOT_FOUND))
        (monthly-fee (var-get monthly-tuition))
    )
        (asserts! (is-eq tx-sender (get parent child-data)) ERR_NOT_AUTHORIZED)
        (asserts! (>= amount monthly-fee) ERR_INSUFFICIENT_PAYMENT)
        
        ;; Transfer payment to contract
        (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
        
        ;; Update tuition balance (subtract payment, could go negative for overpayment)
        (map-set children
            { child-id: child-id }
            (merge child-data {
                tuition-balance: (if (>= (get tuition-balance child-data) amount)
                    (- (get tuition-balance child-data) amount)
                    u0
                )
            })
        )
        
        (ok true)
    )
)

(define-public (record-milestone (child-id uint) (milestone-type (string-ascii 30)) (notes (string-ascii 200)))
    (let (
        (child-data (unwrap! (map-get? children { child-id: child-id }) ERR_CHILD_NOT_FOUND))
    )
        (asserts! (or (is-eq tx-sender CONTRACT_OWNER) (is-eq tx-sender (get parent child-data))) ERR_NOT_AUTHORIZED)
        
        (map-set milestones
            { child-id: child-id, milestone-type: milestone-type }
            {
                achieved: true,
                achievement-date: (some stacks-block-height),
                notes: notes
            }
        )
        
        (ok true)
    )
)

(define-public (charge-monthly-tuition (child-id uint))
    (let (
        (child-data (unwrap! (map-get? children { child-id: child-id }) ERR_CHILD_NOT_FOUND))
        (monthly-fee (var-get monthly-tuition))
    )
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
        (asserts! (get active child-data) ERR_CHILD_NOT_FOUND)
        
        ;; Add monthly tuition to balance
        (map-set children
            { child-id: child-id }
            (merge child-data {
                tuition-balance: (+ (get tuition-balance child-data) monthly-fee)
            })
        )
        
        (ok true)
    )
)

;; read only functions

(define-read-only (get-child (child-id uint))
    (map-get? children { child-id: child-id })
)

(define-read-only (get-application (application-id uint))
    (map-get? applications { application-id: application-id })
)

(define-read-only (get-milestone (child-id uint) (milestone-type (string-ascii 30)))
    (map-get? milestones { child-id: child-id, milestone-type: milestone-type })
)

(define-read-only (get-parent-children (parent principal))
    (map-get? parent-children { parent: parent })
)

(define-read-only (get-enrollment-stats)
    {
        current-enrollment: (var-get current-enrollment),
        capacity: (var-get enrollment-capacity),
        monthly-tuition: (var-get monthly-tuition)
    }
)

(define-read-only (get-tuition-balance (child-id uint))
    (match (map-get? children { child-id: child-id })
        child-data (ok (get tuition-balance child-data))
        ERR_CHILD_NOT_FOUND
    )
)

;; private functions

(define-private (add-to-waiting-list (application-id uint))
    (let (
        (next-position (+ (get-waiting-list-length) u1))
    )
        (map-set waiting-list
            { position: next-position }
            { application-id: application-id }
        )
        (ok true)
    )
)

(define-private (get-waiting-list-length)
    (fold check-waiting-position (list u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15 u16 u17 u18 u19 u20) u0)
)

(define-private (check-waiting-position (position uint) (acc uint))
    (if (is-some (map-get? waiting-list { position: position }))
        position
        acc
    )
)
