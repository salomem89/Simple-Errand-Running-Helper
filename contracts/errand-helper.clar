;; errand-tasks.clar
;; Simple Errand Running Helper - Task Management Contract

(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_TASK_NOT_FOUND (err u101))
(define-constant ERR_INVALID_STATUS (err u102))
(define-constant ERR_INSUFFICIENT_PAYMENT (err u103))
(define-constant ERR_TASK_ALREADY_ASSIGNED (err u104))

(define-data-var task-id-counter uint u0)

(define-map tasks uint {
    poster: principal,
    description: (string-ascii 256),
    payment: uint,
    assignee: (optional principal),
    status: (string-ascii 20),
    created-at: uint,
    completed-at: (optional uint)
})

(define-map task-balances uint uint)

(define-public (post-task (description (string-ascii 256)) (payment uint))
    (let ((task-id (+ (var-get task-id-counter) u1)))
        (begin
            (asserts! (> payment u0) ERR_INSUFFICIENT_PAYMENT)
            (try! (stx-transfer? payment tx-sender (as-contract tx-sender)))
            (map-set tasks task-id {
                poster: tx-sender,
                description: description,
                payment: payment,
                assignee: none,
                status: "open",
                created-at: stacks-block-height,
                completed-at: none
            })
            (map-set task-balances task-id payment)
            (var-set task-id-counter task-id)
            (ok task-id)
        )
    )
)

(define-public (accept-task (task-id uint))
    (let ((task (unwrap! (map-get? tasks task-id) ERR_TASK_NOT_FOUND)))
        (begin
            (asserts! (is-eq (get status task) "open") ERR_INVALID_STATUS)
            (asserts! (is-none (get assignee task)) ERR_TASK_ALREADY_ASSIGNED)
            (map-set tasks task-id (merge task {
                assignee: (some tx-sender),
                status: "assigned"
            }))
            (ok true)
        )
    )
)

(define-public (complete-task (task-id uint))
    (let ((task (unwrap! (map-get? tasks task-id) ERR_TASK_NOT_FOUND)))
        (begin
            (asserts! (is-eq (some tx-sender) (get assignee task)) ERR_UNAUTHORIZED)
            (asserts! (is-eq (get status task) "assigned") ERR_INVALID_STATUS)
            (map-set tasks task-id (merge task {
                status: "completed",
                completed-at: (some stacks-block-height)
            }))
            (ok true)
        )
    )
)

(define-public (verify-completion (task-id uint))
    (let ((task (unwrap! (map-get? tasks task-id) ERR_TASK_NOT_FOUND))
          (payment (unwrap! (map-get? task-balances task-id) ERR_TASK_NOT_FOUND)))
        (begin
            (asserts! (is-eq tx-sender (get poster task)) ERR_UNAUTHORIZED)
            (asserts! (is-eq (get status task) "completed") ERR_INVALID_STATUS)
            (try! (as-contract (stx-transfer? payment tx-sender (unwrap! (get assignee task) ERR_UNAUTHORIZED))))
            (map-set tasks task-id (merge task { status: "verified" }))
            (map-delete task-balances task-id)
            (ok true)
        )
    )
)

(define-public (cancel-task (task-id uint))
    (let ((task (unwrap! (map-get? tasks task-id) ERR_TASK_NOT_FOUND))
          (payment (unwrap! (map-get? task-balances task-id) ERR_TASK_NOT_FOUND)))
        (begin
            (asserts! (is-eq tx-sender (get poster task)) ERR_UNAUTHORIZED)
            (asserts! (is-eq (get status task) "open") ERR_INVALID_STATUS)
            (try! (as-contract (stx-transfer? payment tx-sender (get poster task))))
            (map-set tasks task-id (merge task { status: "cancelled" }))
            (map-delete task-balances task-id)
            (ok true)
        )
    )
)

(define-read-only (get-task (task-id uint))
    (map-get? tasks task-id)
)

(define-read-only (get-task-count)
    (var-get task-id-counter)
)

;; user-profiles.clar
;; User Profile Management for Errand Helper

(define-constant ERR_PROFILE_EXISTS (err u200))
(define-constant ERR_PROFILE_NOT_FOUND (err u201))

(define-map user-profiles principal {
    name: (string-ascii 64),
    rating: uint,
    completed-tasks: uint,
    joined-at: uint
})

(define-public (create-profile (name (string-ascii 64)))
    (begin
        (asserts! (is-none (map-get? user-profiles tx-sender)) ERR_PROFILE_EXISTS)
        (map-set user-profiles tx-sender {
            name: name,
            rating: u50,
            completed-tasks: u0,
            joined-at: stacks-block-height
        })
        (ok true)
    )
)

(define-public (update-rating (user principal) (new-rating uint))
    (let ((profile (unwrap! (map-get? user-profiles user) ERR_PROFILE_NOT_FOUND)))
        (begin
            (map-set user-profiles user (merge profile {
                rating: new-rating
            }))
            (ok true)
        )
    )
)

(define-public (increment-completed-tasks (user principal))
    (let ((profile (unwrap! (map-get? user-profiles user) ERR_PROFILE_NOT_FOUND)))
        (begin
            (map-set user-profiles user (merge profile {
                completed-tasks: (+ (get completed-tasks profile) u1)
            }))
            (ok true)
        )
    )
)

(define-read-only (get-profile (user principal))
    (map-get? user-profiles user)
)
