;; Mirror Cleaning Squad Coordinator
;; Facility maintenance system for volunteer task assignments and supply management

(define-constant contract-owner tx-sender)
(define-constant err-unauthorized (err u100))
(define-constant err-invalid-task (err u101))
(define-constant err-task-not-found (err u102))
(define-constant err-insufficient-supplies (err u103))

(define-data-var task-counter uint u0)

(define-map tasks
  { task-id: uint }
  {
    assignee: (optional principal),
    area: (string-ascii 50),
    scheduled-block: uint,
    status: (string-ascii 20),
    supplies-needed: uint,
    quality-score: (optional uint)
  }
)

(define-map volunteer-stats
  { volunteer: principal }
  { completed-tasks: uint, total-quality-score: uint }
)

(define-map supply-inventory
  { supply-type: (string-ascii 30) }
  { quantity: uint, last-restocked: uint }
)

(define-read-only (get-task (task-id uint))
  (map-get? tasks { task-id: task-id })
)

(define-read-only (get-volunteer-stats (volunteer principal))
  (default-to { completed-tasks: u0, total-quality-score: u0 }
    (map-get? volunteer-stats { volunteer: volunteer }))
)

(define-read-only (get-supply-level (supply-type (string-ascii 30)))
  (get quantity (default-to { quantity: u0, last-restocked: u0 }
    (map-get? supply-inventory { supply-type: supply-type })))
)

(define-public (create-cleaning-task (area (string-ascii 50)) (scheduled-block uint) (supplies-needed uint))
  (let ((task-id (+ (var-get task-counter) u1)))
    (begin
      (var-set task-counter task-id)
      (map-set tasks
        { task-id: task-id }
        {
          assignee: none,
          area: area,
          scheduled-block: scheduled-block,
          status: "scheduled",
          supplies-needed: supplies-needed,
          quality-score: none
        }
      )
      (ok task-id)
    )
  )
)

(define-public (assign-task (task-id uint) (volunteer principal))
  (match (map-get? tasks { task-id: task-id })
    task-data
    (if (is-eq (get status task-data) "scheduled")
      (begin
        (map-set tasks
          { task-id: task-id }
          (merge task-data { assignee: (some volunteer), status: "assigned" })
        )
        (ok true)
      )
      err-invalid-task
    )
    err-task-not-found
  )
)

(define-public (complete-task (task-id uint) (quality-score uint))
  (match (map-get? tasks { task-id: task-id })
    task-data
    (if (and
          (is-some (get assignee task-data))
          (is-eq (unwrap-panic (get assignee task-data)) tx-sender)
          (is-eq (get status task-data) "assigned")
          (<= quality-score u10))
      (let ((volunteer tx-sender)
            (current-stats (get-volunteer-stats volunteer)))
        (begin
          (map-set tasks
            { task-id: task-id }
            (merge task-data {
              status: "completed",
              quality-score: (some quality-score)
            })
          )
          (map-set volunteer-stats
            { volunteer: volunteer }
            {
              completed-tasks: (+ (get completed-tasks current-stats) u1),
              total-quality-score: (+ (get total-quality-score current-stats) quality-score)
            }
          )
          (ok true)
        )
      )
      err-unauthorized
    )
    err-task-not-found
  )
)

(define-public (restock-supplies (supply-type (string-ascii 30)) (quantity uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-unauthorized)
    (map-set supply-inventory
      { supply-type: supply-type }
      { quantity: quantity, last-restocked: stacks-block-height }
    )
    (ok true)
  )
)

(define-public (use-supplies (supply-type (string-ascii 30)) (amount uint))
  (let ((current-supply (get-supply-level supply-type)))
    (if (>= current-supply amount)
      (begin
        (map-set supply-inventory
          { supply-type: supply-type }
          {
            quantity: (- current-supply amount),
            last-restocked: (get last-restocked
              (default-to { quantity: u0, last-restocked: u0 }
                (map-get? supply-inventory { supply-type: supply-type })))
          }
        )
        (ok true)
      )
      err-insufficient-supplies
    )
  )
)
