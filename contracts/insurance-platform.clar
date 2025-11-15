
(define-data-var contract-owner principal tx-sender)
(define-data-var platform-active bool true)

(define-map consultants
  { consultant-id: uint }
  { 
    principal: principal,
    specialization: (string-ascii 50),
    rating: uint,
    total-engagements: uint,
    active: bool
  }
)

(define-map engagements
  { engagement-id: uint }
  {
    consultant-id: uint,
    client: principal,
    engagement-type: (string-ascii 30),
    status: (string-ascii 20),
    created-at: uint,
    amount-stx: uint
  }
)

(define-map poc-deliverables
  { engagement-id: uint }
  {
    description: (string-ascii 100),
    completion-percentage: uint,
    validated: bool
  }
)

(define-data-var next-consultant-id uint u1)
(define-data-var next-engagement-id uint u1)

(define-constant ERR-NOT-OWNER (err u100))
(define-constant ERR-PLATFORM-INACTIVE (err u101))
(define-constant ERR-CONSULTANT-NOT-FOUND (err u102))
(define-constant ERR-INSUFFICIENT-FUNDS (err u103))
(define-constant ERR-ENGAGEMENT-NOT-FOUND (err u104))

(define-public (register-consultant (specialization (string-ascii 50)))
  (begin
    (asserts! (is-eq (var-get platform-active) true) ERR-PLATFORM-INACTIVE)
    (map-set consultants
      { consultant-id: (var-get next-consultant-id) }
      {
        principal: tx-sender,
        specialization: specialization,
        rating: u0,
        total-engagements: u0,
        active: true
      }
    )
    (var-set next-consultant-id (+ (var-get next-consultant-id) u1))
    (ok (var-get next-consultant-id))
  )
)

(define-public (create-engagement 
  (consultant-id uint)
  (engagement-type (string-ascii 30))
  (amount-stx uint)
)
  (begin
    (asserts! (is-eq (var-get platform-active) true) ERR-PLATFORM-INACTIVE)
    (asserts! (is-some (map-get? consultants { consultant-id: consultant-id })) ERR-CONSULTANT-NOT-FOUND)
    (try! (stx-transfer? amount-stx tx-sender (as-contract tx-sender)))
    (map-set engagements
      { engagement-id: (var-get next-engagement-id) }
      {
        consultant-id: consultant-id,
        client: tx-sender,
        engagement-type: engagement-type,
        status: "active",
        created-at: burn-block-height,
        amount-stx: amount-stx
      }
    )
    (var-set next-engagement-id (+ (var-get next-engagement-id) u1))
    (ok (var-get next-engagement-id))
  )
)

(define-public (submit-poc (engagement-id uint) (description (string-ascii 100)) (completion-percentage uint))
  (begin
    (asserts! (is-eq (var-get platform-active) true) ERR-PLATFORM-INACTIVE)
    (asserts! (is-some (map-get? engagements { engagement-id: engagement-id })) ERR-ENGAGEMENT-NOT-FOUND)
    (asserts! (>= completion-percentage u0) (err u105))
    (asserts! (<= completion-percentage u100) (err u106))
    (map-set poc-deliverables
      { engagement-id: engagement-id }
      {
        description: description,
        completion-percentage: completion-percentage,
        validated: false
      }
    )
    (ok true)
  )
)

(define-public (validate-poc (engagement-id uint))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-OWNER)
    (asserts! (is-eq (var-get platform-active) true) ERR-PLATFORM-INACTIVE)
    (let ((poc (unwrap! (map-get? poc-deliverables { engagement-id: engagement-id }) ERR-ENGAGEMENT-NOT-FOUND)))
      (map-set poc-deliverables
        { engagement-id: engagement-id }
        { 
          description: (get description poc),
          completion-percentage: (get completion-percentage poc),
          validated: true
        }
      )
      (ok true)
    )
  )
)

(define-public (complete-engagement (engagement-id uint))
  (begin
    (asserts! (is-eq (var-get platform-active) true) ERR-PLATFORM-INACTIVE)
    (let ((eng (unwrap! (map-get? engagements { engagement-id: engagement-id }) ERR-ENGAGEMENT-NOT-FOUND)))
      (map-set engagements
        { engagement-id: engagement-id }
        {
          consultant-id: (get consultant-id eng),
          client: (get client eng),
          engagement-type: (get engagement-type eng),
          status: "completed",
          created-at: (get created-at eng),
          amount-stx: (get amount-stx eng)
        }
      )
      (ok true)
    )
  )
)

(define-read-only (get-consultant-info (consultant-id uint))
  (map-get? consultants { consultant-id: consultant-id })
)

(define-read-only (get-engagement-details (engagement-id uint))
  (map-get? engagements { engagement-id: engagement-id })
)

(define-read-only (get-poc-status (engagement-id uint))
  (map-get? poc-deliverables { engagement-id: engagement-id })
)

(define-read-only (get-platform-status)
  (var-get platform-active)
)

