;; Plant Watering Network Contract
;; A decentralized system for coordinating plant care among neighbors

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_PLANT_NOT_FOUND (err u101))
(define-constant ERR_ALREADY_ASSIGNED (err u102))
(define-constant ERR_NOT_CARETAKER (err u103))
(define-constant ERR_INVALID_STATUS (err u104))
(define-constant ERR_CARE_REQUEST_NOT_FOUND (err u105))
(define-constant ERR_ALREADY_COMPLETED (err u106))

;; Data Variables
(define-data-var next-plant-id uint u1)
(define-data-var next-care-request-id uint u1)

;; Plant status types
(define-constant STATUS_ACTIVE u1)
(define-constant STATUS_NEEDS_CARE u2)
(define-constant STATUS_BEING_CARED_FOR u3)
(define-constant STATUS_COMPLETED u4)

;; Plant care data structure
(define-map plants
  { plant-id: uint }
  {
    owner: principal,
    name: (string-ascii 50),
    species: (string-ascii 50),
    location: (string-ascii 100),
    care-instructions: (string-ascii 500),
    watering-frequency: uint, ;; days between watering
    last-watered: uint, ;; block height
    status: uint,
    created-at: uint
  }
)

;; Care request data structure
(define-map care-requests
  { request-id: uint }
  {
    plant-id: uint,
    owner: principal,
    caretaker: (optional principal),
    start-date: uint, ;; block height
    end-date: uint, ;; block height
    status: uint,
    special-instructions: (string-ascii 300),
    created-at: uint
  }
)

;; Photo check-ins for plant health tracking
(define-map photo-checkins
  { request-id: uint, checkin-id: uint }
  {
    caretaker: principal,
    photo-hash: (string-ascii 64), ;; IPFS hash
    health-rating: uint, ;; 1-5 scale
    notes: (string-ascii 200),
    timestamp: uint
  }
)

;; Track checkin counter per request
(define-map request-checkin-count
  { request-id: uint }
  { count: uint }
)

;; User reputation system
(define-map user-reputation
  { user: principal }
  {
    care-requests-completed: uint,
    average-rating: uint,
    total-ratings: uint
  }
)

;; Plant owner functions

;; Register a new plant
(define-public (register-plant
  (name (string-ascii 50))
  (species (string-ascii 50))
  (location (string-ascii 100))
  (care-instructions (string-ascii 500))
  (watering-frequency uint))
  (let ((plant-id (var-get next-plant-id)))
    (map-set plants
      { plant-id: plant-id }
      {
        owner: tx-sender,
        name: name,
        species: species,
        location: location,
        care-instructions: care-instructions,
        watering-frequency: watering-frequency,
        last-watered: stacks-block-height,
        status: STATUS_ACTIVE,
        created-at: stacks-block-height
      }
    )
    (var-set next-plant-id (+ plant-id u1))
    (ok plant-id)
  )
)

;; Create a care request for vacation period
(define-public (create-care-request
  (plant-id uint)
  (start-date uint)
  (end-date uint)
  (special-instructions (string-ascii 300)))
  (let ((plant (unwrap! (map-get? plants { plant-id: plant-id }) ERR_PLANT_NOT_FOUND))
        (request-id (var-get next-care-request-id)))
    ;; Verify ownership
    (asserts! (is-eq tx-sender (get owner plant)) ERR_UNAUTHORIZED)
    ;; Verify dates
    (asserts! (> end-date start-date) (err u107))

    ;; Update plant status
    (map-set plants
      { plant-id: plant-id }
      (merge plant { status: STATUS_NEEDS_CARE })
    )

    ;; Create care request
    (map-set care-requests
      { request-id: request-id }
      {
        plant-id: plant-id,
        owner: tx-sender,
        caretaker: none,
        start-date: start-date,
        end-date: end-date,
        status: STATUS_NEEDS_CARE,
        special-instructions: special-instructions,
        created-at: stacks-block-height
      }
    )

    ;; Initialize checkin counter
    (map-set request-checkin-count
      { request-id: request-id }
      { count: u0 }
    )

    (var-set next-care-request-id (+ request-id u1))
    (ok request-id)
  )
)

;; Caretaker functions

;; Accept a care request
(define-public (accept-care-request (request-id uint))
  (let ((request (unwrap! (map-get? care-requests { request-id: request-id }) ERR_CARE_REQUEST_NOT_FOUND)))
    ;; Verify request is available
    (asserts! (is-eq (get status request) STATUS_NEEDS_CARE) ERR_ALREADY_ASSIGNED)
    (asserts! (is-none (get caretaker request)) ERR_ALREADY_ASSIGNED)

    ;; Update request with caretaker
    (map-set care-requests
      { request-id: request-id }
      (merge request {
        caretaker: (some tx-sender),
        status: STATUS_BEING_CARED_FOR
      })
    )

    ;; Update plant status
    (let ((plant (unwrap! (map-get? plants { plant-id: (get plant-id request) }) ERR_PLANT_NOT_FOUND)))
      (map-set plants
        { plant-id: (get plant-id request) }
        (merge plant { status: STATUS_BEING_CARED_FOR })
      )
    )

    (ok true)
  )
)

;; Submit a photo check-in
(define-public (submit-photo-checkin
  (request-id uint)
  (photo-hash (string-ascii 64))
  (health-rating uint)
  (notes (string-ascii 200)))
  (let ((request (unwrap! (map-get? care-requests { request-id: request-id }) ERR_CARE_REQUEST_NOT_FOUND))
        (checkin-count-data (default-to { count: u0 } (map-get? request-checkin-count { request-id: request-id })))
        (new-checkin-id (+ (get count checkin-count-data) u1)))

    ;; Verify caretaker
    (asserts! (is-eq (some tx-sender) (get caretaker request)) ERR_NOT_CARETAKER)
    ;; Verify health rating is valid (1-5)
    (asserts! (and (>= health-rating u1) (<= health-rating u5)) (err u108))

    ;; Store photo checkin
    (map-set photo-checkins
      { request-id: request-id, checkin-id: new-checkin-id }
      {
        caretaker: tx-sender,
        photo-hash: photo-hash,
        health-rating: health-rating,
        notes: notes,
        timestamp: stacks-block-height
      }
    )

    ;; Update checkin counter
    (map-set request-checkin-count
      { request-id: request-id }
      { count: new-checkin-id }
    )

    ;; Update plant last-watered if this is a watering checkin
    (let ((plant (unwrap! (map-get? plants { plant-id: (get plant-id request) }) ERR_PLANT_NOT_FOUND)))
      (if (> health-rating u3) ;; Assume good health rating means plant was watered
        (map-set plants
          { plant-id: (get plant-id request) }
          (merge plant { last-watered: stacks-block-height })
        )
        true
      )
    )

    (ok new-checkin-id)
  )
)

;; Complete a care request
(define-public (complete-care-request (request-id uint))
  (let ((request (unwrap! (map-get? care-requests { request-id: request-id }) ERR_CARE_REQUEST_NOT_FOUND)))
    ;; Verify caretaker
    (asserts! (is-eq (some tx-sender) (get caretaker request)) ERR_NOT_CARETAKER)
    ;; Verify not already completed
    (asserts! (not (is-eq (get status request) STATUS_COMPLETED)) ERR_ALREADY_COMPLETED)

    ;; Update request status
    (map-set care-requests
      { request-id: request-id }
      (merge request { status: STATUS_COMPLETED })
    )

    ;; Update plant status back to active
    (let ((plant (unwrap! (map-get? plants { plant-id: (get plant-id request) }) ERR_PLANT_NOT_FOUND)))
      (map-set plants
        { plant-id: (get plant-id request) }
        (merge plant { status: STATUS_ACTIVE })
      )
    )

    ;; Update caretaker reputation
    (let ((current-rep (default-to
                         { care-requests-completed: u0, average-rating: u0, total-ratings: u0 }
                         (map-get? user-reputation { user: tx-sender }))))
      (map-set user-reputation
        { user: tx-sender }
        (merge current-rep {
          care-requests-completed: (+ (get care-requests-completed current-rep) u1)
        })
      )
    )

    (ok true)
  )
)

;; Plant owner can rate caretaker performance
(define-public (rate-caretaker (request-id uint) (rating uint))
  (let ((request (unwrap! (map-get? care-requests { request-id: request-id }) ERR_CARE_REQUEST_NOT_FOUND))
        (caretaker-principal (unwrap! (get caretaker request) ERR_NOT_CARETAKER)))

    ;; Verify owner
    (asserts! (is-eq tx-sender (get owner request)) ERR_UNAUTHORIZED)
    ;; Verify request is completed
    (asserts! (is-eq (get status request) STATUS_COMPLETED) ERR_INVALID_STATUS)
    ;; Verify rating is valid (1-5)
    (asserts! (and (>= rating u1) (<= rating u5)) (err u109))

    ;; Update caretaker reputation
    (let ((current-rep (default-to
                         { care-requests-completed: u0, average-rating: u0, total-ratings: u0 }
                         (map-get? user-reputation { user: caretaker-principal })))
          (new-total-ratings (+ (get total-ratings current-rep) u1))
          (new-average (/ (+ (* (get average-rating current-rep) (get total-ratings current-rep)) rating)
                         new-total-ratings)))

      (map-set user-reputation
        { user: caretaker-principal }
        (merge current-rep {
          average-rating: new-average,
          total-ratings: new-total-ratings
        })
      )
    )

    (ok true)
  )
)

;; Read-only functions

;; Get plant details
(define-read-only (get-plant (plant-id uint))
  (map-get? plants { plant-id: plant-id })
)

;; Get care request details
(define-read-only (get-care-request (request-id uint))
  (map-get? care-requests { request-id: request-id })
)

;; Get photo checkin
(define-read-only (get-photo-checkin (request-id uint) (checkin-id uint))
  (map-get? photo-checkins { request-id: request-id, checkin-id: checkin-id })
)

;; Get user reputation
(define-read-only (get-user-reputation (user principal))
  (default-to
    { care-requests-completed: u0, average-rating: u0, total-ratings: u0 }
    (map-get? user-reputation { user: user })
  )
)

;; Get total checkins for a request
(define-read-only (get-checkin-count (request-id uint))
  (default-to { count: u0 } (map-get? request-checkin-count { request-id: request-id }))
)

;; Check if plant needs watering based on frequency
(define-read-only (needs-watering (plant-id uint))
  (match (map-get? plants { plant-id: plant-id })
    plant-data (let ((days-since-watered (- stacks-block-height (get last-watered plant-data)))
                     (watering-interval (* (get watering-frequency plant-data) u144))) ;; ~144 blocks per day
                 (>= days-since-watered watering-interval))
    false
  )
)

;; Get plants by owner
(define-read-only (get-plants-by-owner (owner principal))
  ;; This is a simplified version - in a full implementation, you'd maintain an index
  ;; For now, this function signature shows the intended functionality
  (ok "Function would return list of plant IDs owned by the user")
)

;; Get available care requests (simplified)
(define-read-only (get-available-requests)
  ;; This would return requests with status STATUS_NEEDS_CARE
  (ok "Function would return list of available care request IDs")
)
