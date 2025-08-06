;; ========================================
;; DOG WALKING SCHEDULER CONTRACT
;; ========================================
;; A comprehensive pet care coordination system for matching dog owners
;; with walkers, tracking walks, and managing pet behavior notes.

;; ========================================
;; CONSTANTS
;; ========================================

;; Error codes
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_NOT_FOUND (err u101))
(define-constant ERR_ALREADY_EXISTS (err u102))
(define-constant ERR_INVALID_INPUT (err u103))
(define-constant ERR_INSUFFICIENT_FUNDS (err u104))
(define-constant ERR_WALK_IN_PROGRESS (err u105))
(define-constant ERR_WALKER_NOT_AVAILABLE (err u106))
(define-constant ERR_INVALID_STATUS (err u107))

;; Walk status constants
(define-constant STATUS_REQUESTED u1)
(define-constant STATUS_ACCEPTED u2)
(define-constant STATUS_IN_PROGRESS u3)
(define-constant STATUS_COMPLETED u4)
(define-constant STATUS_CANCELLED u5)

;; Payment constants
(define-constant BASE_WALK_PRICE u1000000) ;; 1 STX in microSTX
(define-constant PLATFORM_FEE_PERCENT u5) ;; 5% platform fee

;; ========================================
;; DATA STRUCTURES
;; ========================================

;; Dog profile structure
(define-map dogs
  { dog-id: uint }
  {
    owner: principal,
    name: (string-ascii 50),
    breed: (string-ascii 30),
    age: uint,
    weight: uint, ;; in pounds
    special-needs: (optional (string-ascii 200)),
    emergency-contact: (string-ascii 100),
    created-at: uint
  }
)

;; Walker profile structure
(define-map walkers
  { walker-id: principal }
  {
    name: (string-ascii 50),
    experience-years: uint,
    hourly-rate: uint, ;; in microSTX
    available: bool,
    rating: uint, ;; out of 100
    total-walks: uint,
    specialties: (string-ascii 100), ;; comma-separated
    created-at: uint
  }
)

;; Walk request structure
(define-map walks
  { walk-id: uint }
  {
    dog-id: uint,
    walker: (optional principal),
    owner: principal,
    duration-minutes: uint,
    scheduled-time: uint,
    actual-start: (optional uint),
    actual-end: (optional uint),
    status: uint,
    price: uint,
    special-instructions: (optional (string-ascii 200)),
    created-at: uint
  }
)

;; GPS tracking data for walks
(define-map walk-tracking
  { walk-id: uint, checkpoint: uint }
  {
    latitude: int, ;; multiplied by 1000000 for precision
    longitude: int, ;; multiplied by 1000000 for precision
    timestamp: uint,
    notes: (optional (string-ascii 100))
  }
)

;; Pet behavior notes
(define-map behavior-notes
  { note-id: uint }
  {
    dog-id: uint,
    walk-id: uint,
    walker: principal,
    behavior-type: (string-ascii 30), ;; e.g., "friendly", "anxious", "energetic"
    description: (string-ascii 300),
    rating: uint, ;; 1-5 scale
    timestamp: uint
  }
)

;; ========================================
;; DATA VARIABLES
;; ========================================

(define-data-var next-dog-id uint u1)
(define-data-var next-walk-id uint u1)
(define-data-var next-note-id uint u1)
(define-data-var contract-owner principal tx-sender)
(define-data-var platform-enabled bool true)

;; ========================================
;; AUTHORIZATION FUNCTIONS
;; ========================================

(define-private (is-contract-owner)
  (is-eq tx-sender (var-get contract-owner))
)

(define-private (is-dog-owner (dog-id uint))
  (match (map-get? dogs { dog-id: dog-id })
    dog-data (is-eq tx-sender (get owner dog-data))
    false
  )
)

(define-private (is-walker-registered (walker principal))
  (is-some (map-get? walkers { walker-id: walker }))
)

;; ========================================
;; DOG MANAGEMENT FUNCTIONS
;; ========================================

(define-public (register-dog
  (name (string-ascii 50))
  (breed (string-ascii 30))
  (age uint)
  (weight uint)
  (special-needs (optional (string-ascii 200)))
  (emergency-contact (string-ascii 100))
)
  (let
    (
      (dog-id (var-get next-dog-id))
    )
    (asserts! (> (len name) u0) ERR_INVALID_INPUT)
    (asserts! (> age u0) ERR_INVALID_INPUT)
    (asserts! (> weight u0) ERR_INVALID_INPUT)

    (map-set dogs
      { dog-id: dog-id }
      {
        owner: tx-sender,
        name: name,
        breed: breed,
        age: age,
        weight: weight,
        special-needs: special-needs,
        emergency-contact: emergency-contact,
        created-at: stacks-block-height
      }
    )

    (var-set next-dog-id (+ dog-id u1))
    (ok dog-id)
  )
)

(define-read-only (get-dog (dog-id uint))
  (map-get? dogs { dog-id: dog-id })
)

(define-public (update-dog-special-needs (dog-id uint) (special-needs (optional (string-ascii 200))))
  (let
    (
      (dog-data (unwrap! (map-get? dogs { dog-id: dog-id }) ERR_NOT_FOUND))
    )
    (asserts! (is-dog-owner dog-id) ERR_UNAUTHORIZED)

    (map-set dogs
      { dog-id: dog-id }
      (merge dog-data { special-needs: special-needs })
    )
    (ok true)
  )
)

;; ========================================
;; WALKER MANAGEMENT FUNCTIONS
;; ========================================

(define-public (register-walker
  (name (string-ascii 50))
  (experience-years uint)
  (hourly-rate uint)
  (specialties (string-ascii 100))
)
  (begin
    (asserts! (> (len name) u0) ERR_INVALID_INPUT)
    (asserts! (> hourly-rate u0) ERR_INVALID_INPUT)
    (asserts! (is-none (map-get? walkers { walker-id: tx-sender })) ERR_ALREADY_EXISTS)

    (map-set walkers
      { walker-id: tx-sender }
      {
        name: name,
        experience-years: experience-years,
        hourly-rate: hourly-rate,
        available: true,
        rating: u80, ;; default rating
        total-walks: u0,
        specialties: specialties,
        created-at: stacks-block-height
      }
    )
    (ok true)
  )
)

(define-read-only (get-walker (walker principal))
  (map-get? walkers { walker-id: walker })
)

(define-public (set-walker-availability (available bool))
  (let
    (
      (walker-data (unwrap! (map-get? walkers { walker-id: tx-sender }) ERR_NOT_FOUND))
    )
    (map-set walkers
      { walker-id: tx-sender }
      (merge walker-data { available: available })
    )
    (ok true)
  )
)

(define-public (update-walker-rate (new-rate uint))
  (let
    (
      (walker-data (unwrap! (map-get? walkers { walker-id: tx-sender }) ERR_NOT_FOUND))
    )
    (asserts! (> new-rate u0) ERR_INVALID_INPUT)

    (map-set walkers
      { walker-id: tx-sender }
      (merge walker-data { hourly-rate: new-rate })
    )
    (ok true)
  )
)

;; ========================================
;; WALK SCHEDULING FUNCTIONS
;; ========================================

(define-public (request-walk
  (dog-id uint)
  (duration-minutes uint)
  (scheduled-time uint)
  (special-instructions (optional (string-ascii 200)))
)
  (let
    (
      (walk-id (var-get next-walk-id))
      (dog-data (unwrap! (map-get? dogs { dog-id: dog-id }) ERR_NOT_FOUND))
      (price (* (/ duration-minutes u60) BASE_WALK_PRICE))
    )
    (asserts! (is-dog-owner dog-id) ERR_UNAUTHORIZED)
    (asserts! (> duration-minutes u0) ERR_INVALID_INPUT)
    (asserts! (> scheduled-time stacks-block-height) ERR_INVALID_INPUT)

    (map-set walks
      { walk-id: walk-id }
      {
        dog-id: dog-id,
        walker: none,
        owner: tx-sender,
        duration-minutes: duration-minutes,
        scheduled-time: scheduled-time,
        actual-start: none,
        actual-end: none,
        status: STATUS_REQUESTED,
        price: price,
        special-instructions: special-instructions,
        created-at: stacks-block-height
      }
    )

    (var-set next-walk-id (+ walk-id u1))
    (ok walk-id)
  )
)

(define-public (accept-walk (walk-id uint))
  (let
    (
      (walk-data (unwrap! (map-get? walks { walk-id: walk-id }) ERR_NOT_FOUND))
      (walker-data (unwrap! (map-get? walkers { walker-id: tx-sender }) ERR_NOT_FOUND))
    )
    (asserts! (get available walker-data) ERR_WALKER_NOT_AVAILABLE)
    (asserts! (is-eq (get status walk-data) STATUS_REQUESTED) ERR_INVALID_STATUS)

    (map-set walks
      { walk-id: walk-id }
      (merge walk-data {
        walker: (some tx-sender),
        status: STATUS_ACCEPTED
      })
    )
    (ok true)
  )
)

(define-public (start-walk (walk-id uint))
  (let
    (
      (walk-data (unwrap! (map-get? walks { walk-id: walk-id }) ERR_NOT_FOUND))
    )
    (asserts! (is-eq (some tx-sender) (get walker walk-data)) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status walk-data) STATUS_ACCEPTED) ERR_INVALID_STATUS)

    (map-set walks
      { walk-id: walk-id }
      (merge walk-data {
        actual-start: (some stacks-block-height),
        status: STATUS_IN_PROGRESS
      })
    )
    (ok true)
  )
)

(define-public (complete-walk (walk-id uint))
  (let
    (
      (walk-data (unwrap! (map-get? walks { walk-id: walk-id }) ERR_NOT_FOUND))
      (walker-data (unwrap! (map-get? walkers { walker-id: tx-sender }) ERR_NOT_FOUND))
      (walker-fee (- (get price walk-data) (/ (* (get price walk-data) PLATFORM_FEE_PERCENT) u100)))
    )
    (asserts! (is-eq (some tx-sender) (get walker walk-data)) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status walk-data) STATUS_IN_PROGRESS) ERR_INVALID_STATUS)

    ;; Update walk status
    (map-set walks
      { walk-id: walk-id }
      (merge walk-data {
        actual-end: (some stacks-block-height),
        status: STATUS_COMPLETED
      })
    )

    ;; Update walker stats
    (map-set walkers
      { walker-id: tx-sender }
      (merge walker-data { total-walks: (+ (get total-walks walker-data) u1) })
    )

    ;; Process payment (simplified - in production would handle STX transfers)
    (ok true)
  )
)

(define-read-only (get-walk (walk-id uint))
  (map-get? walks { walk-id: walk-id })
)

;; ========================================
;; GPS TRACKING FUNCTIONS
;; ========================================

(define-public (add-gps-checkpoint
  (walk-id uint)
  (latitude int)
  (longitude int)
  (notes (optional (string-ascii 100)))
)
  (let
    (
      (walk-data (unwrap! (map-get? walks { walk-id: walk-id }) ERR_NOT_FOUND))
      (checkpoint-count (get-walk-checkpoint-count walk-id))
    )
    (asserts! (is-eq (some tx-sender) (get walker walk-data)) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status walk-data) STATUS_IN_PROGRESS) ERR_INVALID_STATUS)

    (map-set walk-tracking
      { walk-id: walk-id, checkpoint: checkpoint-count }
      {
        latitude: latitude,
        longitude: longitude,
        timestamp: stacks-block-height,
        notes: notes
      }
    )
    (ok checkpoint-count)
  )
)

(define-read-only (get-gps-checkpoint (walk-id uint) (checkpoint uint))
  (map-get? walk-tracking { walk-id: walk-id, checkpoint: checkpoint })
)

(define-private (get-walk-checkpoint-count (walk-id uint))
  (+
    (if (is-some (map-get? walk-tracking { walk-id: walk-id, checkpoint: u0 })) u1 u0)
    (if (is-some (map-get? walk-tracking { walk-id: walk-id, checkpoint: u1 })) u1 u0)
    (if (is-some (map-get? walk-tracking { walk-id: walk-id, checkpoint: u2 })) u1 u0)
    (if (is-some (map-get? walk-tracking { walk-id: walk-id, checkpoint: u3 })) u1 u0)
    (if (is-some (map-get? walk-tracking { walk-id: walk-id, checkpoint: u4 })) u1 u0)
    (if (is-some (map-get? walk-tracking { walk-id: walk-id, checkpoint: u5 })) u1 u0)
    (if (is-some (map-get? walk-tracking { walk-id: walk-id, checkpoint: u6 })) u1 u0)
    (if (is-some (map-get? walk-tracking { walk-id: walk-id, checkpoint: u7 })) u1 u0)
    (if (is-some (map-get? walk-tracking { walk-id: walk-id, checkpoint: u8 })) u1 u0)
    (if (is-some (map-get? walk-tracking { walk-id: walk-id, checkpoint: u9 })) u1 u0)
  )
)

;; ========================================
;; BEHAVIOR NOTES FUNCTIONS
;; ========================================

(define-public (add-behavior-note
  (dog-id uint)
  (walk-id uint)
  (behavior-type (string-ascii 30))
  (description (string-ascii 300))
  (rating uint)
)
  (let
    (
      (note-id (var-get next-note-id))
      (walk-data (unwrap! (map-get? walks { walk-id: walk-id }) ERR_NOT_FOUND))
    )
    (asserts! (is-eq (some tx-sender) (get walker walk-data)) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get dog-id walk-data) dog-id) ERR_INVALID_INPUT)
    (asserts! (and (>= rating u1) (<= rating u5)) ERR_INVALID_INPUT)
    (asserts! (> (len behavior-type) u0) ERR_INVALID_INPUT)

    (map-set behavior-notes
      { note-id: note-id }
      {
        dog-id: dog-id,
        walk-id: walk-id,
        walker: tx-sender,
        behavior-type: behavior-type,
        description: description,
        rating: rating,
        timestamp: stacks-block-height
      }
    )

    (var-set next-note-id (+ note-id u1))
    (ok note-id)
  )
)

(define-read-only (get-behavior-note (note-id uint))
  (map-get? behavior-notes { note-id: note-id })
)

;; ========================================
;; QUERY FUNCTIONS
;; ========================================

(define-read-only (get-available-walkers)
  ;; In a full implementation, this would return a list of available walkers
  ;; For now, returning a simple boolean to indicate if there are available walkers
  (ok true)
)

(define-read-only (get-walk-history-for-dog (dog-id uint))
  ;; In a full implementation, this would return a list of walks for the dog
  ;; For now, returning the dog data if it exists
  (map-get? dogs { dog-id: dog-id })
)

(define-read-only (get-walker-stats (walker principal))
  (map-get? walkers { walker-id: walker })
)

;; ========================================
;; ADMIN FUNCTIONS
;; ========================================

(define-public (set-platform-enabled (enabled bool))
  (begin
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
    (var-set platform-enabled enabled)
    (ok true)
  )
)

(define-public (update-base-price (new-price uint))
  (begin
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
    (asserts! (> new-price u0) ERR_INVALID_INPUT)
    ;; In a full implementation, this would update the base price
    (ok true)
  )
)

(define-read-only (get-platform-stats)
  {
    next-dog-id: (var-get next-dog-id),
    next-walk-id: (var-get next-walk-id),
    next-note-id: (var-get next-note-id),
    platform-enabled: (var-get platform-enabled)
  }
)
