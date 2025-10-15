;; Community Care Coordinator Contract
;; Coordinates care services and mutual support among seniors
;; Manages intergenerational housing, social activities, and health tracking

;; Error codes
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-INVALID-ID (err u101))
(define-constant ERR-ALREADY-EXISTS (err u102))
(define-constant ERR-NOT-FOUND (err u103))
(define-constant ERR-INVALID-STATUS (err u104))
(define-constant ERR-INSUFFICIENT-BALANCE (err u105))

;; Contract owner
(define-constant CONTRACT-OWNER tx-sender)

;; Data structures
(define-map community-members
  { member-id: uint }
  {
    address: principal,
    name: (string-ascii 50),
    age: uint,
    care-level: uint, ;; 1=independent, 2=assisted, 3=memory-care
    housing-type: (string-ascii 20),
    status: (string-ascii 10), ;; "active", "inactive"
    join-date: uint,
    emergency-contact: principal
  }
)

(define-map care-services
  { service-id: uint }
  {
    provider: principal,
    service-type: (string-ascii 30),
    description: (string-ascii 200),
    cost-per-hour: uint,
    availability: (string-ascii 50),
    rating: uint, ;; 1-5 stars
    created-at: uint
  }
)

(define-map care-requests
  { request-id: uint }
  {
    member-id: uint,
    service-id: uint,
    requested-hours: uint,
    urgency: uint, ;; 1=low, 2=medium, 3=high, 4=emergency
    status: (string-ascii 15), ;; "pending", "approved", "completed", "cancelled"
    request-date: uint,
    scheduled-date: uint,
    notes: (string-ascii 300)
  }
)

(define-map housing-arrangements
  { arrangement-id: uint }
  {
    senior-member: uint,
    younger-member: (optional uint),
    housing-unit: (string-ascii 50),
    arrangement-type: (string-ascii 20), ;; "shared", "accessory", "co-housing"
    monthly-cost: uint,
    start-date: uint,
    end-date: (optional uint),
    status: (string-ascii 10)
  }
)

(define-map social-activities
  { activity-id: uint }
  {
    organizer: principal,
    title: (string-ascii 100),
    description: (string-ascii 300),
    activity-date: uint,
    location: (string-ascii 100),
    max-participants: uint,
    current-participants: uint,
    cost: uint,
    category: (string-ascii 30)
  }
)

(define-map activity-participants
  { activity-id: uint, member-id: uint }
  {
    registration-date: uint,
    attendance-status: (string-ascii 15) ;; "registered", "attended", "no-show"
  }
)

(define-map health-records
  { member-id: uint, record-id: uint }
  {
    health-metric: (string-ascii 30),
    value: uint,
    unit: (string-ascii 20),
    recorded-date: uint,
    recorded-by: principal,
    notes: (string-ascii 200)
  }
)

;; Data variables
(define-data-var next-member-id uint u1)
(define-data-var next-service-id uint u1)
(define-data-var next-request-id uint u1)
(define-data-var next-arrangement-id uint u1)
(define-data-var next-activity-id uint u1)
(define-data-var next-record-id uint u1)
(define-data-var total-members uint u0)
(define-data-var total-care-hours uint u0)

;; Member management functions
(define-public (register-member
    (name (string-ascii 50))
    (age uint)
    (care-level uint)
    (housing-type (string-ascii 20))
    (emergency-contact principal)
  )
  (let
    (
      (member-id (var-get next-member-id))
    )
    (asserts! (<= care-level u3) ERR-INVALID-STATUS)
    (asserts! (> age u0) ERR-INVALID-ID)
    
    (map-set community-members
      { member-id: member-id }
      {
        address: tx-sender,
        name: name,
        age: age,
        care-level: care-level,
        housing-type: housing-type,
        status: "active",
        join-date: stacks-block-height,
        emergency-contact: emergency-contact
      }
    )
    
    (var-set next-member-id (+ member-id u1))
    (var-set total-members (+ (var-get total-members) u1))
    (ok member-id)
  )
)

(define-public (update-member-status (member-id uint) (new-status (string-ascii 10)))
  (let
    (
      (member-data (unwrap! (map-get? community-members { member-id: member-id }) ERR-NOT-FOUND))
    )
    (asserts! (is-eq (get address member-data) tx-sender) ERR-NOT-AUTHORIZED)
    
    (map-set community-members
      { member-id: member-id }
      (merge member-data { status: new-status })
    )
    (ok true)
  )
)

;; Care service functions
(define-public (register-care-service
    (service-type (string-ascii 30))
    (description (string-ascii 200))
    (cost-per-hour uint)
    (availability (string-ascii 50))
  )
  (let
    (
      (service-id (var-get next-service-id))
    )
    (asserts! (> cost-per-hour u0) ERR-INVALID-ID)
    
    (map-set care-services
      { service-id: service-id }
      {
        provider: tx-sender,
        service-type: service-type,
        description: description,
        cost-per-hour: cost-per-hour,
        availability: availability,
        rating: u5,
        created-at: stacks-block-height
      }
    )
    
    (var-set next-service-id (+ service-id u1))
    (ok service-id)
  )
)

(define-public (request-care-service
    (member-id uint)
    (service-id uint)
    (requested-hours uint)
    (urgency uint)
    (scheduled-date uint)
    (notes (string-ascii 300))
  )
  (let
    (
      (request-id (var-get next-request-id))
    )
    (asserts! (is-some (map-get? community-members { member-id: member-id })) ERR-NOT-FOUND)
    (asserts! (is-some (map-get? care-services { service-id: service-id })) ERR-NOT-FOUND)
    (asserts! (<= urgency u4) ERR-INVALID-STATUS)
    (asserts! (> requested-hours u0) ERR-INVALID-ID)
    
    (map-set care-requests
      { request-id: request-id }
      {
        member-id: member-id,
        service-id: service-id,
        requested-hours: requested-hours,
        urgency: urgency,
        status: "pending",
        request-date: stacks-block-height,
        scheduled-date: scheduled-date,
        notes: notes
      }
    )
    
    (var-set next-request-id (+ request-id u1))
    (ok request-id)
  )
)

(define-public (approve-care-request (request-id uint))
  (let
    (
      (request-data (unwrap! (map-get? care-requests { request-id: request-id }) ERR-NOT-FOUND))
      (service-data (unwrap! (map-get? care-services { service-id: (get service-id request-data) }) ERR-NOT-FOUND))
    )
    (asserts! (is-eq (get provider service-data) tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status request-data) "pending") ERR-INVALID-STATUS)
    
    (map-set care-requests
      { request-id: request-id }
      (merge request-data { status: "approved" })
    )
    
    (var-set total-care-hours (+ (var-get total-care-hours) (get requested-hours request-data)))
    (ok true)
  )
)

;; Housing arrangement functions
(define-public (create-housing-arrangement
    (senior-member uint)
    (younger-member (optional uint))
    (housing-unit (string-ascii 50))
    (arrangement-type (string-ascii 20))
    (monthly-cost uint)
    (start-date uint)
  )
  (let
    (
      (arrangement-id (var-get next-arrangement-id))
    )
    (asserts! (is-some (map-get? community-members { member-id: senior-member })) ERR-NOT-FOUND)
    (asserts! (> monthly-cost u0) ERR-INVALID-ID)
    
    (map-set housing-arrangements
      { arrangement-id: arrangement-id }
      {
        senior-member: senior-member,
        younger-member: younger-member,
        housing-unit: housing-unit,
        arrangement-type: arrangement-type,
        monthly-cost: monthly-cost,
        start-date: start-date,
        end-date: none,
        status: "active"
      }
    )
    
    (var-set next-arrangement-id (+ arrangement-id u1))
    (ok arrangement-id)
  )
)

;; Social activity functions
(define-public (create-social-activity
    (title (string-ascii 100))
    (description (string-ascii 300))
    (activity-date uint)
    (location (string-ascii 100))
    (max-participants uint)
    (cost uint)
    (category (string-ascii 30))
  )
  (let
    (
      (activity-id (var-get next-activity-id))
    )
    (asserts! (> max-participants u0) ERR-INVALID-ID)
    
    (map-set social-activities
      { activity-id: activity-id }
      {
        organizer: tx-sender,
        title: title,
        description: description,
        activity-date: activity-date,
        location: location,
        max-participants: max-participants,
        current-participants: u0,
        cost: cost,
        category: category
      }
    )
    
    (var-set next-activity-id (+ activity-id u1))
    (ok activity-id)
  )
)

(define-public (register-for-activity (activity-id uint) (member-id uint))
  (let
    (
      (activity-data (unwrap! (map-get? social-activities { activity-id: activity-id }) ERR-NOT-FOUND))
      (member-data (unwrap! (map-get? community-members { member-id: member-id }) ERR-NOT-FOUND))
    )
    (asserts! (is-eq (get address member-data) tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (< (get current-participants activity-data) (get max-participants activity-data)) ERR-INVALID-STATUS)
    (asserts! (is-none (map-get? activity-participants { activity-id: activity-id, member-id: member-id })) ERR-ALREADY-EXISTS)
    
    (map-set activity-participants
      { activity-id: activity-id, member-id: member-id }
      {
        registration-date: stacks-block-height,
        attendance-status: "registered"
      }
    )
    
    (map-set social-activities
      { activity-id: activity-id }
      (merge activity-data { current-participants: (+ (get current-participants activity-data) u1) })
    )
    
    (ok true)
  )
)

;; Health tracking functions
(define-public (record-health-metric
    (member-id uint)
    (health-metric (string-ascii 30))
    (value uint)
    (unit (string-ascii 20))
    (notes (string-ascii 200))
  )
  (let
    (
      (record-id (var-get next-record-id))
      (member-data (unwrap! (map-get? community-members { member-id: member-id }) ERR-NOT-FOUND))
    )
    (asserts! (is-eq (get address member-data) tx-sender) ERR-NOT-AUTHORIZED)
    
    (map-set health-records
      { member-id: member-id, record-id: record-id }
      {
        health-metric: health-metric,
        value: value,
        unit: unit,
        recorded-date: stacks-block-height,
        recorded-by: tx-sender,
        notes: notes
      }
    )
    
    (var-set next-record-id (+ record-id u1))
    (ok record-id)
  )
)

;; Read-only functions
(define-read-only (get-member-info (member-id uint))
  (map-get? community-members { member-id: member-id })
)

(define-read-only (get-care-service (service-id uint))
  (map-get? care-services { service-id: service-id })
)

(define-read-only (get-care-request (request-id uint))
  (map-get? care-requests { request-id: request-id })
)

(define-read-only (get-housing-arrangement (arrangement-id uint))
  (map-get? housing-arrangements { arrangement-id: arrangement-id })
)

(define-read-only (get-social-activity (activity-id uint))
  (map-get? social-activities { activity-id: activity-id })
)

(define-read-only (get-health-record (member-id uint) (record-id uint))
  (map-get? health-records { member-id: member-id, record-id: record-id })
)

(define-read-only (get-community-stats)
  {
    total-members: (var-get total-members),
    total-care-hours: (var-get total-care-hours),
    next-member-id: (var-get next-member-id),
    next-service-id: (var-get next-service-id),
    next-activity-id: (var-get next-activity-id)
  }
)