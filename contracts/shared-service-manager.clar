;; Shared Service Manager Contract
;; Manages shared services, volunteer networks, and cost-sharing arrangements
;; Coordinates transportation, maintenance, and community resources

;; Error codes
(define-constant ERR-NOT-AUTHORIZED (err u200))
(define-constant ERR-INVALID-ID (err u201))
(define-constant ERR-ALREADY-EXISTS (err u202))
(define-constant ERR-NOT-FOUND (err u203))
(define-constant ERR-INVALID-STATUS (err u204))
(define-constant ERR-INSUFFICIENT-BALANCE (err u205))
(define-constant ERR-INVALID-AMOUNT (err u206))

;; Contract owner
(define-constant CONTRACT-OWNER tx-sender)

;; Data structures
(define-map shared-services
  { service-id: uint }
  {
    name: (string-ascii 50),
    category: (string-ascii 30), ;; "transportation", "maintenance", "utilities", "technology"
    description: (string-ascii 200),
    provider: principal,
    cost-per-use: uint,
    monthly-cost: uint,
    max-users: uint,
    current-users: uint,
    availability: (string-ascii 50),
    status: (string-ascii 15), ;; "active", "maintenance", "unavailable"
    created-at: uint
  }
)

(define-map service-subscriptions
  { service-id: uint, user-id: uint }
  {
    user-address: principal,
    subscription-date: uint,
    usage-count: uint,
    cost-share: uint,
    auto-renew: bool,
    status: (string-ascii 10) ;; "active", "paused", "cancelled"
  }
)

(define-map volunteers
  { volunteer-id: uint }
  {
    address: principal,
    name: (string-ascii 50),
    skills: (string-ascii 200),
    availability: (string-ascii 100),
    rating: uint, ;; 1-5 stars
    total-hours: uint,
    background-check: bool,
    join-date: uint,
    status: (string-ascii 10)
  }
)

(define-map volunteer-assignments
  { assignment-id: uint }
  {
    volunteer-id: uint,
    service-id: uint,
    assigned-to: principal,
    task-description: (string-ascii 300),
    scheduled-date: uint,
    estimated-hours: uint,
    actual-hours: (optional uint),
    completion-status: (string-ascii 15), ;; "assigned", "in-progress", "completed", "cancelled"
    rating: (optional uint),
    notes: (string-ascii 200)
  }
)

(define-map community-resources
  { resource-id: uint }
  {
    name: (string-ascii 50),
    category: (string-ascii 30),
    description: (string-ascii 200),
    location: (string-ascii 100),
    owner: principal,
    rental-cost: uint, ;; per day
    availability-schedule: (string-ascii 100),
    condition: (string-ascii 20),
    last-maintained: uint,
    status: (string-ascii 15)
  }
)

(define-map resource-bookings
  { booking-id: uint }
  {
    resource-id: uint,
    user-id: uint,
    user-address: principal,
    booking-date: uint,
    start-date: uint,
    end-date: uint,
    total-cost: uint,
    deposit: uint,
    status: (string-ascii 15), ;; "pending", "confirmed", "completed", "cancelled"
    special-requests: (string-ascii 200)
  }
)

(define-map cost-sharing-groups
  { group-id: uint }
  {
    name: (string-ascii 50),
    service-type: (string-ascii 30),
    organizer: principal,
    total-cost: uint,
    cost-per-member: uint,
    max-members: uint,
    current-members: uint,
    collection-deadline: uint,
    funds-collected: uint,
    status: (string-ascii 15) ;; "forming", "active", "completed", "cancelled"
  }
)

(define-map group-memberships
  { group-id: uint, member-id: uint }
  {
    member-address: principal,
    contribution: uint,
    payment-status: (string-ascii 10), ;; "pending", "paid", "refunded"
    join-date: uint
  }
)

;; Data variables
(define-data-var next-service-id uint u1)
(define-data-var next-user-id uint u1)
(define-data-var next-volunteer-id uint u1)
(define-data-var next-assignment-id uint u1)
(define-data-var next-resource-id uint u1)
(define-data-var next-booking-id uint u1)
(define-data-var next-group-id uint u1)
(define-data-var total-services uint u0)
(define-data-var total-volunteers uint u0)
(define-data-var platform-fee-rate uint u5) ;; 5% platform fee

;; Service management functions
(define-public (create-shared-service
    (name (string-ascii 50))
    (category (string-ascii 30))
    (description (string-ascii 200))
    (cost-per-use uint)
    (monthly-cost uint)
    (max-users uint)
    (availability (string-ascii 50))
  )
  (let
    (
      (service-id (var-get next-service-id))
    )
    (asserts! (> max-users u0) ERR-INVALID-ID)
    
    (map-set shared-services
      { service-id: service-id }
      {
        name: name,
        category: category,
        description: description,
        provider: tx-sender,
        cost-per-use: cost-per-use,
        monthly-cost: monthly-cost,
        max-users: max-users,
        current-users: u0,
        availability: availability,
        status: "active",
        created-at: stacks-block-height
      }
    )
    
    (var-set next-service-id (+ service-id u1))
    (var-set total-services (+ (var-get total-services) u1))
    (ok service-id)
  )
)

(define-public (subscribe-to-service (service-id uint) (user-id uint))
  (let
    (
      (service-data (unwrap! (map-get? shared-services { service-id: service-id }) ERR-NOT-FOUND))
    )
    (asserts! (is-eq (get status service-data) "active") ERR-INVALID-STATUS)
    (asserts! (< (get current-users service-data) (get max-users service-data)) ERR-INVALID-STATUS)
    (asserts! (is-none (map-get? service-subscriptions { service-id: service-id, user-id: user-id })) ERR-ALREADY-EXISTS)
    
    (let
      (
        (cost-share (/ (get monthly-cost service-data) (get max-users service-data)))
      )
      
      (map-set service-subscriptions
        { service-id: service-id, user-id: user-id }
        {
          user-address: tx-sender,
          subscription-date: stacks-block-height,
          usage-count: u0,
          cost-share: cost-share,
          auto-renew: true,
          status: "active"
        }
      )
      
      (map-set shared-services
        { service-id: service-id }
        (merge service-data { current-users: (+ (get current-users service-data) u1) })
      )
      
      (ok true)
    )
  )
)

;; Volunteer management functions
(define-public (register-volunteer
    (name (string-ascii 50))
    (skills (string-ascii 200))
    (availability (string-ascii 100))
    (background-check bool)
  )
  (let
    (
      (volunteer-id (var-get next-volunteer-id))
    )
    (map-set volunteers
      { volunteer-id: volunteer-id }
      {
        address: tx-sender,
        name: name,
        skills: skills,
        availability: availability,
        rating: u5,
        total-hours: u0,
        background-check: background-check,
        join-date: stacks-block-height,
        status: "active"
      }
    )
    
    (var-set next-volunteer-id (+ volunteer-id u1))
    (var-set total-volunteers (+ (var-get total-volunteers) u1))
    (ok volunteer-id)
  )
)

(define-public (create-volunteer-assignment
    (volunteer-id uint)
    (service-id uint)
    (assigned-to principal)
    (task-description (string-ascii 300))
    (scheduled-date uint)
    (estimated-hours uint)
  )
  (let
    (
      (assignment-id (var-get next-assignment-id))
    )
    (asserts! (is-some (map-get? volunteers { volunteer-id: volunteer-id })) ERR-NOT-FOUND)
    (asserts! (is-some (map-get? shared-services { service-id: service-id })) ERR-NOT-FOUND)
    (asserts! (> estimated-hours u0) ERR-INVALID-ID)
    
    (map-set volunteer-assignments
      { assignment-id: assignment-id }
      {
        volunteer-id: volunteer-id,
        service-id: service-id,
        assigned-to: assigned-to,
        task-description: task-description,
        scheduled-date: scheduled-date,
        estimated-hours: estimated-hours,
        actual-hours: none,
        completion-status: "assigned",
        rating: none,
        notes: ""
      }
    )
    
    (var-set next-assignment-id (+ assignment-id u1))
    (ok assignment-id)
  )
)

(define-public (complete-assignment
    (assignment-id uint)
    (actual-hours uint)
    (rating uint)
    (notes (string-ascii 200))
  )
  (let
    (
      (assignment-data (unwrap! (map-get? volunteer-assignments { assignment-id: assignment-id }) ERR-NOT-FOUND))
      (volunteer-data (unwrap! (map-get? volunteers { volunteer-id: (get volunteer-id assignment-data) }) ERR-NOT-FOUND))
    )
    (asserts! (is-eq (get address volunteer-data) tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get completion-status assignment-data) "assigned") ERR-INVALID-STATUS)
    (asserts! (<= rating u5) ERR-INVALID-ID)
    
    (map-set volunteer-assignments
      { assignment-id: assignment-id }
      (merge assignment-data {
        actual-hours: (some actual-hours),
        completion-status: "completed",
        rating: (some rating),
        notes: notes
      })
    )
    
    (map-set volunteers
      { volunteer-id: (get volunteer-id assignment-data) }
      (merge volunteer-data {
        total-hours: (+ (get total-hours volunteer-data) actual-hours)
      })
    )
    
    (ok true)
  )
)

;; Resource management functions
(define-public (add-community-resource
    (name (string-ascii 50))
    (category (string-ascii 30))
    (description (string-ascii 200))
    (location (string-ascii 100))
    (rental-cost uint)
    (availability-schedule (string-ascii 100))
    (condition (string-ascii 20))
  )
  (let
    (
      (resource-id (var-get next-resource-id))
    )
    (map-set community-resources
      { resource-id: resource-id }
      {
        name: name,
        category: category,
        description: description,
        location: location,
        owner: tx-sender,
        rental-cost: rental-cost,
        availability-schedule: availability-schedule,
        condition: condition,
        last-maintained: stacks-block-height,
        status: "available"
      }
    )
    
    (var-set next-resource-id (+ resource-id u1))
    (ok resource-id)
  )
)

(define-public (book-resource
    (resource-id uint)
    (user-id uint)
    (start-date uint)
    (end-date uint)
    (deposit uint)
    (special-requests (string-ascii 200))
  )
  (let
    (
      (booking-id (var-get next-booking-id))
      (resource-data (unwrap! (map-get? community-resources { resource-id: resource-id }) ERR-NOT-FOUND))
      (days-booked (- end-date start-date))
      (total-cost (* (get rental-cost resource-data) days-booked))
    )
    (asserts! (is-eq (get status resource-data) "available") ERR-INVALID-STATUS)
    (asserts! (< start-date end-date) ERR-INVALID-ID)
    (asserts! (>= deposit (/ total-cost u2)) ERR-INSUFFICIENT-BALANCE) ;; 50% deposit required
    
    (map-set resource-bookings
      { booking-id: booking-id }
      {
        resource-id: resource-id,
        user-id: user-id,
        user-address: tx-sender,
        booking-date: stacks-block-height,
        start-date: start-date,
        end-date: end-date,
        total-cost: total-cost,
        deposit: deposit,
        status: "pending",
        special-requests: special-requests
      }
    )
    
    (var-set next-booking-id (+ booking-id u1))
    (ok booking-id)
  )
)

;; Cost-sharing functions
(define-public (create-cost-sharing-group
    (name (string-ascii 50))
    (service-type (string-ascii 30))
    (total-cost uint)
    (max-members uint)
    (collection-deadline uint)
  )
  (let
    (
      (group-id (var-get next-group-id))
      (cost-per-member (/ total-cost max-members))
    )
    (asserts! (> total-cost u0) ERR-INVALID-AMOUNT)
    (asserts! (> max-members u1) ERR-INVALID-ID)
    
    (map-set cost-sharing-groups
      { group-id: group-id }
      {
        name: name,
        service-type: service-type,
        organizer: tx-sender,
        total-cost: total-cost,
        cost-per-member: cost-per-member,
        max-members: max-members,
        current-members: u0,
        collection-deadline: collection-deadline,
        funds-collected: u0,
        status: "forming"
      }
    )
    
    (var-set next-group-id (+ group-id u1))
    (ok group-id)
  )
)

(define-public (join-cost-sharing-group (group-id uint) (member-id uint) (contribution uint))
  (let
    (
      (group-data (unwrap! (map-get? cost-sharing-groups { group-id: group-id }) ERR-NOT-FOUND))
    )
    (asserts! (is-eq (get status group-data) "forming") ERR-INVALID-STATUS)
    (asserts! (< (get current-members group-data) (get max-members group-data)) ERR-INVALID-STATUS)
    (asserts! (>= contribution (get cost-per-member group-data)) ERR-INSUFFICIENT-BALANCE)
    (asserts! (is-none (map-get? group-memberships { group-id: group-id, member-id: member-id })) ERR-ALREADY-EXISTS)
    
    (map-set group-memberships
      { group-id: group-id, member-id: member-id }
      {
        member-address: tx-sender,
        contribution: contribution,
        payment-status: "paid",
        join-date: stacks-block-height
      }
    )
    
    (map-set cost-sharing-groups
      { group-id: group-id }
      (merge group-data {
        current-members: (+ (get current-members group-data) u1),
        funds-collected: (+ (get funds-collected group-data) contribution)
      })
    )
    
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-shared-service (service-id uint))
  (map-get? shared-services { service-id: service-id })
)

(define-read-only (get-service-subscription (service-id uint) (user-id uint))
  (map-get? service-subscriptions { service-id: service-id, user-id: user-id })
)

(define-read-only (get-volunteer (volunteer-id uint))
  (map-get? volunteers { volunteer-id: volunteer-id })
)

(define-read-only (get-volunteer-assignment (assignment-id uint))
  (map-get? volunteer-assignments { assignment-id: assignment-id })
)

(define-read-only (get-community-resource (resource-id uint))
  (map-get? community-resources { resource-id: resource-id })
)

(define-read-only (get-resource-booking (booking-id uint))
  (map-get? resource-bookings { booking-id: booking-id })
)

(define-read-only (get-cost-sharing-group (group-id uint))
  (map-get? cost-sharing-groups { group-id: group-id })
)

(define-read-only (get-group-membership (group-id uint) (member-id uint))
  (map-get? group-memberships { group-id: group-id, member-id: member-id })
)

(define-read-only (get-platform-stats)
  {
    total-services: (var-get total-services),
    total-volunteers: (var-get total-volunteers),
    platform-fee-rate: (var-get platform-fee-rate),
    next-service-id: (var-get next-service-id),
    next-volunteer-id: (var-get next-volunteer-id),
    next-group-id: (var-get next-group-id)
  }
)

;; title: shared-service-manager
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

