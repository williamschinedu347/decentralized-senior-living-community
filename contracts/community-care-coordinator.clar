;; Community Care Coordinator Smart Contract
;; Coordinate care services and mutual support among seniors, manage intergenerational
;; housing arrangements, facilitate social activities, track health outcomes, and ensure community well-being

;; Constants
(define-constant ERR-NOT-AUTHORIZED (err u1))
(define-constant ERR-RESIDENT-NOT-FOUND (err u2))
(define-constant ERR-SERVICE-NOT-FOUND (err u3))
(define-constant ERR-ALREADY-EXISTS (err u4))
(define-constant ERR-INVALID-STATUS (err u5))
(define-constant ERR-INSUFFICIENT-BALANCE (err u6))
(define-constant ERR-INVALID-REQUEST (err u7))
(define-constant ERR-CAPACITY-EXCEEDED (err u8))
(define-constant ERR-INVALID-TIME (err u9))
(define-constant ERR-NOT-ELIGIBLE (err u10))

(define-constant CONTRACT-OWNER tx-sender)
(define-constant MAX-RESIDENTS u500)
(define-constant MAX-CARE-PROVIDERS u100)
(define-constant MAX-SERVICES-PER-RESIDENT u20)
(define-constant MIN-CARE-RATING u1)
(define-constant MAX-CARE-RATING u10)

;; Data Maps and Variables

;; Resident profiles and health information
(define-map residents
  { resident-id: principal }
  {
    name: (string-ascii 100),
    age: uint,
    contact-info: (string-ascii 200),
    health-status: (string-ascii 20), ;; excellent, good, fair, poor, critical
    care-level-needed: uint, ;; 1-5 scale
    emergency-contacts: (list 3 (string-ascii 100)),
    medical-conditions: (list 5 (string-ascii 50)),
    mobility-level: uint, ;; 1-5 scale
    dietary-restrictions: (list 5 (string-ascii 30)),
    preferred-activities: (list 10 (string-ascii 30)),
    housing-arrangement: (string-ascii 50),
    care-plan-updated: uint,
    community-participation-score: uint
  })

;; Care providers and their capabilities
(define-map care-providers
  { provider-id: principal }
  {
    name: (string-ascii 100),
    provider-type: (string-ascii 30), ;; nurse, aide, companion, therapist, volunteer
    specializations: (list 5 (string-ascii 50)),
    availability-schedule: (list 7 uint), ;; hours available each day
    certifications: (list 5 (string-ascii 50)),
    experience-years: uint,
    rating: uint, ;; 1-10 scale
    total-care-hours: uint,
    active-status: bool,
    emergency-availability: bool,
    service-area: (string-ascii 100)
  })

;; Care services and requests
(define-map care-services
  { service-id: uint }
  {
    resident: principal,
    provider: principal,
    service-type: (string-ascii 30), ;; medical, personal, companion, transport, meal
    description: (string-ascii 300),
    urgency-level: uint, ;; 1-5 scale
    scheduled-time: uint,
    duration-hours: uint,
    status: (string-ascii 20), ;; requested, scheduled, in-progress, completed, cancelled
    care-notes: (string-ascii 500),
    resident-satisfaction: uint, ;; 1-10 scale
    cost: uint,
    recurring: bool,
    next-occurrence: uint
  })

;; Housing arrangements and intergenerational connections
(define-map housing-arrangements
  { arrangement-id: uint }
  {
    senior-resident: principal,
    housing-type: (string-ascii 30), ;; independent, assisted, shared, intergenerational
    co-residents: (list 3 principal),
    housing-address: (string-ascii 150),
    monthly-cost: uint,
    shared-expenses: uint,
    arrangement-date: uint,
    satisfaction-score: uint,
    safety-features: (list 10 (string-ascii 30)),
    accessibility-rating: uint,
    community-integration: uint
  })

;; Social activities and community events
(define-map social-activities
  { activity-id: uint }
  {
    activity-name: (string-ascii 100),
    description: (string-ascii 300),
    organizer: principal,
    activity-type: (string-ascii 30), ;; fitness, social, educational, cultural, therapeutic
    scheduled-time: uint,
    duration-hours: uint,
    location: (string-ascii 100),
    max-participants: uint,
    participants: (list 50 principal),
    age-group-focus: (string-ascii 20),
    accessibility-requirements: (list 5 (string-ascii 30)),
    cost-per-person: uint,
    status: (string-ascii 20), ;; planned, active, completed, cancelled
    feedback-scores: (list 50 uint)
  })

;; Health tracking and outcomes
(define-map health-records
  { resident: principal, record-id: uint }
  {
    health-metric: (string-ascii 30), ;; weight, blood-pressure, mood, mobility, cognitive
    measurement-value: uint,
    measurement-unit: (string-ascii 20),
    recorded-by: principal,
    timestamp: uint,
    notes: (string-ascii 200),
    trend-direction: (string-ascii 10), ;; improving, stable, declining
    alert-level: uint, ;; 1-5 scale
    follow-up-required: bool
  })

;; Community wellness metrics
(define-map community-metrics
  { metric-type: (string-ascii 30) }
  {
    current-value: uint,
    target-value: uint,
    measurement-period: (string-ascii 20), ;; daily, weekly, monthly, yearly
    last-updated: uint,
    trend: (string-ascii 10), ;; up, down, stable
    contributing-factors: (list 5 (string-ascii 50))
  })

;; Counter variables
(define-data-var next-service-id uint u1)
(define-data-var next-arrangement-id uint u1)
(define-data-var next-activity-id uint u1)
(define-data-var next-record-id uint u1)
(define-data-var total-residents uint u0)
(define-data-var total-providers uint u0)
(define-data-var community-wellness-score uint u75) ;; out of 100

;; Authorization lists
(define-data-var care-coordinators (list 10 principal) (list CONTRACT-OWNER))
(define-data-var health-monitors (list 5 principal) (list))
(define-data-var activity-organizers (list 20 principal) (list))

;; Private Functions

(define-private (is-care-coordinator (user principal))
  (is-some (index-of (var-get care-coordinators) user)))

(define-private (is-health-monitor (user principal))
  (is-some (index-of (var-get health-monitors) user)))

(define-private (is-activity-organizer (user principal))
  (is-some (index-of (var-get activity-organizers) user)))

(define-private (is-resident-registered (resident principal))
  (is-some (map-get? residents { resident-id: resident })))

(define-private (is-provider-registered (provider principal))
  (is-some (map-get? care-providers { provider-id: provider })))

(define-private (calculate-care-urgency-score (urgency uint) (health-status (string-ascii 20)))
  (let (
    (base-score urgency)
    (health-modifier (if (is-eq health-status "critical") u3
                    (if (is-eq health-status "poor") u2
                    (if (is-eq health-status "fair") u1 u0))))
  )
    (+ base-score health-modifier)))

(define-private (update-community-wellness)
  (let (
    (total-residents-count (var-get total-residents))
    (active-services u0) ;; Simplified - would count active services in real implementation
    (satisfaction-average u0) ;; Would calculate average satisfaction
    (health-improvement-rate u0) ;; Would track health improvements
  )
    (if (> total-residents-count u0)
      (var-set community-wellness-score
        (+ u50 (/ (* satisfaction-average u30) u100) (/ (* health-improvement-rate u20) u100)))
      (var-set community-wellness-score u75))))

(define-private (validate-care-request (resident principal) (provider principal) (urgency uint))
  (and
    (is-resident-registered resident)
    (is-provider-registered provider)
    (and (>= urgency u1) (<= urgency u5))))

;; Public Functions

;; Resident Management Functions

(define-public (register-resident (name (string-ascii 100))
                                (age uint)
                                (contact-info (string-ascii 200))
                                (health-status (string-ascii 20))
                                (care-level uint)
                                (emergency-contacts (list 3 (string-ascii 100)))
                                (medical-conditions (list 5 (string-ascii 50)))
                                (mobility-level uint))
  (let (
    (resident-id tx-sender)
  )
    (asserts! (< (var-get total-residents) MAX-RESIDENTS) ERR-CAPACITY-EXCEEDED)
    (asserts! (is-none (map-get? residents { resident-id: resident-id })) ERR-ALREADY-EXISTS)
    (asserts! (and (>= age u50) (<= age u120)) ERR-INVALID-REQUEST)
    (asserts! (and (>= care-level u1) (<= care-level u5)) ERR-INVALID-REQUEST)
    (asserts! (and (>= mobility-level u1) (<= mobility-level u5)) ERR-INVALID-REQUEST)
    
    (map-set residents
      { resident-id: resident-id }
      {
        name: name,
        age: age,
        contact-info: contact-info,
        health-status: health-status,
        care-level-needed: care-level,
        emergency-contacts: emergency-contacts,
        medical-conditions: medical-conditions,
        mobility-level: mobility-level,
        dietary-restrictions: (list),
        preferred-activities: (list),
        housing-arrangement: "independent",
        care-plan-updated: stacks-block-height,
        community-participation-score: u50
      })
    
    (var-set total-residents (+ (var-get total-residents) u1))
    (ok resident-id)))

(define-public (register-care-provider (name (string-ascii 100))
                                     (provider-type (string-ascii 30))
                                     (specializations (list 5 (string-ascii 50)))
                                     (availability (list 7 uint))
                                     (certifications (list 5 (string-ascii 50)))
                                     (experience-years uint)
                                     (service-area (string-ascii 100)))
  (let (
    (provider-id tx-sender)
  )
    (asserts! (< (var-get total-providers) MAX-CARE-PROVIDERS) ERR-CAPACITY-EXCEEDED)
    (asserts! (is-none (map-get? care-providers { provider-id: provider-id })) ERR-ALREADY-EXISTS)
    
    (map-set care-providers
      { provider-id: provider-id }
      {
        name: name,
        provider-type: provider-type,
        specializations: specializations,
        availability-schedule: availability,
        certifications: certifications,
        experience-years: experience-years,
        rating: u5, ;; starting rating
        total-care-hours: u0,
        active-status: true,
        emergency-availability: false,
        service-area: service-area
      })
    
    (var-set total-providers (+ (var-get total-providers) u1))
    (ok provider-id)))

;; Care Service Functions

(define-public (request-care-service (provider principal)
                                   (service-type (string-ascii 30))
                                   (description (string-ascii 300))
                                   (urgency-level uint)
                                   (scheduled-time uint)
                                   (duration-hours uint))
  (let (
    (service-id (var-get next-service-id))
    (resident tx-sender)
  )
    (asserts! (validate-care-request resident provider urgency-level) ERR-INVALID-REQUEST)
    (asserts! (and (>= duration-hours u1) (<= duration-hours u24)) ERR-INVALID-TIME)
    
    (map-set care-services
      { service-id: service-id }
      {
        resident: resident,
        provider: provider,
        service-type: service-type,
        description: description,
        urgency-level: urgency-level,
        scheduled-time: scheduled-time,
        duration-hours: duration-hours,
        status: "requested",
        care-notes: "",
        resident-satisfaction: u0,
        cost: (* duration-hours u50), ;; $50 per hour simplified
        recurring: false,
        next-occurrence: u0
      })
    
    (var-set next-service-id (+ service-id u1))
    (ok service-id)))

(define-public (accept-care-service (service-id uint))
  (let (
    (service-data (unwrap! (map-get? care-services { service-id: service-id }) ERR-SERVICE-NOT-FOUND))
    (provider tx-sender)
  )
    (asserts! (is-eq provider (get provider service-data)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status service-data) "requested") ERR-INVALID-STATUS)
    
    (map-set care-services
      { service-id: service-id }
      (merge service-data { status: "scheduled" }))
    
    (ok true)))

(define-public (complete-care-service (service-id uint)
                                    (care-notes (string-ascii 500)))
  (let (
    (service-data (unwrap! (map-get? care-services { service-id: service-id }) ERR-SERVICE-NOT-FOUND))
    (provider tx-sender)
  )
    (asserts! (is-eq provider (get provider service-data)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status service-data) "scheduled") ERR-INVALID-STATUS)
    
    (map-set care-services
      { service-id: service-id }
      (merge service-data 
        {
          status: "completed",
          care-notes: care-notes
        }))
    
    ;; Update provider total hours
    (match (map-get? care-providers { provider-id: provider })
      provider-data
        (map-set care-providers
          { provider-id: provider }
          (merge provider-data
            { total-care-hours: (+ (get total-care-hours provider-data) (get duration-hours service-data)) }))
      false)
    
    (ok true)))

;; Housing Arrangement Functions

(define-public (create-housing-arrangement (housing-type (string-ascii 30))
                                         (co-residents (list 3 principal))
                                         (housing-address (string-ascii 150))
                                         (monthly-cost uint)
                                         (safety-features (list 10 (string-ascii 30))))
  (let (
    (arrangement-id (var-get next-arrangement-id))
    (senior-resident tx-sender)
  )
    (asserts! (is-resident-registered senior-resident) ERR-RESIDENT-NOT-FOUND)
    
    (map-set housing-arrangements
      { arrangement-id: arrangement-id }
      {
        senior-resident: senior-resident,
        housing-type: housing-type,
        co-residents: co-residents,
        housing-address: housing-address,
        monthly-cost: monthly-cost,
        shared-expenses: u0,
        arrangement-date: stacks-block-height,
        satisfaction-score: u50,
        safety-features: safety-features,
        accessibility-rating: u5,
        community-integration: u50
      })
    
    (var-set next-arrangement-id (+ arrangement-id u1))
    (ok arrangement-id)))

;; Social Activity Functions

(define-public (create-social-activity (activity-name (string-ascii 100))
                                     (description (string-ascii 300))
                                     (activity-type (string-ascii 30))
                                     (scheduled-time uint)
                                     (duration-hours uint)
                                     (location (string-ascii 100))
                                     (max-participants uint))
  (let (
    (activity-id (var-get next-activity-id))
    (organizer tx-sender)
  )
    (asserts! (or (is-activity-organizer organizer) (is-resident-registered organizer)) ERR-NOT-AUTHORIZED)
    (asserts! (and (>= max-participants u1) (<= max-participants u50)) ERR-INVALID-REQUEST)
    
    (map-set social-activities
      { activity-id: activity-id }
      {
        activity-name: activity-name,
        description: description,
        organizer: organizer,
        activity-type: activity-type,
        scheduled-time: scheduled-time,
        duration-hours: duration-hours,
        location: location,
        max-participants: max-participants,
        participants: (list),
        age-group-focus: "senior",
        accessibility-requirements: (list),
        cost-per-person: u0,
        status: "planned",
        feedback-scores: (list)
      })
    
    (var-set next-activity-id (+ activity-id u1))
    (ok activity-id)))

(define-public (join-activity (activity-id uint))
  (let (
    (activity-data (unwrap! (map-get? social-activities { activity-id: activity-id }) ERR-SERVICE-NOT-FOUND))
    (participant tx-sender)
    (current-participants (get participants activity-data))
  )
    (asserts! (is-resident-registered participant) ERR-NOT-AUTHORIZED)
    (asserts! (< (len current-participants) (get max-participants activity-data)) ERR-CAPACITY-EXCEEDED)
    (asserts! (is-none (index-of current-participants participant)) ERR-ALREADY-EXISTS)
    
    (map-set social-activities
      { activity-id: activity-id }
      (merge activity-data
        { participants: (unwrap! (as-max-len? (append current-participants participant) u50) ERR-CAPACITY-EXCEEDED) }))
    
    (ok true)))

;; Health Tracking Functions

(define-public (record-health-metric (resident principal)
                                   (health-metric (string-ascii 30))
                                   (measurement-value uint)
                                   (measurement-unit (string-ascii 20))
                                   (notes (string-ascii 200)))
  (let (
    (record-id (var-get next-record-id))
    (recorder tx-sender)
  )
    (asserts! (or (is-health-monitor recorder) (is-eq recorder resident) (is-care-coordinator recorder)) ERR-NOT-AUTHORIZED)
    (asserts! (is-resident-registered resident) ERR-RESIDENT-NOT-FOUND)
    
    (map-set health-records
      { resident: resident, record-id: record-id }
      {
        health-metric: health-metric,
        measurement-value: measurement-value,
        measurement-unit: measurement-unit,
        recorded-by: recorder,
        timestamp: stacks-block-height,
        notes: notes,
        trend-direction: "stable",
        alert-level: u1,
        follow-up-required: false
      })
    
    (var-set next-record-id (+ record-id u1))
    (ok record-id)))

;; Read-only Functions

(define-read-only (get-resident-info (resident principal))
  (map-get? residents { resident-id: resident }))

(define-read-only (get-care-provider-info (provider principal))
  (map-get? care-providers { provider-id: provider }))

(define-read-only (get-service-details (service-id uint))
  (map-get? care-services { service-id: service-id }))

(define-read-only (get-housing-arrangement (arrangement-id uint))
  (map-get? housing-arrangements { arrangement-id: arrangement-id }))

(define-read-only (get-activity-details (activity-id uint))
  (map-get? social-activities { activity-id: activity-id }))

(define-read-only (get-community-stats)
  {
    total-residents: (var-get total-residents),
    total-providers: (var-get total-providers),
    total-services: (- (var-get next-service-id) u1),
    total-activities: (- (var-get next-activity-id) u1),
    wellness-score: (var-get community-wellness-score)
  })

(define-read-only (is-user-coordinator (user principal))
  (is-care-coordinator user))

