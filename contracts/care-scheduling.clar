;; care-scheduling
;; Schedule and track pet care activities and appointments

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u400))
(define-constant ERR_INVALID_APPOINTMENT (err u401))
(define-constant ERR_APPOINTMENT_NOT_FOUND (err u402))
(define-constant ERR_CAREGIVER_UNAVAILABLE (err u403))
(define-constant ERR_APPOINTMENT_CONFLICT (err u404))
(define-constant ERR_INVALID_STATUS (err u405))
(define-constant ERR_PAYMENT_REQUIRED (err u406))
(define-constant ERR_ALREADY_COMPLETED (err u407))

;; data vars
(define-data-var appointment-counter uint u0)
(define-data-var emergency-multiplier uint u150) ;; 1.5x rate for emergency care
(define-data-var platform-fee-rate uint u5) ;; 5% platform fee

;; data maps
(define-map appointments
  uint
  {
    owner: principal,
    caregiver: principal,
    pet-names: (list 5 (string-utf8 50)),
    service-type: (string-ascii 30), ;; walking, feeding, overnight, emergency
    start-time: uint,
    end-time: uint,
    location: (string-utf8 200),
    special-instructions: (string-utf8 500),
    hourly-rate: uint,
    total-cost: uint,
    status: (string-ascii 20), ;; pending, confirmed, in-progress, completed, cancelled
    is-emergency: bool,
    created-at: uint,
    confirmed-at: uint,
    completed-at: uint
  }
)

(define-map appointment-payments
  uint ;; appointment-id
  {
    amount-due: uint,
    amount-paid: uint,
    platform-fee: uint,
    caregiver-payment: uint,
    payment-status: (string-ascii 20), ;; pending, paid, released, disputed
    escrow-block: uint
  }
)

(define-map caregiver-schedules
  { caregiver: principal, date: uint }
  {
    time-slots: (list 24 bool), ;; hourly availability for the day
    booked-appointments: (list 10 uint)
  }
)

(define-map service-completion
  uint ;; appointment-id
  {
    completion-notes: (string-utf8 500),
    photos-hash: (optional (buff 32)),
    completion-time: uint,
    owner-confirmed: bool,
    issues-reported: bool,
    issue-description: (string-utf8 300)
  }
)

(define-map emergency-requests
  uint ;; appointment-id
  {
    urgency-level: uint, ;; 1-3 (low, medium, high)
    situation-description: (string-utf8 500),
    owner-location: (string-utf8 200),
    contact-number: (string-utf8 50),
    requested-services: (list 5 (string-ascii 30)),
    response-deadline: uint
  }
)

;; public functions

;; Book a regular appointment
(define-public (book-appointment
  (caregiver principal)
  (pet-names (list 5 (string-utf8 50)))
  (service-type (string-ascii 30))
  (start-time uint)
  (end-time uint)
  (location (string-utf8 200))
  (special-instructions (string-utf8 500)))
  (let (
    (appointment-id (+ (var-get appointment-counter) u1))
    (duration-hours (/ (- end-time start-time) u3600)) ;; assuming timestamps in seconds
    ;; This would normally fetch from caregiver contract
    (hourly-rate u20) ;; placeholder rate
    (total-cost (* duration-hours hourly-rate))
    (platform-fee (/ (* total-cost (var-get platform-fee-rate)) u100))
  )
    (asserts! (> end-time start-time) ERR_INVALID_APPOINTMENT)
    (asserts! (> (len pet-names) u0) ERR_INVALID_APPOINTMENT)
    (asserts! (> start-time stacks-block-height) ERR_INVALID_APPOINTMENT)
    
    ;; Create appointment
    (map-set appointments appointment-id {
      owner: tx-sender,
      caregiver: caregiver,
      pet-names: pet-names,
      service-type: service-type,
      start-time: start-time,
      end-time: end-time,
      location: location,
      special-instructions: special-instructions,
      hourly-rate: hourly-rate,
      total-cost: total-cost,
      status: "pending",
      is-emergency: false,
      created-at: stacks-block-height,
      confirmed-at: u0,
      completed-at: u0
    })
    
    ;; Set up payment record
    (map-set appointment-payments appointment-id {
      amount-due: total-cost,
      amount-paid: u0,
      platform-fee: platform-fee,
      caregiver-payment: (- total-cost platform-fee),
      payment-status: "pending",
      escrow-block: u0
    })
    
    (var-set appointment-counter appointment-id)
    (ok appointment-id)
  )
)

;; Book emergency care
(define-public (book-emergency-care
  (urgency-level uint)
  (situation-description (string-utf8 500))
  (owner-location (string-utf8 200))
  (contact-number (string-utf8 50))
  (requested-services (list 5 (string-ascii 30))))
  (let (
    (appointment-id (+ (var-get appointment-counter) u1))
    (base-rate u20)
    (emergency-rate (/ (* base-rate (var-get emergency-multiplier)) u100))
    (response-deadline (+ stacks-block-height u6)) ;; 6 blocks = ~1 hour response time
  )
    (asserts! (and (> urgency-level u0) (<= urgency-level u3)) ERR_INVALID_APPOINTMENT)
    
    ;; Create emergency appointment with placeholder caregiver
    (map-set appointments appointment-id {
      owner: tx-sender,
      caregiver: tx-sender, ;; will be updated when caregiver accepts
      pet-names: (list),
      service-type: "emergency",
      start-time: stacks-block-height,
      end-time: (+ stacks-block-height u14400), ;; 4 hours default
      location: owner-location,
      special-instructions: situation-description,
      hourly-rate: emergency-rate,
      total-cost: (* emergency-rate u4), ;; 4 hours default
      status: "pending",
      is-emergency: true,
      created-at: stacks-block-height,
      confirmed-at: u0,
      completed-at: u0
    })
    
    ;; Create emergency request details
    (map-set emergency-requests appointment-id {
      urgency-level: urgency-level,
      situation-description: situation-description,
      owner-location: owner-location,
      contact-number: contact-number,
      requested-services: requested-services,
      response-deadline: response-deadline
    })
    
    (var-set appointment-counter appointment-id)
    (ok appointment-id)
  )
)

;; Caregiver confirms appointment
(define-public (confirm-appointment (appointment-id uint))
  (let (
    (appointment (unwrap! (map-get? appointments appointment-id) ERR_APPOINTMENT_NOT_FOUND))
  )
    (asserts! (is-eq tx-sender (get caregiver appointment)) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get status appointment) "pending") ERR_INVALID_STATUS)
    
    (map-set appointments appointment-id
      (merge appointment {
        status: "confirmed",
        confirmed-at: stacks-block-height
      })
    )
    
    (ok true)
  )
)

;; Start service (caregiver checks in)
(define-public (start-service (appointment-id uint))
  (let (
    (appointment (unwrap! (map-get? appointments appointment-id) ERR_APPOINTMENT_NOT_FOUND))
  )
    (asserts! (is-eq tx-sender (get caregiver appointment)) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get status appointment) "confirmed") ERR_INVALID_STATUS)
    (asserts! (<= (get start-time appointment) stacks-block-height) ERR_INVALID_APPOINTMENT)
    
    (map-set appointments appointment-id
      (merge appointment { status: "in-progress" })
    )
    
    (ok true)
  )
)

;; Complete service
(define-public (complete-service
  (appointment-id uint)
  (completion-notes (string-utf8 500))
  (photos-hash (optional (buff 32))))
  (let (
    (appointment (unwrap! (map-get? appointments appointment-id) ERR_APPOINTMENT_NOT_FOUND))
  )
    (asserts! (is-eq tx-sender (get caregiver appointment)) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get status appointment) "in-progress") ERR_INVALID_STATUS)
    
    ;; Update appointment status
    (map-set appointments appointment-id
      (merge appointment {
        status: "completed",
        completed-at: stacks-block-height
      })
    )
    
    ;; Record completion details
    (map-set service-completion appointment-id {
      completion-notes: completion-notes,
      photos-hash: photos-hash,
      completion-time: stacks-block-height,
      owner-confirmed: false,
      issues-reported: false,
      issue-description: u""
    })
    
    (ok true)
  )
)

;; Owner confirms service completion
(define-public (confirm-completion (appointment-id uint))
  (let (
    (appointment (unwrap! (map-get? appointments appointment-id) ERR_APPOINTMENT_NOT_FOUND))
    (completion (unwrap! (map-get? service-completion appointment-id) ERR_APPOINTMENT_NOT_FOUND))
  )
    (asserts! (is-eq tx-sender (get owner appointment)) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get status appointment) "completed") ERR_INVALID_STATUS)
    
    (map-set service-completion appointment-id
      (merge completion { owner-confirmed: true })
    )
    
    ;; Release payment to caregiver
    (release-payment appointment-id)
  )
)

;; Report issues with service
(define-public (report-issue
  (appointment-id uint)
  (issue-description (string-utf8 300)))
  (let (
    (appointment (unwrap! (map-get? appointments appointment-id) ERR_APPOINTMENT_NOT_FOUND))
    (completion (unwrap! (map-get? service-completion appointment-id) ERR_APPOINTMENT_NOT_FOUND))
  )
    (asserts! (is-eq tx-sender (get owner appointment)) ERR_NOT_AUTHORIZED)
    
    (map-set service-completion appointment-id
      (merge completion {
        issues-reported: true,
        issue-description: issue-description
      })
    )
    
    (ok true)
  )
)

;; Cancel appointment
(define-public (cancel-appointment (appointment-id uint) (reason (string-utf8 200)))
  (let (
    (appointment (unwrap! (map-get? appointments appointment-id) ERR_APPOINTMENT_NOT_FOUND))
  )
    (asserts! 
      (or 
        (is-eq tx-sender (get owner appointment))
        (is-eq tx-sender (get caregiver appointment))
      )
      ERR_NOT_AUTHORIZED
    )
    (asserts! 
      (or 
        (is-eq (get status appointment) "pending")
        (is-eq (get status appointment) "confirmed")
      )
      ERR_INVALID_STATUS
    )
    
    (map-set appointments appointment-id
      (merge appointment { status: "cancelled" })
    )
    
    (ok true)
  )
)

;; read only functions

;; Get appointment details
(define-read-only (get-appointment (appointment-id uint))
  (map-get? appointments appointment-id)
)

;; Get appointment payment info
(define-read-only (get-payment-info (appointment-id uint))
  (map-get? appointment-payments appointment-id)
)

;; Get service completion details
(define-read-only (get-completion-details (appointment-id uint))
  (map-get? service-completion appointment-id)
)

;; Get emergency request details
(define-read-only (get-emergency-details (appointment-id uint))
  (map-get? emergency-requests appointment-id)
)

;; Get caregiver schedule for a date
(define-read-only (get-caregiver-schedule (caregiver principal) (date uint))
  (map-get? caregiver-schedules { caregiver: caregiver, date: date })
)

;; Get appointment count
(define-read-only (get-appointment-count)
  (var-get appointment-counter)
)

;; Check if appointment is active
(define-read-only (is-appointment-active (appointment-id uint))
  (match (map-get? appointments appointment-id)
    appointment
      (or
        (is-eq (get status appointment) "confirmed")
        (is-eq (get status appointment) "in-progress")
      )
    false
  )
)

;; private functions

;; Release payment to caregiver
(define-private (release-payment (appointment-id uint))
  (let (
    (payment-info (unwrap-panic (map-get? appointment-payments appointment-id)))
  )
    (map-set appointment-payments appointment-id
      (merge payment-info { payment-status: "released" })
    )
    ;; In a real implementation, this would transfer tokens
    (ok (get caregiver-payment payment-info))
  )
)

;; Calculate service cost based on duration and rate
(define-private (calculate-service-cost (duration-hours uint) (hourly-rate uint) (is-emergency bool))
  (let (
    (base-cost (* duration-hours hourly-rate))
  )
    (if is-emergency
      (/ (* base-cost (var-get emergency-multiplier)) u100)
      base-cost
    )
  )
)

;; Validate service type
(define-private (is-valid-service-type (service-type (string-ascii 30)))
  (or
    (is-eq service-type "walking")
    (is-eq service-type "feeding")
    (is-eq service-type "overnight")
    (is-eq service-type "grooming")
    (is-eq service-type "medication")
    (is-eq service-type "emergency")
    (is-eq service-type "training")
    (is-eq service-type "playtime")
  )
)

