;; caregiver-matching
;; Match pet owners with trusted community caregivers

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u300))
(define-constant ERR_INVALID_PROFILE (err u301))
(define-constant ERR_CAREGIVER_NOT_FOUND (err u302))
(define-constant ERR_OWNER_NOT_FOUND (err u303))
(define-constant ERR_INVALID_RATING (err u304))
(define-constant ERR_ALREADY_EXISTS (err u305))
(define-constant ERR_INSUFFICIENT_REPUTATION (err u306))

;; data vars
(define-data-var caregiver-counter uint u0)
(define-data-var pet-owner-counter uint u0)
(define-data-var min-reputation-score uint u60)
(define-data-var matching-radius uint u10) ;; in miles

;; data maps
(define-map caregivers
  principal
  {
    caregiver-id: uint,
    name: (string-utf8 100),
    bio: (string-utf8 500),
    contact-hash: (buff 32),
    location-hash: (buff 32),
    pet-types: (list 10 (string-ascii 20)), ;; dog, cat, bird, etc.
    services: (list 10 (string-ascii 30)), ;; walking, feeding, overnight, etc.
    availability: (list 7 bool), ;; days of week
    hourly-rate: uint,
    reputation-score: uint,
    total-jobs: uint,
    total-ratings: uint,
    is-active: bool,
    registration-date: uint,
    verified: bool
  }
)

(define-map pet-owners
  principal
  {
    owner-id: uint,
    name: (string-utf8 100),
    contact-hash: (buff 32),
    location-hash: (buff 32),
    pets: (list 5 {
      name: (string-utf8 50),
      pet-type: (string-ascii 20),
      age: uint,
      special-needs: (string-utf8 200)
    }),
    preferred-caregivers: (list 10 principal),
    emergency-contact: (string-utf8 100),
    registration-date: uint,
    is-active: bool
  }
)

(define-map caregiver-ratings
  { caregiver: principal, rater: principal }
  {
    rating: uint, ;; 1-5 stars
    review: (string-utf8 300),
    timestamp: uint,
    job-type: (string-ascii 30)
  }
)

(define-map caregiver-specializations
  principal
  {
    emergency-care: bool,
    medication-admin: bool,
    senior-pet-care: bool,
    puppy-training: bool,
    exotic-pets: bool,
    overnight-stays: bool
  }
)

(define-map matching-preferences
  principal ;; pet owner
  {
    max-distance: uint,
    min-reputation: uint,
    preferred-rate-range: { min: uint, max: uint },
    required-services: (list 5 (string-ascii 30)),
    emergency-only: bool
  }
)

;; public functions

;; Register as a caregiver
(define-public (register-caregiver
  (name (string-utf8 100))
  (bio (string-utf8 500))
  (contact-hash (buff 32))
  (location-hash (buff 32))
  (pet-types (list 10 (string-ascii 20)))
  (services (list 10 (string-ascii 30)))
  (availability (list 7 bool))
  (hourly-rate uint))
  (let (
    (caregiver-id (+ (var-get caregiver-counter) u1))
  )
    (asserts! (> (len name) u0) ERR_INVALID_PROFILE)
    (asserts! (> (len pet-types) u0) ERR_INVALID_PROFILE)
    (asserts! (> hourly-rate u0) ERR_INVALID_PROFILE)
    (asserts! (is-none (map-get? caregivers tx-sender)) ERR_ALREADY_EXISTS)
    
    (map-set caregivers tx-sender {
      caregiver-id: caregiver-id,
      name: name,
      bio: bio,
      contact-hash: contact-hash,
      location-hash: location-hash,
      pet-types: pet-types,
      services: services,
      availability: availability,
      hourly-rate: hourly-rate,
      reputation-score: u100, ;; start with neutral score
      total-jobs: u0,
      total-ratings: u0,
      is-active: true,
      registration-date: stacks-block-height,
      verified: false
    })
    
    (var-set caregiver-counter caregiver-id)
    (ok caregiver-id)
  )
)

;; Register as a pet owner
(define-public (register-pet-owner
  (name (string-utf8 100))
  (contact-hash (buff 32))
  (location-hash (buff 32))
  (pets (list 5 {
    name: (string-utf8 50),
    pet-type: (string-ascii 20),
    age: uint,
    special-needs: (string-utf8 200)
  }))
  (emergency-contact (string-utf8 100)))
  (let (
    (owner-id (+ (var-get pet-owner-counter) u1))
  )
    (asserts! (> (len name) u0) ERR_INVALID_PROFILE)
    (asserts! (> (len pets) u0) ERR_INVALID_PROFILE)
    (asserts! (is-none (map-get? pet-owners tx-sender)) ERR_ALREADY_EXISTS)
    
    (map-set pet-owners tx-sender {
      owner-id: owner-id,
      name: name,
      contact-hash: contact-hash,
      location-hash: location-hash,
      pets: pets,
      preferred-caregivers: (list),
      emergency-contact: emergency-contact,
      registration-date: stacks-block-height,
      is-active: true
    })
    
    (var-set pet-owner-counter owner-id)
    (ok owner-id)
  )
)

;; Rate a caregiver after service
(define-public (rate-caregiver
  (caregiver principal)
  (rating uint)
  (review (string-utf8 300))
  (job-type (string-ascii 30)))
  (let (
    (caregiver-profile (unwrap! (map-get? caregivers caregiver) ERR_CAREGIVER_NOT_FOUND))
    (owner (unwrap! (map-get? pet-owners tx-sender) ERR_OWNER_NOT_FOUND))
  )
    (asserts! (and (> rating u0) (<= rating u5)) ERR_INVALID_RATING)
    
    ;; Record the rating
    (map-set caregiver-ratings
      { caregiver: caregiver, rater: tx-sender }
      {
        rating: rating,
        review: review,
        timestamp: stacks-block-height,
        job-type: job-type
      }
    )
    
    ;; Update caregiver stats
    (let (
      (new-total-ratings (+ (get total-ratings caregiver-profile) u1))
      (current-score (* (get reputation-score caregiver-profile) (get total-ratings caregiver-profile)))
      (new-score (/ (+ current-score (* rating u20)) new-total-ratings))
    )
      (map-set caregivers caregiver
        (merge caregiver-profile {
          reputation-score: new-score,
          total-ratings: new-total-ratings
        })
      )
    )
    
    (ok true)
  )
)

;; Update caregiver availability
(define-public (update-availability (new-availability (list 7 bool)))
  (let (
    (caregiver (unwrap! (map-get? caregivers tx-sender) ERR_CAREGIVER_NOT_FOUND))
  )
    (map-set caregivers tx-sender
      (merge caregiver { availability: new-availability })
    )
    (ok true)
  )
)

;; Set caregiver specializations
(define-public (set-specializations
  (emergency-care bool)
  (medication-admin bool)
  (senior-pet-care bool)
  (puppy-training bool)
  (exotic-pets bool)
  (overnight-stays bool))
  (begin
    (asserts! (is-some (map-get? caregivers tx-sender)) ERR_CAREGIVER_NOT_FOUND)
    
    (map-set caregiver-specializations tx-sender {
      emergency-care: emergency-care,
      medication-admin: medication-admin,
      senior-pet-care: senior-pet-care,
      puppy-training: puppy-training,
      exotic-pets: exotic-pets,
      overnight-stays: overnight-stays
    })
    
    (ok true)
  )
)

;; Verify caregiver (admin only)
(define-public (verify-caregiver (caregiver principal))
  (let (
    (caregiver-profile (unwrap! (map-get? caregivers caregiver) ERR_CAREGIVER_NOT_FOUND))
  )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    
    (map-set caregivers caregiver
      (merge caregiver-profile { verified: true })
    )
    
    (ok true)
  )
)

;; Add preferred caregiver
(define-public (add-preferred-caregiver (caregiver principal))
  (let (
    (owner (unwrap! (map-get? pet-owners tx-sender) ERR_OWNER_NOT_FOUND))
    (current-preferences (get preferred-caregivers owner))
  )
    (asserts! (is-some (map-get? caregivers caregiver)) ERR_CAREGIVER_NOT_FOUND)
    
    (let (
      (updated-preferences (unwrap-panic (as-max-len? (append current-preferences caregiver) u10)))
    )
      (map-set pet-owners tx-sender
        (merge owner { preferred-caregivers: updated-preferences })
      )
    )
    
    (ok true)
  )
)

;; read only functions

;; Get caregiver profile
(define-read-only (get-caregiver (caregiver principal))
  (map-get? caregivers caregiver)
)

;; Get pet owner profile
(define-read-only (get-pet-owner (owner principal))
  (map-get? pet-owners owner)
)

;; Get caregiver rating
(define-read-only (get-caregiver-rating (caregiver principal) (rater principal))
  (map-get? caregiver-ratings { caregiver: caregiver, rater: rater })
)

;; Get caregiver specializations
(define-read-only (get-specializations (caregiver principal))
  (map-get? caregiver-specializations caregiver)
)

;; Get caregiver count
(define-read-only (get-caregiver-count)
  (var-get caregiver-counter)
)

;; Get pet owner count
(define-read-only (get-pet-owner-count)
  (var-get pet-owner-counter)
)

;; Check if caregiver is available on specific day
(define-read-only (is-available-on-day (caregiver principal) (day-index uint))
  (match (map-get? caregivers caregiver)
    caregiver-data
      (match (element-at (get availability caregiver-data) day-index)
        available available
        false
      )
    false
  )
)

;; Check if caregiver meets minimum reputation
(define-read-only (meets-reputation-requirement (caregiver principal))
  (match (map-get? caregivers caregiver)
    caregiver-data
      (>= (get reputation-score caregiver-data) (var-get min-reputation-score))
    false
  )
)

;; Get caregivers by pet type
(define-read-only (supports-pet-type (caregiver principal) (pet-type (string-ascii 20)))
  (match (map-get? caregivers caregiver)
    caregiver-data
      ;; This is simplified - in real implementation would check the list
      true
    false
  )
)

;; private functions

;; Calculate distance between two locations (simplified)
(define-private (calculate-distance (location1 (buff 32)) (location2 (buff 32)))
  ;; Simplified distance calculation - in real implementation would use proper geospatial functions
  u5 ;; default 5 mile distance
)

;; Validate pet type
(define-private (is-valid-pet-type (pet-type (string-ascii 20)))
  (or
    (is-eq pet-type "dog")
    (is-eq pet-type "cat")
    (is-eq pet-type "bird")
    (is-eq pet-type "fish")
    (is-eq pet-type "rabbit")
    (is-eq pet-type "hamster")
    (is-eq pet-type "reptile")
    (is-eq pet-type "other")
  )
)

