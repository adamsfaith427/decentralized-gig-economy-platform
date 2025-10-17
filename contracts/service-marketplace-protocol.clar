
;; service-marketplace-protocol
;; A Clarity smart contract for a decentralized gig economy platform marketplace
;; Enables workers to list services with descriptions, pricing, and availability
;; Implements search and filtering for clients to find qualified providers
;; Handles service booking and scheduling
;; Manages communication between parties

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_SERVICE_NOT_FOUND (err u101))
(define-constant ERR_INVALID_ARGS (err u102))
(define-constant ERR_SERVICE_ALREADY_EXISTS (err u103))
(define-constant ERR_SERVICE_NOT_AVAILABLE (err u104))
(define-constant ERR_NOT_SERVICE_OWNER (err u105))
(define-constant ERR_ALREADY_BOOKED (err u106))

;; Data structures

;; Service listing data structure
(define-data-var next-service-id uint u1)

(define-map services
  { service-id: uint }
  {
    owner: principal,
    title: (string-ascii 100),
    description: (string-utf8 500),
    category: (string-ascii 50),
    price-per-hour: uint,
    min-hours: uint,
    max-hours: uint,
    is-active: bool,
    created-at: uint,
    updated-at: uint
  }
)

;; Service availability data structure
(define-map service-availability
  { service-id: uint, day: uint }
  { 
    start-hour: uint,
    end-hour: uint,
    is-available: bool
  }
)

;; Service bookings data structure
(define-map service-bookings
  { booking-id: uint }
  {
    service-id: uint,
    client: principal,
    provider: principal,
    start-time: uint,
    end-time: uint,
    total-hours: uint,
    total-price: uint,
    status: (string-ascii 20),
    created-at: uint
  }
)

(define-data-var next-booking-id uint u1)

;; Owner-service lookup for easier querying
(define-map owner-services 
  { owner: principal, idx: uint } 
  { service-id: uint }
)

(define-map owner-service-count
  { owner: principal }
  { count: uint }
)

;; Public functions

;; Create a new service listing
(define-public (create-service 
    (title (string-ascii 100))
    (description (string-utf8 500))
    (category (string-ascii 50))
    (price-per-hour uint)
    (min-hours uint)
    (max-hours uint)
  )
  (let 
    (
      (service-id (var-get next-service-id))
      (owner tx-sender)
      (owner-count (default-to { count: u0 } (map-get? owner-service-count { owner: owner })))
      (new-count (+ u1 (get count owner-count)))
      (curr-block-height u0)
    )
    
    ;; Validate inputs
    (asserts! (>= max-hours min-hours) ERR_INVALID_ARGS)
    (asserts! (> price-per-hour u0) ERR_INVALID_ARGS)
    (asserts! (> min-hours u0) ERR_INVALID_ARGS)
    
    ;; Store the service
    (map-set services
      { service-id: service-id }
      {
        owner: owner,
        title: title,
        description: description,
        category: category,
        price-per-hour: price-per-hour,
        min-hours: min-hours,
        max-hours: max-hours,
        is-active: true,
        created-at: curr-block-height,
        updated-at: curr-block-height
      }
    )
    
    ;; Update the owner's service count
    (map-set owner-service-count { owner: owner } { count: new-count })
    
    ;; Update the owner-services mapping
    (map-set owner-services 
      { owner: owner, idx: new-count } 
      { service-id: service-id }
    )
    
    ;; Increment service ID
    (var-set next-service-id (+ service-id u1))
    
    ;; Return success with service ID
    (ok service-id)
  )
)

;; Update an existing service
(define-public (update-service
    (service-id uint)
    (title (string-ascii 100))
    (description (string-utf8 500))
    (category (string-ascii 50))
    (price-per-hour uint)
    (min-hours uint)
    (max-hours uint)
    (is-active bool)
  )
  (let 
    (
      (service (unwrap! (map-get? services { service-id: service-id }) ERR_SERVICE_NOT_FOUND))
      (owner (get owner service))
      (curr-block-height u0)
    )
    
    ;; Check authorization
    (asserts! (is-eq tx-sender owner) ERR_NOT_AUTHORIZED)
    
    ;; Validate inputs
    (asserts! (>= max-hours min-hours) ERR_INVALID_ARGS)
    (asserts! (> price-per-hour u0) ERR_INVALID_ARGS)
    (asserts! (> min-hours u0) ERR_INVALID_ARGS)
    
    ;; Update the service
    (map-set services
      { service-id: service-id }
      {
        owner: owner,
        title: title,
        description: description,
        category: category,
        price-per-hour: price-per-hour,
        min-hours: min-hours,
        max-hours: max-hours,
        is-active: is-active,
        created-at: (get created-at service),
        updated-at: curr-block-height
      }
    )
    
    ;; Return success
    (ok service-id)
  )
)

;; Set availability for a specific day of the week (0-6, where 0 is Sunday)
(define-public (set-availability
    (service-id uint)
    (day uint)
    (start-hour uint)
    (end-hour uint)
    (is-available bool)
  )
  (let 
    (
      (service (unwrap! (map-get? services { service-id: service-id }) ERR_SERVICE_NOT_FOUND))
      (owner (get owner service))
    )
    
    ;; Check authorization
    (asserts! (is-eq tx-sender owner) ERR_NOT_AUTHORIZED)
    
    ;; Validate inputs
    (asserts! (<= day u6) ERR_INVALID_ARGS)
    (asserts! (< start-hour u24) ERR_INVALID_ARGS)
    (asserts! (<= end-hour u24) ERR_INVALID_ARGS)
    (asserts! (< start-hour end-hour) ERR_INVALID_ARGS)
    
    ;; Set availability
    (map-set service-availability
      { service-id: service-id, day: day }
      { 
        start-hour: start-hour,
        end-hour: end-hour,
        is-available: is-available
      }
    )
    
    (ok true)
  )
)

;; Book a service
(define-public (book-service
    (service-id uint)
    (start-time uint)
    (end-time uint)
  )
  (let
    (
      (service (unwrap! (map-get? services { service-id: service-id }) ERR_SERVICE_NOT_FOUND))
      (provider (get owner service))
      (client tx-sender)
      (booking-id (var-get next-booking-id))
      (hours (/ (- end-time start-time) u3600))
      (price (* hours (get price-per-hour service)))
      (is-active (get is-active service))
      (min-hours (get min-hours service))
      (max-hours (get max-hours service))
      (curr-block-height u0)
    )
    
    ;; Validate service is active
    (asserts! is-active ERR_SERVICE_NOT_AVAILABLE)
    
    ;; Check client is not the provider
    (asserts! (not (is-eq client provider)) ERR_INVALID_ARGS)
    
    ;; Validate booking times
    (asserts! (< start-time end-time) ERR_INVALID_ARGS)
    (asserts! (>= hours min-hours) ERR_INVALID_ARGS)
    (asserts! (<= hours max-hours) ERR_INVALID_ARGS)
    
    ;; Create the booking
    (map-set service-bookings
      { booking-id: booking-id }
      {
        service-id: service-id,
        client: client,
        provider: provider,
        start-time: start-time,
        end-time: end-time,
        total-hours: hours,
        total-price: price,
        status: "pending",
        created-at: curr-block-height
      }
    )
    
    ;; Increment booking ID
    (var-set next-booking-id (+ booking-id u1))
    
    ;; Return booking ID
    (ok booking-id)
  )
)

;; Accept a booking (provider only)
(define-public (accept-booking (booking-id uint))
  (let
    (
      (booking (unwrap! (map-get? service-bookings { booking-id: booking-id }) ERR_SERVICE_NOT_FOUND))
      (provider (get provider booking))
    )
    
    ;; Check authorization
    (asserts! (is-eq tx-sender provider) ERR_NOT_AUTHORIZED)
    
    ;; Check booking status
    (asserts! (is-eq (get status booking) "pending") ERR_INVALID_ARGS)
    
    ;; Update booking status
    (map-set service-bookings
      { booking-id: booking-id }
      (merge booking { status: "accepted" })
    )
    
    (ok true)
  )
)

;; Cancel a booking (either client or provider)
(define-public (cancel-booking (booking-id uint))
  (let
    (
      (booking (unwrap! (map-get? service-bookings { booking-id: booking-id }) ERR_SERVICE_NOT_FOUND))
      (provider (get provider booking))
      (client (get client booking))
    )
    
    ;; Check authorization
    (asserts! (or (is-eq tx-sender provider) (is-eq tx-sender client)) ERR_NOT_AUTHORIZED)
    
    ;; Check booking status
    (asserts! (or (is-eq (get status booking) "pending") (is-eq (get status booking) "accepted")) ERR_INVALID_ARGS)
    
    ;; Update booking status
    (map-set service-bookings
      { booking-id: booking-id }
      (merge booking { status: "cancelled" })
    )
    
    (ok true)
  )
)

;; Read-only functions

;; Get service details
(define-read-only (get-service (service-id uint))
  (map-get? services { service-id: service-id })
)

;; Get service availability for a day
(define-read-only (get-service-availability (service-id uint) (day uint))
  (map-get? service-availability { service-id: service-id, day: day })
)

;; Get booking details
(define-read-only (get-booking (booking-id uint))
  (map-get? service-bookings { booking-id: booking-id })
)

;; Get a service by owner and index
(define-read-only (get-service-by-owner (owner principal) (idx uint))
  (let
    (
      (service-mapping (map-get? owner-services { owner: owner, idx: idx }))
    )
    (match service-mapping
      service-id (map-get? services { service-id: (get service-id service-id) })
      none
    )
  )
)

;; Get owner service count
(define-read-only (get-owner-service-count (owner principal))
  (default-to { count: u0 } (map-get? owner-service-count { owner: owner }))
)

