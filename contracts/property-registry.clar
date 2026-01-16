;; title: property-registry
;; version: 1.0.0
;; summary: A decentralized home exchange and property registry system
;; description: Manages property listings, exchange requests, availability calendars,
;;              owner verification, and review system for peer-to-peer home swapping.

;; constants
;;
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-data (err u103))
(define-constant err-already-exists (err u104))
(define-constant err-unavailable (err u105))
(define-constant err-already-confirmed (err u106))
(define-constant err-exchange-pending (err u107))

;; Exchange statuses
(define-constant exchange-status-pending u1)
(define-constant exchange-status-confirmed u2)
(define-constant exchange-status-completed u3)
(define-constant exchange-status-cancelled u4)

;; Property types
(define-constant property-type-house u1)
(define-constant property-type-apartment u2)
(define-constant property-type-condo u3)
(define-constant property-type-vacation u4)

;; data vars
;;
(define-data-var property-count uint u0)
(define-data-var exchange-count uint u0)
(define-data-var total-owners uint u0)

;; data maps
;;

;; Property listings
(define-map properties
  uint
  {
    owner: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    location: (string-ascii 200),
    property-type: uint,
    bedrooms: uint,
    bathrooms: uint,
    max-guests: uint,
    amenities: (string-ascii 500),
    photos-url: (string-ascii 300),
    registered-at: uint,
    verified: bool,
    active: bool
  }
)

;; Owner property index
(define-map owner-property-index
  { owner: principal, index: uint }
  uint
)

;; Property availability calendar
(define-map property-availability
  { property-id: uint, date: uint }
  {
    available: bool,
    blocked-by-owner: bool,
    exchange-id: (optional uint)
  }
)

;; Exchange requests
(define-map exchanges
  uint
  {
    requester: principal,
    requester-property-id: uint,
    requested-property-id: uint,
    start-date: uint,
    end-date: uint,
    created-at: uint,
    status: uint,
    confirmed-at: uint,
    notes: (string-ascii 300)
  }
)

;; Owner profiles
(define-map owner-profiles
  principal
  {
    registered-at: uint,
    verified: bool,
    total-properties: uint,
    total-exchanges: uint,
    rating: uint,
    active: bool
  }
)

;; Exchange reviews
(define-map reviews
  { exchange-id: uint, reviewer: principal }
  {
    rating: uint,
    comment: (string-ascii 500),
    created-at: uint,
    property-cleanliness: uint,
    communication: uint,
    accuracy: uint
  }
)

;; Owner statistics
(define-map owner-stats
  principal
  {
    successful-exchanges: uint,
    cancelled-exchanges: uint,
    total-nights-hosted: uint,
    total-nights-traveled: uint,
    last-exchange-date: uint
  }
)

;; public functions
;;

;; Register as property owner
(define-public (register-owner)
  (let
    (
      (owner tx-sender)
      (current-time stacks-block-height)
    )
    (asserts! (is-none (map-get? owner-profiles owner)) err-already-exists)
    
    (map-set owner-profiles owner {
      registered-at: current-time,
      verified: false,
      total-properties: u0,
      total-exchanges: u0,
      rating: u0,
      active: true
    })
    
    (map-set owner-stats owner {
      successful-exchanges: u0,
      cancelled-exchanges: u0,
      total-nights-hosted: u0,
      total-nights-traveled: u0,
      last-exchange-date: u0
    })
    
    (var-set total-owners (+ (var-get total-owners) u1))
    (ok true)
  )
)

;; Register a property
(define-public (register-property
    (title (string-ascii 100))
    (description (string-ascii 500))
    (location (string-ascii 200))
    (property-type uint)
    (bedrooms uint)
    (bathrooms uint)
    (max-guests uint)
    (amenities (string-ascii 500))
    (photos-url (string-ascii 300))
  )
  (let
    (
      (owner tx-sender)
      (property-id (var-get property-count))
      (current-time stacks-block-height)
      (profile (unwrap! (map-get? owner-profiles owner) err-not-found))
      (owner-prop-count (get total-properties profile))
    )
    (asserts! (> (len title) u0) err-invalid-data)
    (asserts! (> (len location) u0) err-invalid-data)
    (asserts! (and (> bedrooms u0) (> max-guests u0)) err-invalid-data)
    
    (map-set properties property-id {
      owner: owner,
      title: title,
      description: description,
      location: location,
      property-type: property-type,
      bedrooms: bedrooms,
      bathrooms: bathrooms,
      max-guests: max-guests,
      amenities: amenities,
      photos-url: photos-url,
      registered-at: current-time,
      verified: false,
      active: true
    })
    
    (map-set owner-property-index { owner: owner, index: owner-prop-count } property-id)
    (map-set owner-profiles owner (merge profile { total-properties: (+ owner-prop-count u1) }))
    
    (var-set property-count (+ property-id u1))
    (ok property-id)
  )
)

;; Set property availability
(define-public (set-availability (property-id uint) (date uint) (available bool))
  (let
    (
      (owner tx-sender)
      (property (unwrap! (map-get? properties property-id) err-not-found))
    )
    (asserts! (is-eq (get owner property) owner) err-unauthorized)
    
    (map-set property-availability { property-id: property-id, date: date } {
      available: available,
      blocked-by-owner: (not available),
      exchange-id: none
    })
    
    (ok true)
  )
)

;; Request an exchange
(define-public (request-exchange
    (requester-property-id uint)
    (requested-property-id uint)
    (start-date uint)
    (end-date uint)
    (notes (string-ascii 300))
  )
  (let
    (
      (requester tx-sender)
      (exchange-id (var-get exchange-count))
      (current-time stacks-block-height)
      (requester-property (unwrap! (map-get? properties requester-property-id) err-not-found))
      (requested-property (unwrap! (map-get? properties requested-property-id) err-not-found))
    )
    (asserts! (is-eq (get owner requester-property) requester) err-unauthorized)
    (asserts! (> end-date start-date) err-invalid-data)
    (asserts! (get active requester-property) err-invalid-data)
    (asserts! (get active requested-property) err-invalid-data)
    
    (map-set exchanges exchange-id {
      requester: requester,
      requester-property-id: requester-property-id,
      requested-property-id: requested-property-id,
      start-date: start-date,
      end-date: end-date,
      created-at: current-time,
      status: exchange-status-pending,
      confirmed-at: u0,
      notes: notes
    })
    
    (var-set exchange-count (+ exchange-id u1))
    (ok exchange-id)
  )
)

;; Confirm exchange request
(define-public (confirm-exchange (exchange-id uint))
  (let
    (
      (owner tx-sender)
      (current-time stacks-block-height)
      (exchange (unwrap! (map-get? exchanges exchange-id) err-not-found))
      (requested-property (unwrap! (map-get? properties (get requested-property-id exchange))
                                   err-not-found))
      (requester-profile (unwrap! (map-get? owner-profiles (get requester exchange)) err-not-found))
      (owner-profile (unwrap! (map-get? owner-profiles owner) err-not-found))
    )
    (asserts! (is-eq (get owner requested-property) owner) err-unauthorized)
    (asserts! (is-eq (get status exchange) exchange-status-pending) err-already-confirmed)
    
    (map-set exchanges exchange-id (merge exchange {
      status: exchange-status-confirmed,
      confirmed-at: current-time
    }))
    
    (map-set owner-profiles (get requester exchange)
             (merge requester-profile { total-exchanges: (+ (get total-exchanges requester-profile) u1) }))
    (map-set owner-profiles owner
             (merge owner-profile { total-exchanges: (+ (get total-exchanges owner-profile) u1) }))
    
    (ok true)
  )
)

;; Complete exchange
(define-public (complete-exchange (exchange-id uint))
  (let
    (
      (caller tx-sender)
      (exchange (unwrap! (map-get? exchanges exchange-id) err-not-found))
      (requester-property (unwrap! (map-get? properties (get requester-property-id exchange))
                                   err-not-found))
      (requested-property (unwrap! (map-get? properties (get requested-property-id exchange))
                                   err-not-found))
    )
    (asserts! (or (is-eq caller (get requester exchange))
                  (is-eq caller (get owner requested-property)))
              err-unauthorized)
    (asserts! (is-eq (get status exchange) exchange-status-confirmed) err-invalid-data)
    
    (map-set exchanges exchange-id (merge exchange { status: exchange-status-completed }))
    (update-exchange-stats (get requester exchange) (get start-date exchange) (get end-date exchange))
    (update-exchange-stats (get owner requested-property) (get start-date exchange) (get end-date exchange))
    
    (ok true)
  )
)

;; Submit review
(define-public (submit-review
    (exchange-id uint)
    (rating uint)
    (comment (string-ascii 500))
    (cleanliness uint)
    (communication uint)
    (accuracy uint)
  )
  (let
    (
      (reviewer tx-sender)
      (current-time stacks-block-height)
      (exchange (unwrap! (map-get? exchanges exchange-id) err-not-found))
    )
    (asserts! (or (is-eq reviewer (get requester exchange))
                  (is-eq reviewer (get owner (unwrap! (map-get? properties (get requested-property-id exchange))
                                                      err-not-found))))
              err-unauthorized)
    (asserts! (is-eq (get status exchange) exchange-status-completed) err-invalid-data)
    (asserts! (and (<= rating u5) (<= cleanliness u5) (<= communication u5) (<= accuracy u5))
              err-invalid-data)
    
    (map-set reviews { exchange-id: exchange-id, reviewer: reviewer } {
      rating: rating,
      comment: comment,
      created-at: current-time,
      property-cleanliness: cleanliness,
      communication: communication,
      accuracy: accuracy
    })
    
    (ok true)
  )
)

;; Cancel exchange
(define-public (cancel-exchange (exchange-id uint))
  (let
    (
      (caller tx-sender)
      (exchange (unwrap! (map-get? exchanges exchange-id) err-not-found))
      (requested-property (unwrap! (map-get? properties (get requested-property-id exchange))
                                   err-not-found))
    )
    (asserts! (or (is-eq caller (get requester exchange))
                  (is-eq caller (get owner requested-property)))
              err-unauthorized)
    (asserts! (not (is-eq (get status exchange) exchange-status-completed)) err-invalid-data)
    
    (map-set exchanges exchange-id (merge exchange { status: exchange-status-cancelled }))
    (ok true)
  )
)

;; Update property details
(define-public (update-property
    (property-id uint)
    (title (string-ascii 100))
    (description (string-ascii 500))
    (amenities (string-ascii 500))
  )
  (let
    (
      (owner tx-sender)
      (property (unwrap! (map-get? properties property-id) err-not-found))
    )
    (asserts! (is-eq (get owner property) owner) err-unauthorized)
    
    (map-set properties property-id (merge property {
      title: title,
      description: description,
      amenities: amenities
    }))
    
    (ok true)
  )
)

;; read only functions
;;

;; Get property details
(define-read-only (get-property (property-id uint))
  (ok (map-get? properties property-id))
)

;; Get owner profile
(define-read-only (get-owner-profile (owner principal))
  (ok (map-get? owner-profiles owner))
)

;; Get exchange details
(define-read-only (get-exchange (exchange-id uint))
  (ok (map-get? exchanges exchange-id))
)

;; Get property availability
(define-read-only (get-availability (property-id uint) (date uint))
  (ok (map-get? property-availability { property-id: property-id, date: date }))
)

;; Get owner property by index
(define-read-only (get-owner-property (owner principal) (index uint))
  (let
    (
      (property-id (map-get? owner-property-index { owner: owner, index: index }))
    )
    (match property-id
      id (ok (map-get? properties id))
      (ok none)
    )
  )
)

;; Get review
(define-read-only (get-review (exchange-id uint) (reviewer principal))
  (ok (map-get? reviews { exchange-id: exchange-id, reviewer: reviewer }))
)

;; Get owner stats
(define-read-only (get-owner-stats (owner principal))
  (ok (map-get? owner-stats owner))
)

;; Get total counts
(define-read-only (get-total-properties)
  (ok (var-get property-count))
)

(define-read-only (get-total-exchanges)
  (ok (var-get exchange-count))
)

(define-read-only (get-total-owners)
  (ok (var-get total-owners))
)

;; Calculate owner reputation
(define-read-only (calculate-reputation (owner principal))
  (let
    (
      (profile (unwrap! (map-get? owner-profiles owner) err-not-found))
      (stats (unwrap! (map-get? owner-stats owner) err-not-found))
      (successful (get successful-exchanges stats))
      (cancelled (get cancelled-exchanges stats))
      (total (get total-exchanges profile))
      (success-rate (if (> total u0) (/ (* successful u100) total) u0))
    )
    (ok success-rate)
  )
)

;; private functions
;;

;; Update exchange statistics
(define-private (update-exchange-stats (owner principal) (start-date uint) (end-date uint))
  (match (map-get? owner-stats owner)
    stats
    (let
      (
        (nights (- end-date start-date))
      )
      (begin
        (map-set owner-stats owner (merge stats {
          successful-exchanges: (+ (get successful-exchanges stats) u1),
          total-nights-hosted: (+ (get total-nights-hosted stats) nights),
          total-nights-traveled: (+ (get total-nights-traveled stats) nights),
          last-exchange-date: end-date
        }))
        true
      )
    )
    false
  )
)

