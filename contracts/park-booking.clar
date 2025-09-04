;; title: park-booking
;; version: 1.0.0
;; summary: Park and Recreation Booking System
;; description: A smart contract for managing public facility reservations with permit processing, fee collection, and event coordination

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-insufficient-payment (err u103))
(define-constant err-facility-unavailable (err u104))
(define-constant err-booking-expired (err u105))
(define-constant err-unauthorized (err u106))
(define-constant err-invalid-date (err u107))

;; booking status constants
(define-constant status-pending u1)
(define-constant status-confirmed u2)
(define-constant status-cancelled u3)
(define-constant status-completed u4)

;; data vars
(define-data-var next-facility-id uint u1)
(define-data-var next-booking-id uint u1)
(define-data-var total-revenue uint u0)

;; data maps
(define-map facilities
  uint
  {
    name: (string-ascii 64),
    capacity: uint,
    hourly-rate: uint,
    is-active: bool,
    created-at: uint
  }
)

(define-map bookings
  uint
  {
    facility-id: uint,
    user: principal,
    start-time: uint,
    end-time: uint,
    total-fee: uint,
    status: uint,
    created-at: uint,
    permit-notes: (optional (string-ascii 256))
  }
)

(define-map facility-schedule
  { facility-id: uint, date: uint, hour: uint }
  { is-booked: bool, booking-id: uint }
)

(define-map user-bookings
  principal
  (list 50 uint)
)

;; public functions
(define-public (add-facility (name (string-ascii 64)) (capacity uint) (hourly-rate uint))
  (let
    (
      (facility-id (var-get next-facility-id))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> capacity u0) (err u108))
    (asserts! (> hourly-rate u0) (err u109))
    
    (map-set facilities facility-id
      {
        name: name,
        capacity: capacity,
        hourly-rate: hourly-rate,
        is-active: true,
        created-at: stacks-block-height
      }
    )
    
    (var-set next-facility-id (+ facility-id u1))
    (ok facility-id)
  )
)

(define-public (update-facility-status (facility-id uint) (is-active bool))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-some (map-get? facilities facility-id)) err-not-found)
    
    (map-set facilities facility-id
      (merge (unwrap-panic (map-get? facilities facility-id))
        { is-active: is-active }
      )
    )
    (ok true)
  )
)

(define-public (create-booking (facility-id uint) (start-time uint) (end-time uint) (permit-notes (optional (string-ascii 256))))
  (let
    (
      (booking-id (var-get next-booking-id))
      (facility (unwrap! (map-get? facilities facility-id) err-not-found))
      (duration (- end-time start-time))
      (total-fee (* duration (get hourly-rate facility)))
    )
    ;; validations
    (asserts! (get is-active facility) err-facility-unavailable)
    (asserts! (> end-time start-time) err-invalid-date)
    (asserts! (> start-time stacks-block-height) err-invalid-date)
    (asserts! (is-facility-available facility-id start-time end-time) err-facility-unavailable)
    
    ;; create booking
    (map-set bookings booking-id
      {
        facility-id: facility-id,
        user: tx-sender,
        start-time: start-time,
        end-time: end-time,
        total-fee: total-fee,
        status: status-pending,
        created-at: stacks-block-height,
        permit-notes: permit-notes
      }
    )
    
    ;; update user bookings
    (let
      (
        (current-bookings (default-to (list) (map-get? user-bookings tx-sender)))
      )
      (map-set user-bookings tx-sender
        (unwrap! (as-max-len? (append current-bookings booking-id) u50) (err u110))
      )
    )
    
    (var-set next-booking-id (+ booking-id u1))
    (ok { booking-id: booking-id, total-fee: total-fee })
  )
)

(define-public (confirm-booking (booking-id uint))
  (let
    (
      (booking (unwrap! (map-get? bookings booking-id) err-not-found))
      (payment-amount (stx-get-balance tx-sender))
    )
    (asserts! (is-eq (get user booking) tx-sender) err-unauthorized)
    (asserts! (is-eq (get status booking) status-pending) (err u111))
    (asserts! (>= payment-amount (get total-fee booking)) err-insufficient-payment)
    
    ;; process payment
    (try! (stx-transfer? (get total-fee booking) tx-sender contract-owner))
    
    ;; update revenue
    (var-set total-revenue (+ (var-get total-revenue) (get total-fee booking)))
    
    ;; mark time slot as booked (simplified)
    (map-set facility-schedule
      { facility-id: (get facility-id booking), date: (/ (get start-time booking) u24), hour: (/ (get start-time booking) u1) }
      { is-booked: true, booking-id: booking-id }
    )
    
    ;; update booking status
    (map-set bookings booking-id
      (merge booking { status: status-confirmed })
    )
    
    (ok true)
  )
)

(define-public (cancel-booking (booking-id uint))
  (let
    (
      (booking (unwrap! (map-get? bookings booking-id) err-not-found))
    )
    (asserts! (or (is-eq (get user booking) tx-sender) (is-eq tx-sender contract-owner)) err-unauthorized)
    (asserts! (is-eq (get status booking) status-pending) (err u112))
    
    (map-set bookings booking-id
      (merge booking { status: status-cancelled })
    )
    
    (ok true)
  )
)

(define-public (complete-booking (booking-id uint))
  (let
    (
      (booking (unwrap! (map-get? bookings booking-id) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-eq (get status booking) status-confirmed) (err u113))
    (asserts! (>= stacks-block-height (get end-time booking)) (err u114))
    
    (map-set bookings booking-id
      (merge booking { status: status-completed })
    )
    
    (ok true)
  )
)

;; read only functions
(define-read-only (get-facility (facility-id uint))
  (map-get? facilities facility-id)
)

(define-read-only (get-booking (booking-id uint))
  (map-get? bookings booking-id)
)

(define-read-only (get-user-bookings (user principal))
  (map-get? user-bookings user)
)

(define-read-only (get-total-revenue)
  (var-get total-revenue)
)

(define-read-only (get-next-facility-id)
  (var-get next-facility-id)
)

(define-read-only (get-next-booking-id)
  (var-get next-booking-id)
)

(define-read-only (is-facility-available (facility-id uint) (start-time uint) (end-time uint))
  (let
    (
      (date-key (/ start-time u24))
      (hour-key (/ start-time u1))
      (slot-key { facility-id: facility-id, date: date-key, hour: hour-key })
      (slot (default-to { is-booked: false, booking-id: u0 } (map-get? facility-schedule slot-key)))
    )
    (not (get is-booked slot))
  )
)

(define-read-only (get-booking-status (booking-id uint))
  (match (map-get? bookings booking-id)
    booking (some (get status booking))
    none
  )
)

;; private functions
;; Note: Simplified booking logic to avoid recursive function dependencies
