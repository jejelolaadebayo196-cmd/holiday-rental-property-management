;; title: holiday_rental_property_management
;; version: 1.0.0
;; summary: Smart contract for Holiday Rental Property Management

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-DATES u400)
(define-constant ERR-ALREADY-BOOKED u409)
(define-constant CONTRACT-OWNER tx-sender)

(define-data-var next-property-id uint u0)
(define-data-var next-booking-id uint u0)

(define-map properties
  { property-id: uint }
  { owner: principal, address: (string-ascii 100), nightly-rate: uint, available: bool, created-at: uint }
)

(define-map bookings
  { booking-id: uint }
  { property-id: uint, guest: principal, check-in: uint, check-out: uint, total-price: uint, status: (string-ascii 20) }
)

(define-map property-reviews
  { property-id: uint, reviewer: principal }
  { rating: uint, comment: (string-ascii 200), timestamp: uint }
)

(define-read-only (get-property (property-id uint))
  (map-get? properties { property-id: property-id })
)

(define-read-only (get-booking (booking-id uint))
  (map-get? bookings { booking-id: booking-id })
)

(define-read-only (get-property-review (property-id uint) (reviewer principal))
  (map-get? property-reviews { property-id: property-id, reviewer: reviewer })
)

(define-public (register-property (address (string-ascii 100)) (nightly-rate uint))
  (let (
    (property-id (var-get next-property-id))
  )
    (map-set properties
      { property-id: property-id }
      { owner: tx-sender, address: address, nightly-rate: nightly-rate, available: true, created-at: burn-block-height }
    )
    (var-set next-property-id (+ property-id u1))
    (ok property-id)
  )
)

(define-public (book-property (property-id uint) (check-in uint) (check-out uint))
  (let (
    (property (unwrap! (map-get? properties { property-id: property-id }) (err ERR-NOT-FOUND)))
    (nightly-rate (get nightly-rate property))
    (nights (- check-out check-in))
    (total-price (* nightly-rate nights))
    (booking-id (var-get next-booking-id))
  )
    (asserts! (get available property) (err ERR-ALREADY-BOOKED))
    (asserts! (> check-out check-in) (err ERR-INVALID-DATES))
    (map-set bookings
      { booking-id: booking-id }
      { property-id: property-id, guest: tx-sender, check-in: check-in, check-out: check-out, total-price: total-price, status: "confirmed" }
    )
    (var-set next-booking-id (+ booking-id u1))
    (ok booking-id)
  )
)

(define-public (cancel-booking (booking-id uint))
  (let (
    (booking (unwrap! (map-get? bookings { booking-id: booking-id }) (err ERR-NOT-FOUND)))
  )
    (asserts! (is-eq (get guest booking) tx-sender) (err ERR-UNAUTHORIZED))
    (map-set bookings
      { booking-id: booking-id }
      (merge booking { status: "cancelled" })
    )
    (ok true)
  )
)

(define-public (submit-review (property-id uint) (rating uint) (comment (string-ascii 200)))
  (let (
    (property-exists (unwrap! (map-get? properties { property-id: property-id }) (err ERR-NOT-FOUND)))
  )
    (asserts! (<= rating u5) (err u400))
    (map-set property-reviews
      { property-id: property-id, reviewer: tx-sender }
      { rating: rating, comment: comment, timestamp: burn-block-height }
    )
    (ok true)
  )
)

(define-public (toggle-property-availability (property-id uint))
  (let (
    (property (unwrap! (map-get? properties { property-id: property-id }) (err ERR-NOT-FOUND)))
  )
    (asserts! (is-eq (get owner property) tx-sender) (err ERR-UNAUTHORIZED))
    (map-set properties
      { property-id: property-id }
      (merge property { available: (not (get available property)) })
    )
    (ok true)
  )
)
