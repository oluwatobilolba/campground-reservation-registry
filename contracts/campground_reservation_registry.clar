;; title: campground_reservation_registry
;; version: 1.0.0
;; summary: Smart contract for Campground Reservation Registry

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-BOOKED u409)
(define-constant ERR-INVALID-DATES u400)

(define-map reservations
  { reservation-id: uint }
  {
    camper: principal,
    campsite-id: uint,
    check-in: uint,
    check-out: uint,
    status: (string-ascii 20),
    created-at: uint
  }
)

(define-map campsites
  { campsite-id: uint }
  {
    name: (string-ascii 100),
    max-capacity: uint,
    price-per-night: uint,
    owner: principal,
    active: bool
  }
)

(define-map campsite-bookings
  { campsite-id: uint, date: uint }
  { reserved: bool }
)

(define-data-var next-reservation-id uint u1)
(define-data-var next-campsite-id uint u1)

(define-public (register-campsite (name (string-ascii 100)) (capacity uint) (price uint))
  (let ((campsite-id (var-get next-campsite-id)))
    (map-set campsites
      { campsite-id: campsite-id }
      {
        name: name,
        max-capacity: capacity,
        price-per-night: price,
        owner: tx-sender,
        active: true
      }
    )
    (var-set next-campsite-id (+ campsite-id u1))
    (ok campsite-id)
  )
)

(define-private (book-date (campsite-id uint) (date uint))
  (map-set campsite-bookings { campsite-id: campsite-id, date: date } { reserved: true })
)

(define-public (make-reservation (campsite-id uint) (check-in uint) (check-out uint))
  (let ((reservation-id (var-get next-reservation-id)))
    (if (>= check-in check-out)
      (err ERR-INVALID-DATES)
      (if (is-none (map-get? campsites { campsite-id: campsite-id }))
        (err ERR-NOT-FOUND)
        (if (is-campsite-available campsite-id check-in check-out)
          (begin
            (map-set reservations
              { reservation-id: reservation-id }
              {
                camper: tx-sender,
                campsite-id: campsite-id,
                check-in: check-in,
                check-out: check-out,
                status: "confirmed",
                created-at: burn-block-height
              }
            )
            (book-date campsite-id check-in)
            (var-set next-reservation-id (+ reservation-id u1))
            (ok reservation-id)
          )
          (err ERR-ALREADY-BOOKED)
        )
      )
    )
  )
)

(define-public (cancel-reservation (reservation-id uint))
  (let ((reservation (map-get? reservations { reservation-id: reservation-id })))
    (if (is-none reservation)
      (err ERR-NOT-FOUND)
      (if (not (is-eq (get camper (unwrap! reservation (err ERR-NOT-FOUND))) tx-sender))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set reservations
            { reservation-id: reservation-id }
            (merge (unwrap! reservation (err ERR-NOT-FOUND)) { status: "cancelled" })
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (update-campsite-status (campsite-id uint) (active bool))
  (let ((campsite (map-get? campsites { campsite-id: campsite-id })))
    (if (is-none campsite)
      (err ERR-NOT-FOUND)
      (if (not (is-eq (get owner (unwrap! campsite (err ERR-NOT-FOUND))) tx-sender))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set campsites
            { campsite-id: campsite-id }
            (merge (unwrap! campsite (err ERR-NOT-FOUND)) { active: active })
          )
          (ok true)
        )
      )
    )
  )
)

(define-read-only (get-reservation (reservation-id uint))
  (map-get? reservations { reservation-id: reservation-id })
)

(define-read-only (get-campsite (campsite-id uint))
  (map-get? campsites { campsite-id: campsite-id })
)

(define-read-only (is-campsite-available (campsite-id uint) (check-in uint) (check-out uint))
  (is-none (map-get? campsite-bookings { campsite-id: campsite-id, date: check-in }))
)
