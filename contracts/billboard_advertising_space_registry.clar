;; title: billboard_advertising_space_registry
;; version: 1.0.0
;; summary: Smart contract for Billboard Advertising Space Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-SPACE u400)
(define-constant ERR-ALREADY-BOOKED u409)

(define-map spaces
  { space-id: uint }
  {
    location: (string-ascii 100),
    dimensions: (string-ascii 50),
    owner: principal,
    available: bool,
    price-per-day: uint,
    created-at: uint
  }
)

(define-map bookings
  { booking-id: uint }
  {
    space-id: uint,
    advertiser: principal,
    start-block: uint,
    end-block: uint,
    total-cost: uint,
    active: bool
  }
)

(define-data-var next-space-id uint u1)
(define-data-var next-booking-id uint u1)
(define-data-var total-spaces uint u0)

(define-public (register-space (location (string-ascii 100)) (dimensions (string-ascii 50)) (price-per-day uint))
  (let
    ((space-id (var-get next-space-id)))
    (map-set spaces
      { space-id: space-id }
      {
        location: location,
        dimensions: dimensions,
        owner: tx-sender,
        available: true,
        price-per-day: price-per-day,
        created-at: burn-block-height
      }
    )
    (var-set next-space-id (+ space-id u1))
    (var-set total-spaces (+ (var-get total-spaces) u1))
    (ok space-id)
  )
)

(define-public (book-space (space-id uint) (duration-blocks uint))
  (let
    ((space (map-get? spaces { space-id: space-id })))
    (match space
      space-data
      (if (get available space-data)
        (let
          ((booking-id (var-get next-booking-id))
           (total-cost (* (get price-per-day space-data) duration-blocks)))
          (map-set bookings
            { booking-id: booking-id }
            {
              space-id: space-id,
              advertiser: tx-sender,
              start-block: burn-block-height,
              end-block: (+ burn-block-height duration-blocks),
              total-cost: total-cost,
              active: true
            }
          )
          (map-set spaces
            { space-id: space-id }
            (merge space-data { available: false })
          )
          (var-set next-booking-id (+ booking-id u1))
          (ok booking-id)
        )
        (err ERR-ALREADY-BOOKED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (release-space (space-id uint))
  (let
    ((space (map-get? spaces { space-id: space-id })))
    (match space
      space-data
      (if (is-eq (get owner space-data) tx-sender)
        (ok (map-set spaces
          { space-id: space-id }
          (merge space-data { available: true })
        ))
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (update-price (space-id uint) (new-price uint))
  (let
    ((space (map-get? spaces { space-id: space-id })))
    (match space
      space-data
      (if (is-eq (get owner space-data) tx-sender)
        (ok (map-set spaces
          { space-id: space-id }
          (merge space-data { price-per-day: new-price })
        ))
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-space (space-id uint))
  (map-get? spaces { space-id: space-id })
)

(define-read-only (get-booking (booking-id uint))
  (map-get? bookings { booking-id: booking-id })
)

(define-read-only (get-total-spaces)
  (ok (var-get total-spaces))
)
