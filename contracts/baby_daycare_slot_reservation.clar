;; title: baby_daycare_slot_reservation
;; version: 1.0.0
;; summary: Smart contract for Baby Daycare Slot Reservation

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-SLOT-FULL u400)
(define-constant ERR-INVALID-DATE u402)
(define-constant ERR-ALREADY-BOOKED u403)

(define-data-var total-slots uint u50)
(define-data-var slot-price uint u1000000)

(define-map slots
  { slot-id: uint }
  { 
    date: uint,
    capacity: uint,
    booked: uint,
    active: bool
  }
)

(define-map reservations
  { reservation-id: uint }
  {
    parent-address: principal,
    slot-id: uint,
    child-name: (string-ascii 100),
    reservation-date: uint,
    status: (string-ascii 20)
  }
)

(define-map reservation-counter
  { counter: bool }
  { next-id: uint }
)

(define-map slot-counter
  { counter: bool }
  { next-id: uint }
)

(define-private (get-next-reservation-id)
  (let ((current (map-get? reservation-counter { counter: true })))
    (match current
      data (let ((id (get next-id data)))
             (map-set reservation-counter { counter: true } { next-id: (+ id u1) })
             id)
      u0
    )
  )
)

(define-private (get-next-slot-id)
  (let ((current (map-get? slot-counter { counter: true })))
    (match current
      data (let ((id (get next-id data)))
             (map-set slot-counter { counter: true } { next-id: (+ id u1) })
             id)
      u0
    )
  )
)

(define-public (create-slot (date uint) (capacity uint))
  (if (is-eq tx-sender CONTRACT-OWNER)
    (let ((slot-id (get-next-slot-id)))
      (map-set slots
        { slot-id: slot-id }
        {
          date: date,
          capacity: capacity,
          booked: u0,
          active: true
        }
      )
      (ok slot-id)
    )
    (err ERR-UNAUTHORIZED)
  )
)

(define-public (reserve-slot (slot-id uint) (child-name (string-ascii 100)))
  (let ((slot (map-get? slots { slot-id: slot-id })))
    (match slot
      slot-data
        (if (>= (get booked slot-data) (get capacity slot-data))
          (err ERR-SLOT-FULL)
          (let ((reservation-id (get-next-reservation-id)))
            (map-set reservations
              { reservation-id: reservation-id }
              {
                parent-address: tx-sender,
                slot-id: slot-id,
                child-name: child-name,
                reservation-date: burn-block-height,
                status: "confirmed"
              }
            )
            (map-set slots
              { slot-id: slot-id }
              (merge slot-data { booked: (+ (get booked slot-data) u1) })
            )
            (ok reservation-id)
          )
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (cancel-reservation (reservation-id uint))
  (let ((reservation (map-get? reservations { reservation-id: reservation-id })))
    (match reservation
      res-data
        (if (is-eq tx-sender (get parent-address res-data))
          (let ((slot-id (get slot-id res-data)))
            (map-set reservations
              { reservation-id: reservation-id }
              (merge res-data { status: "cancelled" })
            )
            (let ((slot (map-get? slots { slot-id: slot-id })))
              (match slot
                slot-data
                  (map-set slots
                    { slot-id: slot-id }
                    (merge slot-data { booked: (- (get booked slot-data) u1) })
                  )
                true
              )
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (update-slot-price (new-price uint))
  (if (is-eq tx-sender CONTRACT-OWNER)
    (begin
      (var-set slot-price new-price)
      (ok true)
    )
    (err ERR-UNAUTHORIZED)
  )
)

(define-read-only (get-slot (slot-id uint))
  (map-get? slots { slot-id: slot-id })
)

(define-read-only (get-reservation (reservation-id uint))
  (map-get? reservations { reservation-id: reservation-id })
)

(define-read-only (get-available-slots (slot-id uint))
  (let ((slot (map-get? slots { slot-id: slot-id })))
    (match slot
      slot-data (ok (- (get capacity slot-data) (get booked slot-data)))
      (err ERR-NOT-FOUND)
    )
  )
)
