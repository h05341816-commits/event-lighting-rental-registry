;; title: event_lighting_rental_registry
;; version: 1.0.0
;; summary: Smart contract for Event Lighting Rental Registry

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-STATE u422)

(define-map lighting-equipment
  { equipment-id: uint }
  {
    name: (string-ascii 64),
    owner: principal,
    rental-rate: uint,
    available: bool,
    created-at: uint
  }
)

(define-map rental-agreements
  { rental-id: uint }
  {
    equipment-id: uint,
    renter: principal,
    start-block: uint,
    end-block: uint,
    total-cost: uint,
    active: bool
  }
)

(define-data-var next-equipment-id uint u1)
(define-data-var next-rental-id uint u1)

(define-public (register-equipment (name (string-ascii 64)) (rental-rate uint))
  (let
    (
      (equipment-id (var-get next-equipment-id))
    )
    (map-set lighting-equipment
      { equipment-id: equipment-id }
      {
        name: name,
        owner: tx-sender,
        rental-rate: rental-rate,
        available: true,
        created-at: burn-block-height
      }
    )
    (var-set next-equipment-id (+ equipment-id u1))
    (ok equipment-id)
  )
)

(define-public (create-rental (equipment-id uint) (duration-blocks uint))
  (let
    (
      (equipment (map-get? lighting-equipment { equipment-id: equipment-id }))
      (rental-id (var-get next-rental-id))
      (total-cost (match equipment eq (ok (* (get rental-rate eq) duration-blocks)) (err ERR-NOT-FOUND)))
    )
    (match equipment
      eq (if (get available eq)
        (begin
          (map-set lighting-equipment
            { equipment-id: equipment-id }
            (merge eq { available: false })
          )
          (map-set rental-agreements
            { rental-id: rental-id }
            {
              equipment-id: equipment-id,
              renter: tx-sender,
              start-block: burn-block-height,
              end-block: (+ burn-block-height duration-blocks),
              total-cost: (* (get rental-rate eq) duration-blocks),
              active: true
            }
          )
          (var-set next-rental-id (+ rental-id u1))
          (ok rental-id)
        )
        (err ERR-INVALID-STATE)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (return-equipment (rental-id uint))
  (let
    (
      (rental (map-get? rental-agreements { rental-id: rental-id }))
    )
    (match rental
      rental-data (if (and (get active rental-data) (is-eq (get renter rental-data) tx-sender))
        (begin
          (map-set rental-agreements
            { rental-id: rental-id }
            (merge rental-data { active: false })
          )
          (map-set lighting-equipment
            { equipment-id: (get equipment-id rental-data) }
            (let ((eq (unwrap-panic (map-get? lighting-equipment { equipment-id: (get equipment-id rental-data) }))))
              (merge eq { available: true })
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

(define-read-only (get-equipment (equipment-id uint))
  (map-get? lighting-equipment { equipment-id: equipment-id })
)

(define-read-only (get-rental (rental-id uint))
  (map-get? rental-agreements { rental-id: rental-id })
)

(define-read-only (is-equipment-available (equipment-id uint))
  (let
    (
      (equipment (map-get? lighting-equipment { equipment-id: equipment-id }))
    )
    (match equipment
      eq (ok (get available eq))
      (err ERR-NOT-FOUND)
    )
  )
)
