;; title: enamel_pin_manufacturing_registry
;; version: 1.0.0
;; summary: Smart contract for Enamel Pin Manufacturing Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)

(define-data-var next-pin-id uint u1)
(define-data-var contract-owner principal tx-sender)

(define-map pins
  { pin-id: uint }
  {
    name: (string-ascii 100),
    manufacturer: principal,
    design-hash: (string-ascii 64),
    quantity: uint,
    price-satoshis: uint,
    created-at: uint,
    status: (string-ascii 20)
  }
)

(define-map manufacturer-pins
  { manufacturer: principal, pin-id: uint }
  { active: bool }
)

(define-map inventory
  { pin-id: uint }
  { available: uint, reserved: uint }
)

(define-public (register-pin (name (string-ascii 100)) (design-hash (string-ascii 64)) (quantity uint) (price-satoshis uint))
  (let ((pin-id (var-get next-pin-id)))
    (if (> (len name) u0)
      (begin
        (map-set pins
          { pin-id: pin-id }
          {
            name: name,
            manufacturer: tx-sender,
            design-hash: design-hash,
            quantity: quantity,
            price-satoshis: price-satoshis,
            created-at: burn-block-height,
            status: "active"
          }
        )
        (map-set manufacturer-pins
          { manufacturer: tx-sender, pin-id: pin-id }
          { active: true }
        )
        (map-set inventory
          { pin-id: pin-id }
          { available: quantity, reserved: u0 }
        )
        (var-set next-pin-id (+ pin-id u1))
        (ok pin-id)
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

(define-public (reserve-inventory (pin-id uint) (amount uint))
  (let ((current-inventory (map-get? inventory { pin-id: pin-id })))
    (match current-inventory
      inventory-record
        (if (>= (get available inventory-record) amount)
          (begin
            (map-set inventory
              { pin-id: pin-id }
              {
                available: (- (get available inventory-record) amount),
                reserved: (+ (get reserved inventory-record) amount)
              }
            )
            (ok true)
          )
          (err ERR-INVALID-INPUT)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (update-pin-status (pin-id uint) (new-status (string-ascii 20)))
  (let ((pin-data (map-get? pins { pin-id: pin-id })))
    (match pin-data
      pin
        (if (is-eq (get manufacturer pin) tx-sender)
          (begin
            (map-set pins
              { pin-id: pin-id }
              (merge pin { status: new-status })
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (release-inventory (pin-id uint) (amount uint))
  (let ((current-inventory (map-get? inventory { pin-id: pin-id })))
    (match current-inventory
      inventory-record
        (if (>= (get reserved inventory-record) amount)
          (begin
            (map-set inventory
              { pin-id: pin-id }
              {
                available: (+ (get available inventory-record) amount),
                reserved: (- (get reserved inventory-record) amount)
              }
            )
            (ok true)
          )
          (err ERR-INVALID-INPUT)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-pin (pin-id uint))
  (map-get? pins { pin-id: pin-id })
)

(define-read-only (get-inventory (pin-id uint))
  (map-get? inventory { pin-id: pin-id })
)

(define-read-only (get-next-pin-id)
  (ok (var-get next-pin-id))
)
