;; title: bakery_equipment_leasing_registry
;; version: 1.0.0
;; summary: Smart contract for Bakery Equipment Leasing Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-LEASED u409)
(define-constant ERR-INVALID-DURATION u400)
(define-constant ERR-LEASE-ACTIVE u403)

(define-map equipment
  { equipment-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    daily-rate: uint,
    available: bool,
    created-at: uint
  }
)

(define-map leases
  { lease-id: uint }
  {
    equipment-id: uint,
    lessee: principal,
    start-block: uint,
    end-block: uint,
    total-cost: uint,
    active: bool
  }
)

(define-data-var next-equipment-id uint u0)
(define-data-var next-lease-id uint u0)
(define-data-var contract-owner principal tx-sender)

(define-public (register-equipment (name (string-ascii 100)) (daily-rate uint))
  (let ((equipment-id (var-get next-equipment-id)))
    (if (is-eq tx-sender (var-get contract-owner))
      (begin
        (map-set equipment
          { equipment-id: equipment-id }
          {
            owner: tx-sender,
            name: name,
            daily-rate: daily-rate,
            available: true,
            created-at: burn-block-height
          }
        )
        (var-set next-equipment-id (+ equipment-id u1))
        (ok equipment-id)
      )
      (err ERR-UNAUTHORIZED)
    )
  )
)

(define-public (create-lease (equipment-id uint) (duration-blocks uint))
  (let (
    (equipment-data (map-get? equipment { equipment-id: equipment-id }))
    (lease-id (var-get next-lease-id))
  )
    (match equipment-data
      edata
      (if (and (get available edata) (> duration-blocks u0))
        (let ((total-cost (* (get daily-rate edata) duration-blocks)))
          (map-set leases
            { lease-id: lease-id }
            {
              equipment-id: equipment-id,
              lessee: tx-sender,
              start-block: burn-block-height,
              end-block: (+ burn-block-height duration-blocks),
              total-cost: total-cost,
              active: true
            }
          )
          (map-set equipment
            { equipment-id: equipment-id }
            (merge edata { available: false })
          )
          (var-set next-lease-id (+ lease-id u1))
          (ok lease-id)
        )
        (if (> duration-blocks u0)
          (err ERR-ALREADY-LEASED)
          (err ERR-INVALID-DURATION)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (return-equipment (lease-id uint))
  (let (
    (lease-data (map-get? leases { lease-id: lease-id }))
  )
    (match lease-data
      ldata
      (if (is-eq tx-sender (get lessee ldata))
        (let ((equipment-id (get equipment-id ldata)))
          (map-set leases
            { lease-id: lease-id }
            (merge ldata { active: false })
          )
          (map-set equipment
            { equipment-id: equipment-id }
            (merge (unwrap! (map-get? equipment { equipment-id: equipment-id }) (err ERR-NOT-FOUND))
              { available: true }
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
  (map-get? equipment { equipment-id: equipment-id })
)

(define-read-only (get-lease (lease-id uint))
  (map-get? leases { lease-id: lease-id })
)

(define-read-only (is-equipment-available (equipment-id uint))
  (let ((equipment-data (map-get? equipment { equipment-id: equipment-id })))
    (match equipment-data
      edata
      (ok (get available edata))
      (err ERR-NOT-FOUND)
    )
  )
)
