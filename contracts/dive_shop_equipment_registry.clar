;; title: dive_shop_equipment_registry
;; version: 1.0.0
;; summary: Smart contract for Dive Shop Equipment Registry

;; Error constants
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-DUPLICATE u409)
(define-constant ERR-MAINTENANCE-OVERDUE u503)

;; Data structures
(define-map equipment
  { equipment-id: uint }
  {
    name: (string-ascii 64),
    equipment-type: (string-ascii 32),
    serial-number: (string-ascii 64),
    owner: principal,
    purchase-date: uint,
    last-maintenance: uint,
    maintenance-interval: uint,
    condition: (string-ascii 20),
    in-stock: bool
  }
)

(define-map maintenance-log
  { equipment-id: uint, log-id: uint }
  {
    maintenance-date: uint,
    maintenance-type: (string-ascii 32),
    technician: principal,
    notes: (string-ascii 128)
  }
)

;; Data variables
(define-data-var next-equipment-id uint u1)
(define-data-var next-log-id uint u0)
(define-data-var shop-owner principal tx-sender)

;; Register new equipment
(define-public (register-equipment (name (string-ascii 64)) (equipment-type (string-ascii 32)) (serial-number (string-ascii 64)) (maintenance-interval uint))
  (let ((equipment-id (var-get next-equipment-id)))
    (if (> maintenance-interval u0)
      (begin
        (map-set equipment
          { equipment-id: equipment-id }
          {
            name: name,
            equipment-type: equipment-type,
            serial-number: serial-number,
            owner: tx-sender,
            purchase-date: burn-block-height,
            last-maintenance: burn-block-height,
            maintenance-interval: maintenance-interval,
            condition: "good",
            in-stock: true
          }
        )
        (var-set next-equipment-id (+ equipment-id u1))
        (ok equipment-id)
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

;; Update equipment condition
(define-public (update-equipment-condition (equipment-id uint) (new-condition (string-ascii 20)))
  (let ((equipment-data (map-get? equipment { equipment-id: equipment-id })))
    (match equipment-data
      equip
        (if (is-eq (get owner equip) tx-sender)
          (begin
            (map-set equipment
              { equipment-id: equipment-id }
              (merge equip { condition: new-condition })
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

;; Log maintenance for equipment
(define-public (log-maintenance (equipment-id uint) (maintenance-type (string-ascii 32)) (notes (string-ascii 128)))
  (let (
    (equipment-data (map-get? equipment { equipment-id: equipment-id }))
    (log-id (var-get next-log-id))
  )
    (match equipment-data
      equip
        (begin
          (map-set maintenance-log
            { equipment-id: equipment-id, log-id: log-id }
            {
              maintenance-date: burn-block-height,
              maintenance-type: maintenance-type,
              technician: tx-sender,
              notes: notes
            }
          )
          (map-set equipment
            { equipment-id: equipment-id }
            (merge equip { last-maintenance: burn-block-height })
          )
          (var-set next-log-id (+ log-id u1))
          (ok log-id)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

;; Check out equipment from inventory
(define-public (checkout-equipment (equipment-id uint))
  (let ((equipment-data (map-get? equipment { equipment-id: equipment-id })))
    (match equipment-data
      equip
        (if (get in-stock equip)
          (begin
            (map-set equipment
              { equipment-id: equipment-id }
              (merge equip { in-stock: false })
            )
            (ok true)
          )
          (err ERR-INVALID-INPUT)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

;; Return equipment to inventory
(define-public (return-equipment (equipment-id uint))
  (let ((equipment-data (map-get? equipment { equipment-id: equipment-id })))
    (match equipment-data
      equip
        (begin
          (map-set equipment
            { equipment-id: equipment-id }
            (merge equip { in-stock: true })
          )
          (ok true)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

;; Query equipment details
(define-read-only (get-equipment (equipment-id uint))
  (map-get? equipment { equipment-id: equipment-id })
)

;; Query maintenance log
(define-read-only (get-maintenance-log (equipment-id uint) (log-id uint))
  (map-get? maintenance-log { equipment-id: equipment-id, log-id: log-id })
)

;; Check if maintenance is overdue
(define-read-only (is-maintenance-overdue (equipment-id uint) (current-block uint))
  (let ((equipment-data (map-get? equipment { equipment-id: equipment-id })))
    (match equipment-data
      equip
        (let ((blocks-since-maintenance (- current-block (get last-maintenance equip))))
          (>= blocks-since-maintenance (get maintenance-interval equip))
        )
      false
    )
  )
)
