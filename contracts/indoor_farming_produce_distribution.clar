;; title: indoor_farming_produce_distribution
;; version: 1.0.0
;; summary: Smart contract for Indoor Farming Produce Distribution

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-QUANTITY u400)
(define-constant ERR-INSUFFICIENT-STOCK u402)
(define-constant CONTRACT-OWNER tx-sender)

(define-data-var next-batch-id uint u0)
(define-data-var next-order-id uint u0)

(define-map batches
  { batch-id: uint }
  { 
    producer: principal,
    produce-type: (string-ascii 50),
    quantity-kg: uint,
    harvest-height: uint,
    available: bool
  }
)

(define-map inventory
  { produce-type: (string-ascii 50) }
  { 
    total-kg: uint,
    reserved-kg: uint,
    last-updated: uint
  }
)

(define-map orders
  { order-id: uint }
  { 
    buyer: principal,
    produce-type: (string-ascii 50),
    quantity-kg: uint,
    order-height: uint,
    fulfilled: bool
  }
)

(define-map producer-batches
  { producer: principal }
  { batch-ids: (list 100 uint) }
)

(define-read-only (get-batch-info (batch-id uint))
  (map-get? batches { batch-id: batch-id })
)

(define-read-only (get-inventory-status (produce-type (string-ascii 50)))
  (map-get? inventory { produce-type: produce-type })
)

(define-read-only (get-order-status (order-id uint))
  (map-get? orders { order-id: order-id })
)

(define-public (register-harvest 
  (produce-type (string-ascii 50))
  (quantity-kg uint)
)
  (let (
    (batch-id (var-get next-batch-id))
    (current-inventory (map-get? inventory { produce-type: produce-type }))
  )
    (if (> quantity-kg u0)
      (begin
        (map-set batches
          { batch-id: batch-id }
          {
            producer: tx-sender,
            produce-type: produce-type,
            quantity-kg: quantity-kg,
            harvest-height: burn-block-height,
            available: true
          }
        )
        (match current-inventory
          inventory-entry
            (map-set inventory
              { produce-type: produce-type }
              {
                total-kg: (+ (get total-kg inventory-entry) quantity-kg),
                reserved-kg: (get reserved-kg inventory-entry),
                last-updated: burn-block-height
              }
            )
          (map-set inventory
            { produce-type: produce-type }
            {
              total-kg: quantity-kg,
              reserved-kg: u0,
              last-updated: burn-block-height
            }
          )
        )
        (var-set next-batch-id (+ batch-id u1))
        (ok batch-id)
      )
      (err ERR-INVALID-QUANTITY)
    )
  )
)

(define-public (place-order 
  (produce-type (string-ascii 50))
  (quantity-kg uint)
)
  (let (
    (order-id (var-get next-order-id))
    (current-inventory (map-get? inventory { produce-type: produce-type }))
  )
    (match current-inventory
      inventory-entry
        (let (
          (available-kg (- (get total-kg inventory-entry) (get reserved-kg inventory-entry)))
        )
          (if (>= available-kg quantity-kg)
            (begin
              (map-set orders
                { order-id: order-id }
                {
                  buyer: tx-sender,
                  produce-type: produce-type,
                  quantity-kg: quantity-kg,
                  order-height: burn-block-height,
                  fulfilled: false
                }
              )
              (map-set inventory
                { produce-type: produce-type }
                {
                  total-kg: (get total-kg inventory-entry),
                  reserved-kg: (+ (get reserved-kg inventory-entry) quantity-kg),
                  last-updated: burn-block-height
                }
              )
              (var-set next-order-id (+ order-id u1))
              (ok order-id)
            )
            (err ERR-INSUFFICIENT-STOCK)
          )
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (fulfill-order (order-id uint))
  (let (
    (order (map-get? orders { order-id: order-id }))
  )
    (match order
      order-entry
        (if (not (get fulfilled order-entry))
          (begin
            (map-set orders
              { order-id: order-id }
              (merge order-entry { fulfilled: true })
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (cancel-order (order-id uint))
  (let (
    (order (map-get? orders { order-id: order-id }))
  )
    (match order
      order-entry
        (if (is-eq (get buyer order-entry) tx-sender)
          (let (
            (current-inventory (map-get? inventory { produce-type: (get produce-type order-entry) }))
          )
            (match current-inventory
              inventory-entry
                (begin
                  (map-delete orders { order-id: order-id })
                  (map-set inventory
                    { produce-type: (get produce-type order-entry) }
                    {
                      total-kg: (get total-kg inventory-entry),
                      reserved-kg: (- (get reserved-kg inventory-entry) (get quantity-kg order-entry)),
                      last-updated: burn-block-height
                    }
                  )
                  (ok true)
                )
              (err ERR-NOT-FOUND)
            )
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)
