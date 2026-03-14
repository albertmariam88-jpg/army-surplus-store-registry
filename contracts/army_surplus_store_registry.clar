;; title: army_surplus_store_registry
;; version: 1.0.0
;; summary: Smart contract for Army Surplus Store Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)

(define-map stores
  { store-id: uint }
  { name: (string-ascii 100), owner: principal, location: (string-ascii 200), inventory-count: uint, created-at: uint, active: bool }
)

(define-map inventory
  { store-id: uint, item-id: uint }
  { name: (string-ascii 100), quantity: uint, price: uint, category: (string-ascii 50), condition: (string-ascii 30) }
)

(define-map store-counter
  { counter: bool }
  { count: uint }
)

(define-data-var next-item-id uint u0)

(define-private (get-next-store-id)
  (let ((current (map-get? store-counter { counter: true })))
    (match current
      entry (+ (get count entry) u1)
      u1
    )
  )
)

(define-public (register-store (name (string-ascii 100)) (location (string-ascii 200)))
  (let ((store-id (get-next-store-id)))
    (if (map-insert stores { store-id: store-id } { name: name, owner: tx-sender, location: location, inventory-count: u0, created-at: burn-block-height, active: true })
      (begin
        (map-set store-counter { counter: true } { count: store-id })
        (ok store-id)
      )
      (err ERR-ALREADY-EXISTS)
    )
  )
)

(define-public (add-inventory (store-id uint) (item-name (string-ascii 100)) (quantity uint) (price uint) (category (string-ascii 50)) (condition (string-ascii 30)))
  (let ((store (map-get? stores { store-id: store-id })) (item-id (var-get next-item-id)))
    (match store
      store-data
        (if (is-eq (get owner store-data) tx-sender)
          (begin
            (map-set inventory { store-id: store-id, item-id: item-id } { name: item-name, quantity: quantity, price: price, category: category, condition: condition })
            (map-set stores { store-id: store-id } (merge store-data { inventory-count: (+ (get inventory-count store-data) u1) }))
            (var-set next-item-id (+ item-id u1))
            (ok item-id)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (update-inventory-quantity (store-id uint) (item-id uint) (new-quantity uint))
  (let ((store (map-get? stores { store-id: store-id })) (item (map-get? inventory { store-id: store-id, item-id: item-id })))
    (match store
      store-data
        (if (is-eq (get owner store-data) tx-sender)
          (match item
            item-data
              (begin
                (map-set inventory { store-id: store-id, item-id: item-id } (merge item-data { quantity: new-quantity }))
                (ok true)
              )
            (err ERR-NOT-FOUND)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (deactivate-store (store-id uint))
  (let ((store (map-get? stores { store-id: store-id })))
    (match store
      store-data
        (if (is-eq (get owner store-data) tx-sender)
          (begin
            (map-set stores { store-id: store-id } (merge store-data { active: false }))
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-store (store-id uint))
  (map-get? stores { store-id: store-id })
)

(define-read-only (get-item (store-id uint) (item-id uint))
  (map-get? inventory { store-id: store-id, item-id: item-id })
)

(define-read-only (get-store-inventory-count (store-id uint))
  (let ((store (map-get? stores { store-id: store-id })))
    (match store
      store-data (ok (get inventory-count store-data))
      (err ERR-NOT-FOUND)
    )
  )
)
