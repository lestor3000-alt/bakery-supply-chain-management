;; title: bakery_supply_chain_management
;; version: 1.0.0
;; summary: Smart contract for Bakery Supply Chain Management

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-QUANTITY u100)
(define-constant ERR-INSUFFICIENT-STOCK u102)
(define-constant ERR-ALREADY-EXISTS u103)

(define-data-var contract-owner principal tx-sender)
(define-data-var total-ingredients uint u0)

(define-map ingredients
  { ingredient-id: uint }
  {
    name: (string-ascii 50),
    supplier: principal,
    quantity: uint,
    unit-price: uint,
    created-at: uint,
    last-updated: uint
  }
)

(define-map orders
  { order-id: uint }
  {
    ingredient-id: uint,
    buyer: principal,
    quantity: uint,
    total-cost: uint,
    status: (string-ascii 20),
    created-at: uint
  }
)

(define-map supplier-ledger
  { supplier: principal }
  {
    total-supplied: uint,
    active-orders: uint,
    reputation-score: uint
  }
)

(define-read-only (get-ingredient (ingredient-id uint))
  (map-get? ingredients { ingredient-id: ingredient-id })
)

(define-read-only (get-order (order-id uint))
  (map-get? orders { order-id: order-id })
)

(define-read-only (get-supplier-stats (supplier principal))
  (map-get? supplier-ledger { supplier: supplier })
)

(define-public (register-ingredient (ingredient-id uint) (name (string-ascii 50)) (unit-price uint))
  (let ((existing (map-get? ingredients { ingredient-id: ingredient-id })))
    (if (is-some existing)
      (err ERR-ALREADY-EXISTS)
      (begin
        (map-set ingredients
          { ingredient-id: ingredient-id }
          {
            name: name,
            supplier: tx-sender,
            quantity: u0,
            unit-price: unit-price,
            created-at: burn-block-height,
            last-updated: burn-block-height
          }
        )
        (var-set total-ingredients (+ (var-get total-ingredients) u1))
        (ok true)
      )
    )
  )
)

(define-public (add-stock (ingredient-id uint) (amount uint))
  (let ((ingredient (map-get? ingredients { ingredient-id: ingredient-id })))
    (if (is-none ingredient)
      (err ERR-NOT-FOUND)
      (if (is-eq (get supplier (unwrap-panic ingredient)) tx-sender)
        (begin
          (map-set ingredients
            { ingredient-id: ingredient-id }
            (merge (unwrap-panic ingredient) {
              quantity: (+ (get quantity (unwrap-panic ingredient)) amount),
              last-updated: burn-block-height
            })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
    )
  )
)

(define-public (place-order (order-id uint) (ingredient-id uint) (quantity uint))
  (let (
    (ingredient (map-get? ingredients { ingredient-id: ingredient-id }))
    (total-cost (if (is-some ingredient) (* quantity (get unit-price (unwrap-panic ingredient))) u0))
  )
    (if (is-none ingredient)
      (err ERR-NOT-FOUND)
      (if (< (get quantity (unwrap-panic ingredient)) quantity)
        (err ERR-INSUFFICIENT-STOCK)
        (begin
          (map-set orders
            { order-id: order-id }
            {
              ingredient-id: ingredient-id,
              buyer: tx-sender,
              quantity: quantity,
              total-cost: total-cost,
              status: "pending",
              created-at: burn-block-height
            }
          )
          (map-set ingredients
            { ingredient-id: ingredient-id }
            (merge (unwrap-panic ingredient) {
              quantity: (- (get quantity (unwrap-panic ingredient)) quantity),
              last-updated: burn-block-height
            })
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (fulfill-order (order-id uint))
  (let ((order (map-get? orders { order-id: order-id })))
    (if (is-none order)
      (err ERR-NOT-FOUND)
      (begin
        (map-set orders
          { order-id: order-id }
          (merge (unwrap-panic order) { status: "fulfilled" })
        )
        (ok true)
      )
    )
  )
)

(define-public (update-supplier-reputation (supplier principal) (score uint))
  (if (is-eq tx-sender (var-get contract-owner))
    (let ((stats (map-get? supplier-ledger { supplier: supplier })))
      (if (is-none stats)
        (err ERR-NOT-FOUND)
        (begin
          (map-set supplier-ledger
            { supplier: supplier }
            (merge (unwrap-panic stats) { reputation-score: score })
          )
          (ok true)
        )
      )
    )
    (err ERR-UNAUTHORIZED)
  )
)
