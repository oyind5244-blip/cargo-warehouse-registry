;; title: cargo_warehouse_registry
;; version: 1.0.0
;; summary: Smart contract for Cargo Warehouse Registry

(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-DUPLICATE (err u409))
(define-constant ERR-INVALID-CAPACITY (err u400))

(define-data-var next-warehouse-id uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map warehouses
  { id: uint }
  {
    owner: principal,
    location: (string-ascii 100),
    total-capacity: uint,
    current-load: uint,
    created-at: uint,
    is-active: bool
  }
)

(define-map cargo-items
  { id: uint }
  {
    warehouse-id: uint,
    description: (string-ascii 200),
    weight: uint,
    stored-at: uint,
    owner: principal
  }
)

(define-map warehouse-counter
  { warehouse-id: uint }
  { item-count: uint }
)

(define-public (register-warehouse (location (string-ascii 100)) (capacity uint))
  (let ((warehouse-id (var-get next-warehouse-id)))
    (if (> capacity u0)
      (begin
        (map-set warehouses
          { id: warehouse-id }
          {
            owner: tx-sender,
            location: location,
            total-capacity: capacity,
            current-load: u0,
            created-at: burn-block-height,
            is-active: true
          }
        )
        (map-set warehouse-counter
          { warehouse-id: warehouse-id }
          { item-count: u0 }
        )
        (var-set next-warehouse-id (+ warehouse-id u1))
        (ok warehouse-id)
      )
      ERR-INVALID-CAPACITY
    )
  )
)

(define-public (store-cargo (warehouse-id uint) (description (string-ascii 200)) (weight uint))
  (match (map-get? warehouses { id: warehouse-id })
    warehouse-data
      (if (and
            (is-eq (get owner warehouse-data) tx-sender)
            (get is-active warehouse-data)
            (<= (+ (get current-load warehouse-data) weight) (get total-capacity warehouse-data))
          )
        (let ((counter-data (default-to { item-count: u0 } (map-get? warehouse-counter { warehouse-id: warehouse-id }))))
          (let ((item-id (get item-count counter-data)))
            (map-set cargo-items
              { id: item-id }
              {
                warehouse-id: warehouse-id,
                description: description,
                weight: weight,
                stored-at: burn-block-height,
                owner: tx-sender
              }
            )
            (map-set warehouses
              { id: warehouse-id }
              (merge warehouse-data { current-load: (+ (get current-load warehouse-data) weight) })
            )
            (map-set warehouse-counter
              { warehouse-id: warehouse-id }
              { item-count: (+ item-id u1) }
            )
            (ok item-id)
          )
        )
        ERR-UNAUTHORIZED
      )
    ERR-NOT-FOUND
  )
)

(define-public (remove-cargo (warehouse-id uint) (item-id uint) (weight uint))
  (match (map-get? cargo-items { id: item-id })
    cargo-data
      (if (and
            (is-eq (get warehouse-id cargo-data) warehouse-id)
            (is-eq (get owner cargo-data) tx-sender)
          )
        (match (map-get? warehouses { id: warehouse-id })
          warehouse-data
            (begin
              (map-set warehouses
                { id: warehouse-id }
                (merge warehouse-data { current-load: (- (get current-load warehouse-data) weight) })
              )
              (ok true)
            )
          ERR-NOT-FOUND
        )
        ERR-UNAUTHORIZED
      )
    ERR-NOT-FOUND
  )
)

(define-public (deactivate-warehouse (warehouse-id uint))
  (match (map-get? warehouses { id: warehouse-id })
    warehouse-data
      (if (is-eq (get owner warehouse-data) tx-sender)
        (begin
          (map-set warehouses
            { id: warehouse-id }
            (merge warehouse-data { is-active: false })
          )
          (ok true)
        )
        ERR-UNAUTHORIZED
      )
    ERR-NOT-FOUND
  )
)

(define-read-only (get-warehouse-info (warehouse-id uint))
  (map-get? warehouses { id: warehouse-id })
)

(define-read-only (get-warehouse-capacity (warehouse-id uint))
  (match (map-get? warehouses { id: warehouse-id })
    warehouse-data
      (ok {
        total: (get total-capacity warehouse-data),
        used: (get current-load warehouse-data),
        available: (- (get total-capacity warehouse-data) (get current-load warehouse-data))
      })
    ERR-NOT-FOUND
  )
)

(define-read-only (get-cargo-info (item-id uint))
  (map-get? cargo-items { id: item-id })
)
