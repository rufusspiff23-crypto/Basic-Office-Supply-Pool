;; Basic Office Supply Pool Contract
;; Tracks office supplies, stock levels, and enables bulk purchase coordination

;; Error constants
(define-constant err-not-authorized (err u100))
(define-constant err-item-not-found (err u101))
(define-constant err-insufficient-stock (err u102))
(define-constant err-invalid-quantity (err u103))

;; Data variables
(define-data-var contract-owner principal tx-sender)
(define-data-var next-item-id uint u1)

;; Supply item structure
(define-map supply-items
  { item-id: uint }
  {
    name: (string-ascii 50),
    current-stock: uint,
    min-threshold: uint,
    unit-cost: uint,
    last-updated: uint,
    active: bool
  }
)

;; Purchase requests for bulk coordination
(define-map purchase-requests
  { item-id: uint }
  {
    requested-quantity: uint,
    estimated-cost: uint,
    requester: principal,
    created-at: uint,
    status: (string-ascii 20)
  }
)

;; Usage tracking
(define-map item-usage
  { item-id: uint, user: principal }
  { total-taken: uint }
)

;; Read-only functions
(define-read-only (get-item (item-id uint))
  (map-get? supply-items { item-id: item-id })
)

(define-read-only (get-purchase-request (item-id uint))
  (map-get? purchase-requests { item-id: item-id })
)

(define-read-only (get-user-usage (item-id uint) (user principal))
  (default-to u0 (get total-taken (map-get? item-usage { item-id: item-id, user: user })))
)

(define-read-only (is-low-stock (item-id uint))
  (match (get-item item-id)
    item-data (and (get active item-data) (<= (get current-stock item-data) (get min-threshold item-data)))
    false
  )
)

;; Public functions
(define-public (add-item (name (string-ascii 50)) (initial-stock uint) (min-threshold uint) (unit-cost uint))
  (let ((item-id (var-get next-item-id)))
    (asserts! (is-eq tx-sender (var-get contract-owner)) err-not-authorized)
    (asserts! (> (len name) u0) err-invalid-quantity)

    (map-set supply-items
      { item-id: item-id }
      {
        name: name,
        current-stock: initial-stock,
        min-threshold: min-threshold,
        unit-cost: unit-cost,
        last-updated: stacks-block-height,
        active: true
      }
    )

    (var-set next-item-id (+ item-id u1))
    (ok item-id)
  )
)

(define-public (take-item (item-id uint) (quantity uint))
  (let ((item (unwrap! (get-item item-id) err-item-not-found)))
    (asserts! (get active item) err-item-not-found)
    (asserts! (> quantity u0) err-invalid-quantity)
    (asserts! (>= (get current-stock item) quantity) err-insufficient-stock)

    (map-set supply-items
      { item-id: item-id }
      (merge item {
        current-stock: (- (get current-stock item) quantity),
        last-updated: stacks-block-height
      })
    )

    (map-set item-usage
      { item-id: item-id, user: tx-sender }
      { total-taken: (+ (get-user-usage item-id tx-sender) quantity) }
    )

    (ok true)
  )
)

(define-public (restock-item (item-id uint) (quantity uint))
  (let ((item (unwrap! (get-item item-id) err-item-not-found)))
    (asserts! (is-eq tx-sender (var-get contract-owner)) err-not-authorized)
    (asserts! (get active item) err-item-not-found)
    (asserts! (> quantity u0) err-invalid-quantity)

    (map-set supply-items
      { item-id: item-id }
      (merge item {
        current-stock: (+ (get current-stock item) quantity),
        last-updated: stacks-block-height
      })
    )

    (ok true)
  )
)

(define-public (request-bulk-purchase (item-id uint) (quantity uint))
  (let ((item (unwrap! (get-item item-id) err-item-not-found)))
    (asserts! (get active item) err-item-not-found)
    (asserts! (> quantity u0) err-invalid-quantity)

    (map-set purchase-requests
      { item-id: item-id }
      {
        requested-quantity: quantity,
        estimated-cost: (* quantity (get unit-cost item)),
        requester: tx-sender,
        created-at: stacks-block-height,
        status: "pending"
      }
    )

    (ok true)
  )
)

(define-public (update-item-threshold (item-id uint) (new-threshold uint))
  (let ((item (unwrap! (get-item item-id) err-item-not-found)))
    (asserts! (is-eq tx-sender (var-get contract-owner)) err-not-authorized)
    (asserts! (get active item) err-item-not-found)

    (map-set supply-items
      { item-id: item-id }
      (merge item {
        min-threshold: new-threshold,
        last-updated: stacks-block-height
      })
    )

    (ok true)
  )
)
