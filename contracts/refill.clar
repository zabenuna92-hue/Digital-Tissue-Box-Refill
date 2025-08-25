;; Digital Tissue Box Refill Management System
;; Shared supply inventory tracking with automatic reordering

(define-constant ERR-NOT-AUTHORIZED (err u1))
(define-constant ERR-LOCATION-EXISTS (err u2))
(define-constant ERR-LOCATION-NOT-FOUND (err u3))
(define-constant ERR-INSUFFICIENT-BALANCE (err u4))
(define-constant ERR-INVALID-AMOUNT (err u5))

;; Location data: {name, current-stock, min-threshold, cost-per-unit, manager}
(define-map locations
  uint
  {
    name: (string-ascii 50),
    current-stock: uint,
    min-threshold: uint,
    cost-per-unit: uint,
    manager: principal,
    active: bool
  })

;; Track orders: {location-id, quantity, total-cost, timestamp, fulfilled}
(define-map orders
  uint
  {
    location-id: uint,
    quantity: uint,
    total-cost: uint,
    timestamp: uint,
    fulfilled: bool,
    requester: principal
  })

;; User balances for cost splitting
(define-map user-balances principal uint)

;; Counters
(define-data-var next-location-id uint u1)
(define-data-var next-order-id uint u1)
(define-data-var contract-owner principal tx-sender)

;; Add new location
(define-public (add-location (name (string-ascii 50)) (initial-stock uint) (min-threshold uint) (cost-per-unit uint))
  (let ((location-id (var-get next-location-id)))
    (map-set locations location-id {
      name: name,
      current-stock: initial-stock,
      min-threshold: min-threshold,
      cost-per-unit: cost-per-unit,
      manager: tx-sender,
      active: true
    })
    (var-set next-location-id (+ location-id u1))
    (ok location-id)))

;; Update stock levels
(define-public (update-stock (location-id uint) (new-stock uint))
  (match (map-get? locations location-id)
    location
    (if (or (is-eq tx-sender (get manager location)) (is-eq tx-sender (var-get contract-owner)))
      (begin
        (map-set locations location-id (merge location {current-stock: new-stock}))
        (ok true))
      ERR-NOT-AUTHORIZED)
    ERR-LOCATION-NOT-FOUND))

;; Create reorder when stock is low
(define-public (create-reorder (location-id uint))
  (match (map-get? locations location-id)
    location
    (if (<= (get current-stock location) (get min-threshold location))
      (let ((order-id (var-get next-order-id))
            (reorder-qty (* (get min-threshold location) u2))
            (total-cost (* reorder-qty (get cost-per-unit location))))
        (map-set orders order-id {
          location-id: location-id,
          quantity: reorder-qty,
          total-cost: total-cost,
          timestamp: stacks-block-height,
          fulfilled: false,
          requester: tx-sender
        })
        (var-set next-order-id (+ order-id u1))
        (ok order-id))
      (ok u0))
    ERR-LOCATION-NOT-FOUND))

;; Add funds to user balance
(define-public (add-funds (amount uint))
  (if (> amount u0)
    (let ((current-balance (default-to u0 (map-get? user-balances tx-sender))))
      (map-set user-balances tx-sender (+ current-balance amount))
      (ok true))
    ERR-INVALID-AMOUNT))

;; Fulfill order and split costs
(define-public (fulfill-order (order-id uint) (participants (list 20 principal)))
  (match (map-get? orders order-id)
    order
    (if (not (get fulfilled order))
      (let ((cost-per-person (/ (get total-cost order) (len participants)))
            (location-id (get location-id order)))
        (if (fold check-user-balance participants true)
          (begin
            ;; Deduct from each participant
            (fold deduct-balance participants cost-per-person)
            ;; Update stock
            (match (map-get? locations location-id)
              location
              (begin
                (map-set locations location-id
                  (merge location {current-stock: (+ (get current-stock location) (get quantity order))}))
                (map-set orders order-id (merge order {fulfilled: true}))
                (ok true))
              ERR-LOCATION-NOT-FOUND))
          ERR-INSUFFICIENT-BALANCE))
      (ok false))
    ERR-LOCATION-NOT-FOUND))

;; Helper functions
(define-private (check-user-balance (user principal) (valid bool))
  (and valid (>= (default-to u0 (map-get? user-balances user)) u10)))

(define-private (deduct-balance (user principal) (amount uint))
  (let ((current-balance (default-to u0 (map-get? user-balances user))))
    (map-set user-balances user (- current-balance amount))
    amount))

;; Read-only functions
(define-read-only (get-location (location-id uint))
  (map-get? locations location-id))

(define-read-only (get-order (order-id uint))
  (map-get? orders order-id))

(define-read-only (get-user-balance (user principal))
  (default-to u0 (map-get? user-balances user)))

(define-read-only (needs-reorder (location-id uint))
  (match (map-get? locations location-id)
    location
    (<= (get current-stock location) (get min-threshold location))
    false))
