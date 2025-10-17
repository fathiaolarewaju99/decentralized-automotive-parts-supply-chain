;; Inventory Optimization System Contract
;; Optimize automotive parts inventory across supply chain, predict demand patterns,
;; manage stock levels, coordinate distribution, and minimize inventory costs

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u200))
(define-constant err-not-found (err u201))
(define-constant err-unauthorized (err u202))
(define-constant err-invalid-quantity (err u203))
(define-constant err-insufficient-stock (err u204))
(define-constant err-invalid-threshold (err u205))

;; Data Variables
(define-data-var supplier-id-nonce uint u0)
(define-data-var order-id-nonce uint u0)
(define-data-var location-id-nonce uint u0)

;; Order Status Constants
(define-constant order-pending u1)
(define-constant order-confirmed u2)
(define-constant order-shipped u3)
(define-constant order-delivered u4)
(define-constant order-cancelled u5)

;; Data Maps
(define-map inventory-items
  { location-id: uint, part-number: (string-ascii 50) }
  {
    current-stock: uint,
    reserved-stock: uint,
    reorder-point: uint,
    max-stock-level: uint,
    unit-cost: uint,
    last-updated: uint,
    demand-forecast: uint,
    safety-stock: uint,
    lead-time-days: uint,
    supplier-id: uint
  }
)

(define-map suppliers
  { supplier-id: uint }
  {
    name: (string-ascii 100),
    contact-info: (string-ascii 200),
    reliability-score: uint,
    average-lead-time: uint,
    minimum-order-quantity: uint,
    discount-threshold: uint,
    active: bool,
    total-orders: uint,
    on-time-delivery-rate: uint
  }
)

(define-map storage-locations
  { location-id: uint }
  {
    name: (string-ascii 100),
    address: (string-ascii 200),
    capacity: uint,
    current-utilization: uint,
    manager: principal,
    operational: bool,
    warehouse-type: (string-ascii 30),
    climate-controlled: bool
  }
)

(define-map demand-history
  { location-id: uint, part-number: (string-ascii 50), period: uint }
  {
    actual-demand: uint,
    forecasted-demand: uint,
    timestamp: uint,
    seasonal-factor: uint,
    trend-factor: uint
  }
)

(define-map purchase-orders
  { order-id: uint }
  {
    supplier-id: uint,
    location-id: uint,
    part-number: (string-ascii 50),
    quantity: uint,
    unit-price: uint,
    total-cost: uint,
    order-date: uint,
    expected-delivery: uint,
    status: uint,
    notes: (string-ascii 300)
  }
)

(define-map cost-optimization
  { location-id: uint, part-number: (string-ascii 50) }
  {
    holding-cost-rate: uint,
    ordering-cost: uint,
    stockout-cost: uint,
    economic-order-quantity: uint,
    total-cost-last-period: uint,
    cost-savings-achieved: uint,
    optimization-date: uint
  }
)

(define-map distribution-routes
  { from-location: uint, to-location: uint }
  {
    distance: uint,
    transport-cost: uint,
    average-transit-time: uint,
    active: bool,
    last-used: uint
  }
)

(define-map authorized-managers
  { manager: principal }
  { location-id: uint, authorized: bool, authorization-date: uint }
)

;; Public Functions

;; Register a new supplier
(define-public (register-supplier
  (name (string-ascii 100))
  (contact-info (string-ascii 200))
  (reliability-score uint)
  (average-lead-time uint)
  (minimum-order-quantity uint)
  (discount-threshold uint))
  (let
    ((new-supplier-id (+ (var-get supplier-id-nonce) u1)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set suppliers
      { supplier-id: new-supplier-id }
      {
        name: name,
        contact-info: contact-info,
        reliability-score: reliability-score,
        average-lead-time: average-lead-time,
        minimum-order-quantity: minimum-order-quantity,
        discount-threshold: discount-threshold,
        active: true,
        total-orders: u0,
        on-time-delivery-rate: u100
      }
    )
    (var-set supplier-id-nonce new-supplier-id)
    (ok new-supplier-id)
  )
)

;; Register a new storage location
(define-public (register-location
  (name (string-ascii 100))
  (address (string-ascii 200))
  (capacity uint)
  (manager principal)
  (warehouse-type (string-ascii 30))
  (climate-controlled bool))
  (let
    ((new-location-id (+ (var-get location-id-nonce) u1)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set storage-locations
      { location-id: new-location-id }
      {
        name: name,
        address: address,
        capacity: capacity,
        current-utilization: u0,
        manager: manager,
        operational: true,
        warehouse-type: warehouse-type,
        climate-controlled: climate-controlled
      }
    )
    (map-set authorized-managers
      { manager: manager }
      { location-id: new-location-id, authorized: true, authorization-date: stacks-block-height }
    )
    (var-set location-id-nonce new-location-id)
    (ok new-location-id)
  )
)

;; Add inventory item to location
(define-public (add-inventory-item
  (location-id uint)
  (part-number (string-ascii 50))
  (initial-stock uint)
  (reorder-point uint)
  (max-stock-level uint)
  (unit-cost uint)
  (supplier-id uint)
  (lead-time-days uint))
  (let
    ((location-data (unwrap! (map-get? storage-locations { location-id: location-id }) err-not-found))
     (manager-auth (unwrap! (map-get? authorized-managers { manager: tx-sender }) err-unauthorized)))
    (asserts! (is-eq (get location-id manager-auth) location-id) err-unauthorized)
    (asserts! (> max-stock-level reorder-point) err-invalid-threshold)
    (map-set inventory-items
      { location-id: location-id, part-number: part-number }
      {
        current-stock: initial-stock,
        reserved-stock: u0,
        reorder-point: reorder-point,
        max-stock-level: max-stock-level,
        unit-cost: unit-cost,
        last-updated: stacks-block-height,
        demand-forecast: u0,
        safety-stock: (/ reorder-point u2),
        lead-time-days: lead-time-days,
        supplier-id: supplier-id
      }
    )
    (ok true)
  )
)

;; Update inventory levels
(define-public (update-inventory
  (location-id uint)
  (part-number (string-ascii 50))
  (quantity-change int)
  (operation (string-ascii 20)))
  (let
    ((inventory-data (unwrap! (map-get? inventory-items { location-id: location-id, part-number: part-number }) err-not-found))
     (current-stock (get current-stock inventory-data))
     (new-stock (if (> quantity-change 0)
                    (+ current-stock (to-uint quantity-change))
                    (- current-stock (to-uint (- quantity-change)))))
     (manager-auth (unwrap! (map-get? authorized-managers { manager: tx-sender }) err-unauthorized)))
    (asserts! (is-eq (get location-id manager-auth) location-id) err-unauthorized)
    (asserts! (or (> quantity-change 0) (<= (to-uint (- quantity-change)) current-stock)) err-insufficient-stock)
    (map-set inventory-items
      { location-id: location-id, part-number: part-number }
      (merge inventory-data { current-stock: new-stock, last-updated: stacks-block-height })
    )
    (check-reorder-point location-id part-number new-stock (get reorder-point inventory-data) (get supplier-id inventory-data))
    (ok new-stock)
  )
)

;; Create purchase order
(define-public (create-purchase-order
  (supplier-id uint)
  (location-id uint)
  (part-number (string-ascii 50))
  (quantity uint)
  (unit-price uint)
  (expected-delivery uint)
  (notes (string-ascii 300)))
  (let
    ((new-order-id (+ (var-get order-id-nonce) u1))
     (total-cost (* quantity unit-price))
     (supplier-data (unwrap! (map-get? suppliers { supplier-id: supplier-id }) err-not-found))
     (manager-auth (unwrap! (map-get? authorized-managers { manager: tx-sender }) err-unauthorized)))
    (asserts! (is-eq (get location-id manager-auth) location-id) err-unauthorized)
    (asserts! (>= quantity (get minimum-order-quantity supplier-data)) err-invalid-quantity)
    (map-set purchase-orders
      { order-id: new-order-id }
      {
        supplier-id: supplier-id,
        location-id: location-id,
        part-number: part-number,
        quantity: quantity,
        unit-price: unit-price,
        total-cost: total-cost,
        order-date: stacks-block-height,
        expected-delivery: expected-delivery,
        status: order-pending,
        notes: notes
      }
    )
    (var-set order-id-nonce new-order-id)
    (ok new-order-id)
  )
)

;; Update order status
(define-public (update-order-status (order-id uint) (new-status uint))
  (let
    ((order-data (unwrap! (map-get? purchase-orders { order-id: order-id }) err-not-found))
     (manager-auth (unwrap! (map-get? authorized-managers { manager: tx-sender }) err-unauthorized)))
    (asserts! (is-eq (get location-id manager-auth) (get location-id order-data)) err-unauthorized)
    (map-set purchase-orders
      { order-id: order-id }
      (merge order-data { status: new-status })
    )
    (if (is-eq new-status order-delivered)
        (begin (receive-order-inventory order-id) (ok true))
        (ok true)
    )
  )
)

;; Record demand data for forecasting
(define-public (record-demand-data
  (location-id uint)
  (part-number (string-ascii 50))
  (actual-demand uint)
  (period uint)
  (seasonal-factor uint)
  (trend-factor uint))
  (let
    ((manager-auth (unwrap! (map-get? authorized-managers { manager: tx-sender }) err-unauthorized)))
    (asserts! (is-eq (get location-id manager-auth) location-id) err-unauthorized)
    (map-set demand-history
      { location-id: location-id, part-number: part-number, period: period }
      {
        actual-demand: actual-demand,
        forecasted-demand: u0, ;; Will be calculated by forecasting function
        timestamp: stacks-block-height,
        seasonal-factor: seasonal-factor,
        trend-factor: trend-factor
      }
    )
    (update-demand-forecast location-id part-number actual-demand)
    (ok true)
  )
)

;; Optimize inventory levels
(define-public (optimize-inventory-levels
  (location-id uint)
  (part-number (string-ascii 50))
  (holding-cost-rate uint)
  (ordering-cost uint)
  (stockout-cost uint))
  (let
    ((inventory-data (unwrap! (map-get? inventory-items { location-id: location-id, part-number: part-number }) err-not-found))
     (annual-demand (get demand-forecast inventory-data))
     (eoq (calculate-economic-order-quantity annual-demand ordering-cost holding-cost-rate))
     (manager-auth (unwrap! (map-get? authorized-managers { manager: tx-sender }) err-unauthorized)))
    (asserts! (is-eq (get location-id manager-auth) location-id) err-unauthorized)
    (map-set cost-optimization
      { location-id: location-id, part-number: part-number }
      {
        holding-cost-rate: holding-cost-rate,
        ordering-cost: ordering-cost,
        stockout-cost: stockout-cost,
        economic-order-quantity: eoq,
        total-cost-last-period: u0,
        cost-savings-achieved: u0,
        optimization-date: stacks-block-height
      }
    )
    (ok eoq)
  )
)

;; Transfer inventory between locations
(define-public (transfer-inventory
  (from-location uint)
  (to-location uint)
  (part-number (string-ascii 50))
  (quantity uint))
  (let
    ((from-inventory (unwrap! (map-get? inventory-items { location-id: from-location, part-number: part-number }) err-not-found))
     (to-inventory (unwrap! (map-get? inventory-items { location-id: to-location, part-number: part-number }) err-not-found))
     (manager-auth (unwrap! (map-get? authorized-managers { manager: tx-sender }) err-unauthorized)))
    (asserts! (or (is-eq (get location-id manager-auth) from-location)
                  (is-eq (get location-id manager-auth) to-location)) err-unauthorized)
    (asserts! (>= (get current-stock from-inventory) quantity) err-insufficient-stock)
    ;; Update source location
    (map-set inventory-items
      { location-id: from-location, part-number: part-number }
      (merge from-inventory { current-stock: (- (get current-stock from-inventory) quantity) })
    )
    ;; Update destination location
    (map-set inventory-items
      { location-id: to-location, part-number: part-number }
      (merge to-inventory { current-stock: (+ (get current-stock to-inventory) quantity) })
    )
    (ok true)
  )
)

;; Read-only Functions

;; Get inventory details
(define-read-only (get-inventory-item (location-id uint) (part-number (string-ascii 50)))
  (map-get? inventory-items { location-id: location-id, part-number: part-number })
)

;; Get supplier details
(define-read-only (get-supplier-details (supplier-id uint))
  (map-get? suppliers { supplier-id: supplier-id })
)

;; Get location details
(define-read-only (get-location-details (location-id uint))
  (map-get? storage-locations { location-id: location-id })
)

;; Get purchase order details
(define-read-only (get-purchase-order (order-id uint))
  (map-get? purchase-orders { order-id: order-id })
)

;; Get demand history
(define-read-only (get-demand-history (location-id uint) (part-number (string-ascii 50)) (period uint))
  (map-get? demand-history { location-id: location-id, part-number: part-number, period: period })
)

;; Check if reorder is needed
(define-read-only (needs-reorder (location-id uint) (part-number (string-ascii 50)))
  (match (map-get? inventory-items { location-id: location-id, part-number: part-number })
    inventory-data (<= (get current-stock inventory-data) (get reorder-point inventory-data))
    false
  )
)

;; Get cost optimization data
(define-read-only (get-cost-optimization (location-id uint) (part-number (string-ascii 50)))
  (map-get? cost-optimization { location-id: location-id, part-number: part-number })
)

;; Calculate total inventory value at location
(define-read-only (calculate-location-inventory-value (location-id uint))
  ;; This would require iteration in a real implementation
  ;; For now, return a placeholder
  (ok u0)
)

;; Private Functions

;; Check if reorder point is reached and trigger order
(define-private (check-reorder-point 
  (location-id uint) 
  (part-number (string-ascii 50)) 
  (current-stock uint) 
  (reorder-point uint) 
  (supplier-id uint))
  (if (<= current-stock reorder-point)
      (begin
        ;; Auto-generate reorder suggestion
        ;; In a real implementation, this would create a suggested purchase order
        true
      )
      false
  )
)

;; Receive inventory from delivered order
(define-private (receive-order-inventory (order-id uint))
  (match (map-get? purchase-orders { order-id: order-id })
    order-data
    (let
      ((location-id (get location-id order-data))
       (part-number (get part-number order-data))
       (quantity (get quantity order-data)))
      (match (map-get? inventory-items { location-id: location-id, part-number: part-number })
        inventory-data
        (begin
          (map-set inventory-items
            { location-id: location-id, part-number: part-number }
            (merge inventory-data { current-stock: (+ (get current-stock inventory-data) quantity) })
          )
          true
        )
        false
      )
    )
    false
  )
)

;; Update demand forecast based on historical data
(define-private (update-demand-forecast (location-id uint) (part-number (string-ascii 50)) (latest-demand uint))
  (match (map-get? inventory-items { location-id: location-id, part-number: part-number })
    inventory-data
    (let
      ((current-forecast (get demand-forecast inventory-data))
       ;; Simple moving average - in real implementation would use more sophisticated forecasting
       (new-forecast (/ (+ current-forecast latest-demand) u2)))
      (map-set inventory-items
        { location-id: location-id, part-number: part-number }
        (merge inventory-data { demand-forecast: new-forecast })
      )
      new-forecast
    )
    u0
  )
)

;; Calculate Economic Order Quantity (EOQ)
(define-private (calculate-economic-order-quantity (annual-demand uint) (ordering-cost uint) (holding-cost-rate uint))
  ;; EOQ = sqrt((2 * D * S) / H)
  ;; Simplified calculation - in real implementation would use proper square root
  (let
    ((numerator (* (* u2 annual-demand) ordering-cost))
     (eoq-squared (/ numerator holding-cost-rate)))
    ;; Simplified square root approximation
    (if (> eoq-squared u10000)
        u100
        (if (> eoq-squared u2500)
            u50
            (if (> eoq-squared u900)
                u30
                (if (> eoq-squared u400)
                    u20
                    u10
                )
            )
        )
    )
  )
)

