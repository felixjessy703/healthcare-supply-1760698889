;; Medical Inventory Optimizer Contract
;; Optimize hospital medical inventory and supply management, track usage patterns, 
;; manage expiration dates, coordinate procurement, and reduce healthcare supply costs

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_ITEM_NOT_FOUND (err u101))
(define-constant ERR_INSUFFICIENT_QUANTITY (err u102))
(define-constant ERR_ITEM_EXPIRED (err u103))
(define-constant ERR_INVALID_PARAMETERS (err u104))
(define-constant ERR_SUPPLIER_NOT_FOUND (err u105))
(define-constant ERR_ORDER_NOT_FOUND (err u106))
(define-constant MINIMUM_STOCK_LEVEL u10)
(define-constant EXPIRY_WARNING_DAYS u30)

;; Data Variables
(define-data-var next-item-id uint u1)
(define-data-var next-order-id uint u1)
(define-data-var next-supplier-id uint u1)
(define-data-var contract-admin principal CONTRACT_OWNER)
(define-data-var total-inventory-value uint u0)
(define-data-var total-items-managed uint u0)
(define-data-var emergency-reorder-enabled bool true)

;; Data Maps
(define-map inventory-items 
    uint 
    {
        name: (string-ascii 100),
        category: (string-ascii 50),
        current-quantity: uint,
        minimum-threshold: uint,
        unit-cost: uint,
        expiry-date: uint,
        supplier-id: uint,
        location: (string-ascii 100),
        last-updated: uint,
        is-critical: bool,
        usage-rate: uint,
        total-consumed: uint
    }
)

(define-map suppliers 
    uint 
    {
        name: (string-ascii 100),
        contact: (string-ascii 200),
        rating: uint,
        delivery-time: uint,
        is-approved: bool,
        total-orders: uint,
        performance-score: uint,
        last-delivery: uint
    }
)

(define-map purchase-orders 
    uint 
    {
        item-id: uint,
        supplier-id: uint,
        quantity: uint,
        unit-price: uint,
        total-cost: uint,
        order-date: uint,
        expected-delivery: uint,
        status: (string-ascii 20),
        ordered-by: principal,
        is-emergency: bool
    }
)

(define-map usage-analytics 
    uint 
    {
        item-id: uint,
        weekly-consumption: uint,
        monthly-consumption: uint,
        seasonal-factor: uint,
        predicted-demand: uint,
        last-calculation: uint,
        trend-direction: (string-ascii 20)
    }
)

(define-map authorized-personnel principal bool)
(define-map hospital-departments (string-ascii 50) uint)
(define-map cost-savings-metrics uint { period: (string-ascii 20), amount: uint, percentage: uint })

;; Utility Functions
(define-private (min-uint (a uint) (b uint))
    (if (< a b) a b)
)

;; Authorization Functions
(define-private (is-authorized (user principal))
    (or 
        (is-eq user (var-get contract-admin))
        (default-to false (map-get? authorized-personnel user))
    )
)

(define-public (add-authorized-personnel (user principal))
    (begin
        (asserts! (is-eq tx-sender (var-get contract-admin)) ERR_UNAUTHORIZED)
        (ok (map-set authorized-personnel user true))
    )
)

(define-public (remove-authorized-personnel (user principal))
    (begin
        (asserts! (is-eq tx-sender (var-get contract-admin)) ERR_UNAUTHORIZED)
        (ok (map-delete authorized-personnel user))
    )
)

;; Inventory Management Functions
(define-public (add-inventory-item 
    (name (string-ascii 100))
    (category (string-ascii 50))
    (quantity uint)
    (min-threshold uint)
    (unit-cost uint)
    (expiry-date uint)
    (supplier-id uint)
    (location (string-ascii 100))
    (is-critical bool)
)
    (let 
        (
            (item-id (var-get next-item-id))
            (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
        )
        (asserts! (is-authorized tx-sender) ERR_UNAUTHORIZED)
        (asserts! (> quantity u0) ERR_INVALID_PARAMETERS)
        (asserts! (> expiry-date current-time) ERR_INVALID_PARAMETERS)
        (asserts! (is-some (map-get? suppliers supplier-id)) ERR_SUPPLIER_NOT_FOUND)
        
        (map-set inventory-items item-id {
            name: name,
            category: category,
            current-quantity: quantity,
            minimum-threshold: min-threshold,
            unit-cost: unit-cost,
            expiry-date: expiry-date,
            supplier-id: supplier-id,
            location: location,
            last-updated: current-time,
            is-critical: is-critical,
            usage-rate: u0,
            total-consumed: u0
        })
        
        (var-set next-item-id (+ item-id u1))
        (var-set total-inventory-value (+ (var-get total-inventory-value) (* quantity unit-cost)))
        (var-set total-items-managed (+ (var-get total-items-managed) u1))
        (ok item-id)
    )
)

(define-public (update-inventory-quantity (item-id uint) (new-quantity uint) (consumption uint))
    (let 
        (
            (item (unwrap! (map-get? inventory-items item-id) ERR_ITEM_NOT_FOUND))
            (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
            (updated-consumed (+ (get total-consumed item) consumption))
        )
        (asserts! (is-authorized tx-sender) ERR_UNAUTHORIZED)
        (asserts! (>= (get current-quantity item) consumption) ERR_INSUFFICIENT_QUANTITY)
        
        (map-set inventory-items item-id (merge item {
            current-quantity: new-quantity,
            last-updated: current-time,
            total-consumed: updated-consumed,
            usage-rate: (if (> current-time (+ (get last-updated item) u86400))
                          (/ consumption (- current-time (get last-updated item)))
                          (get usage-rate item))
        }))
        
        ;; Trigger automatic reorder if below threshold
        (begin
            (if (and 
                    (< new-quantity (get minimum-threshold item))
                    (var-get emergency-reorder-enabled)
                    (get is-critical item)
                )
                (unwrap-panic (create-emergency-order item-id))
                u0
            )
            (ok true)
        )
    )
)

;; Supplier Management Functions
(define-public (register-supplier 
    (name (string-ascii 100))
    (contact (string-ascii 200))
    (delivery-time uint)
)
    (let 
        (
            (supplier-id (var-get next-supplier-id))
        )
        (asserts! (is-authorized tx-sender) ERR_UNAUTHORIZED)
        (asserts! (> delivery-time u0) ERR_INVALID_PARAMETERS)
        
        (map-set suppliers supplier-id {
            name: name,
            contact: contact,
            rating: u50,
            delivery-time: delivery-time,
            is-approved: false,
            total-orders: u0,
            performance-score: u50,
            last-delivery: u0
        })
        
        (var-set next-supplier-id (+ supplier-id u1))
        (ok supplier-id)
    )
)

(define-public (approve-supplier (supplier-id uint))
    (let 
        (
            (supplier (unwrap! (map-get? suppliers supplier-id) ERR_SUPPLIER_NOT_FOUND))
        )
        (asserts! (is-eq tx-sender (var-get contract-admin)) ERR_UNAUTHORIZED)
        (map-set suppliers supplier-id (merge supplier { is-approved: true }))
        (ok true)
    )
)

;; Purchase Order Management
(define-public (create-purchase-order 
    (item-id uint)
    (supplier-id uint)
    (quantity uint)
    (unit-price uint)
    (expected-delivery uint)
)
    (let 
        (
            (order-id (var-get next-order-id))
            (total-cost (* quantity unit-price))
            (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
        )
        (asserts! (is-authorized tx-sender) ERR_UNAUTHORIZED)
        (asserts! (is-some (map-get? inventory-items item-id)) ERR_ITEM_NOT_FOUND)
        (asserts! (is-some (map-get? suppliers supplier-id)) ERR_SUPPLIER_NOT_FOUND)
        (asserts! (> quantity u0) ERR_INVALID_PARAMETERS)
        
        (map-set purchase-orders order-id {
            item-id: item-id,
            supplier-id: supplier-id,
            quantity: quantity,
            unit-price: unit-price,
            total-cost: total-cost,
            order-date: current-time,
            expected-delivery: expected-delivery,
            status: "pending",
            ordered-by: tx-sender,
            is-emergency: false
        })
        
        ;; Update supplier order count
        (let 
            (
                (supplier (unwrap-panic (map-get? suppliers supplier-id)))
            )
            (map-set suppliers supplier-id 
                (merge supplier { total-orders: (+ (get total-orders supplier) u1) })
            )
        )
        
        (var-set next-order-id (+ order-id u1))
        (ok order-id)
    )
)

(define-private (create-emergency-order (item-id uint))
    (let 
        (
            (item (unwrap! (map-get? inventory-items item-id) ERR_ITEM_NOT_FOUND))
            (reorder-quantity (* (get minimum-threshold item) u3))
            (order-id (var-get next-order-id))
            (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
        )
        (map-set purchase-orders order-id {
            item-id: item-id,
            supplier-id: (get supplier-id item),
            quantity: reorder-quantity,
            unit-price: (get unit-cost item),
            total-cost: (* reorder-quantity (get unit-cost item)),
            order-date: current-time,
            expected-delivery: (+ current-time (* (get delivery-time 
                (unwrap-panic (map-get? suppliers (get supplier-id item)))) u86400)),
            status: "emergency",
            ordered-by: (var-get contract-admin),
            is-emergency: true
        })
        
        (var-set next-order-id (+ order-id u1))
        (ok order-id)
    )
)

(define-public (update-order-status (order-id uint) (status (string-ascii 20)))
    (let 
        (
            (order (unwrap! (map-get? purchase-orders order-id) ERR_ORDER_NOT_FOUND))
        )
        (asserts! (is-authorized tx-sender) ERR_UNAUTHORIZED)
        (map-set purchase-orders order-id (merge order { status: status }))
        
        ;; If delivered, update inventory
        (if (is-eq status "delivered")
            (receive-delivery order-id)
            (ok true)
        )
    )
)

(define-private (receive-delivery (order-id uint))
    (let 
        (
            (order (unwrap! (map-get? purchase-orders order-id) ERR_ORDER_NOT_FOUND))
            (item-id (get item-id order))
            (item (unwrap! (map-get? inventory-items item-id) ERR_ITEM_NOT_FOUND))
            (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
        )
        (map-set inventory-items item-id 
            (merge item { 
                current-quantity: (+ (get current-quantity item) (get quantity order)),
                last-updated: current-time
            })
        )
        
        ;; Update supplier performance
        (unwrap-panic (update-supplier-performance (get supplier-id order) current-time))
        (ok true)
    )
)

(define-private (update-supplier-performance (supplier-id uint) (delivery-time uint))
    (let 
        (
            (supplier (unwrap! (map-get? suppliers supplier-id) ERR_SUPPLIER_NOT_FOUND))
        )
        (map-set suppliers supplier-id 
            (merge supplier {
                last-delivery: delivery-time,
                performance-score: (min-uint u100 (+ (get performance-score supplier) u5))
            })
        )
        (ok true)
    )
)

;; Analytics and Reporting Functions
(define-public (calculate-usage-analytics (item-id uint))
    (let 
        (
            (item (unwrap! (map-get? inventory-items item-id) ERR_ITEM_NOT_FOUND))
            (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
            (weekly-usage (* (get usage-rate item) u604800))
            (monthly-usage (* weekly-usage u4))
            (predicted-demand (+ monthly-usage (/ monthly-usage u10)))
        )
        (asserts! (is-authorized tx-sender) ERR_UNAUTHORIZED)
        
        (map-set usage-analytics item-id {
            item-id: item-id,
            weekly-consumption: weekly-usage,
            monthly-consumption: monthly-usage,
            seasonal-factor: u100,
            predicted-demand: predicted-demand,
            last-calculation: current-time,
            trend-direction: "stable"
        })
        (ok true)
    )
)

;; Read-Only Functions
(define-read-only (get-inventory-item (item-id uint))
    (map-get? inventory-items item-id)
)

(define-read-only (get-supplier (supplier-id uint))
    (map-get? suppliers supplier-id)
)

(define-read-only (get-purchase-order (order-id uint))
    (map-get? purchase-orders order-id)
)

(define-read-only (get-usage-analytics (item-id uint))
    (map-get? usage-analytics item-id)
)

(define-read-only (get-low-stock-items)
    (let 
        (
            (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
        )
        (ok (var-get total-items-managed))
    )
)

(define-read-only (get-expiring-items)
    (let 
        (
            (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
            (warning-time (+ current-time (* EXPIRY_WARNING_DAYS u86400)))
        )
        (ok warning-time)
    )
)

(define-read-only (get-total-inventory-value)
    (ok (var-get total-inventory-value))
)

(define-read-only (get-contract-stats)
    (ok {
        total-items: (var-get total-items-managed),
        total-value: (var-get total-inventory-value),
        next-item-id: (var-get next-item-id),
        next-order-id: (var-get next-order-id),
        emergency-reorder-enabled: (var-get emergency-reorder-enabled)
    })
)

(define-read-only (is-item-expired (item-id uint))
    (let 
        (
            (item (map-get? inventory-items item-id))
            (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
        )
        (match item
            item-data (ok (>= current-time (get expiry-date item-data)))
            (err ERR_ITEM_NOT_FOUND)
        )
    )
)

;; Emergency Functions
(define-public (enable-emergency-reorder)
    (begin
        (asserts! (is-eq tx-sender (var-get contract-admin)) ERR_UNAUTHORIZED)
        (var-set emergency-reorder-enabled true)
        (ok true)
    )
)

(define-public (disable-emergency-reorder)
    (begin
        (asserts! (is-eq tx-sender (var-get contract-admin)) ERR_UNAUTHORIZED)
        (var-set emergency-reorder-enabled false)
        (ok true)
    )
)

