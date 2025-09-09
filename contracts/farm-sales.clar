;; Farm Sales - Direct Farm Marketing Platform
;; A smart contract for small-scale farmers to manage product listings, orders, and payments

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u1))
(define-constant ERR-PRODUCT-NOT-FOUND (err u2))
(define-constant ERR-INSUFFICIENT-STOCK (err u3))
(define-constant ERR-ORDER-NOT-FOUND (err u4))
(define-constant ERR-INVALID-AMOUNT (err u5))
(define-constant ERR-ALREADY-DELIVERED (err u6))
(define-constant ERR-ORDER-NOT-PENDING (err u7))
(define-constant ERR-PAYMENT-FAILED (err u8))

;; Data variables
(define-data-var next-product-id uint u1)
(define-data-var next-order-id uint u1)
(define-data-var contract-owner principal tx-sender)

;; Data maps
(define-map products
  uint
  {
    farmer: principal,
    name: (string-ascii 64),
    description: (string-ascii 256),
    price-per-unit: uint,
    stock-quantity: uint,
    category: (string-ascii 32),
    delivery-zones: (list 10 (string-ascii 32)),
    active: bool
  }
)

(define-map orders
  uint
  {
    customer: principal,
    product-id: uint,
    quantity: uint,
    total-amount: uint,
    delivery-address: (string-ascii 128),
    delivery-zone: (string-ascii 32),
    status: (string-ascii 16),
    created-at: uint,
    delivered-at: (optional uint)
  }
)

(define-map farmer-profiles
  principal
  {
    farm-name: (string-ascii 64),
    location: (string-ascii 64),
    contact-info: (string-ascii 128),
    certified-organic: bool,
    rating: uint,
    total-sales: uint
  }
)

(define-map customer-profiles
  principal
  {
    name: (string-ascii 64),
    delivery-address: (string-ascii 128),
    preferred-zone: (string-ascii 32),
    total-orders: uint
  }
)

;; Public functions

;; Register farmer profile
(define-public (register-farmer (farm-name (string-ascii 64)) 
                               (location (string-ascii 64)) 
                               (contact-info (string-ascii 128)) 
                               (certified-organic bool))
  (begin
    (map-set farmer-profiles
      tx-sender
      {
        farm-name: farm-name,
        location: location,
        contact-info: contact-info,
        certified-organic: certified-organic,
        rating: u0,
        total-sales: u0
      }
    )
    (ok true)
  )
)

;; Register customer profile
(define-public (register-customer (name (string-ascii 64))
                                 (delivery-address (string-ascii 128))
                                 (preferred-zone (string-ascii 32)))
  (begin
    (map-set customer-profiles
      tx-sender
      {
        name: name,
        delivery-address: delivery-address,
        preferred-zone: preferred-zone,
        total-orders: u0
      }
    )
    (ok true)
  )
)

;; Add product listing
(define-public (add-product (name (string-ascii 64))
                           (description (string-ascii 256))
                           (price-per-unit uint)
                           (stock-quantity uint)
                           (category (string-ascii 32))
                           (delivery-zones (list 10 (string-ascii 32))))
  (let ((product-id (var-get next-product-id)))
    (asserts! (> price-per-unit u0) ERR-INVALID-AMOUNT)
    (asserts! (> stock-quantity u0) ERR-INVALID-AMOUNT)
    (map-set products
      product-id
      {
        farmer: tx-sender,
        name: name,
        description: description,
        price-per-unit: price-per-unit,
        stock-quantity: stock-quantity,
        category: category,
        delivery-zones: delivery-zones,
        active: true
      }
    )
    (var-set next-product-id (+ product-id u1))
    (ok product-id)
  )
)

;; Update product stock
(define-public (update-stock (product-id uint) (new-quantity uint))
  (let ((product (unwrap! (map-get? products product-id) ERR-PRODUCT-NOT-FOUND)))
    (asserts! (is-eq (get farmer product) tx-sender) ERR-NOT-AUTHORIZED)
    (map-set products
      product-id
      (merge product { stock-quantity: new-quantity })
    )
    (ok true)
  )
)

;; Toggle product active status
(define-public (toggle-product-status (product-id uint))
  (let ((product (unwrap! (map-get? products product-id) ERR-PRODUCT-NOT-FOUND)))
    (asserts! (is-eq (get farmer product) tx-sender) ERR-NOT-AUTHORIZED)
    (map-set products
      product-id
      (merge product { active: (not (get active product)) })
    )
    (ok true)
  )
)

;; Place order
(define-public (place-order (product-id uint)
                           (quantity uint)
                           (delivery-address (string-ascii 128))
                           (delivery-zone (string-ascii 32)))
  (let (
    (product (unwrap! (map-get? products product-id) ERR-PRODUCT-NOT-FOUND))
    (order-id (var-get next-order-id))
    (total-amount (* (get price-per-unit product) quantity))
  )
    (asserts! (get active product) ERR-PRODUCT-NOT-FOUND)
    (asserts! (>= (get stock-quantity product) quantity) ERR-INSUFFICIENT-STOCK)
    (asserts! (> quantity u0) ERR-INVALID-AMOUNT)
    
    ;; Process payment (simplified - in reality would integrate with payment processor)
    (try! (stx-transfer? total-amount tx-sender (get farmer product)))
    
    ;; Update product stock
    (map-set products
      product-id
      (merge product { stock-quantity: (- (get stock-quantity product) quantity) })
    )
    
    ;; Create order record
    (map-set orders
      order-id
      {
        customer: tx-sender,
        product-id: product-id,
        quantity: quantity,
        total-amount: total-amount,
        delivery-address: delivery-address,
        delivery-zone: delivery-zone,
        status: "pending",
        created-at: stacks-block-height,
        delivered-at: none
      }
    )
    
    ;; Update customer profile
    (match (map-get? customer-profiles tx-sender)
      customer (map-set customer-profiles
                      tx-sender
                      (merge customer { total-orders: (+ (get total-orders customer) u1) }))
      (map-set customer-profiles
                tx-sender
                {
                  name: "",
                  delivery-address: delivery-address,
                  preferred-zone: delivery-zone,
                  total-orders: u1
                })
    )
    
    (var-set next-order-id (+ order-id u1))
    (ok order-id)
  )
)

;; Mark order as delivered (farmer only)
(define-public (mark-delivered (order-id uint))
  (let ((order (unwrap! (map-get? orders order-id) ERR-ORDER-NOT-FOUND)))
    (let ((product (unwrap! (map-get? products (get product-id order)) ERR-PRODUCT-NOT-FOUND)))
      (asserts! (is-eq (get farmer product) tx-sender) ERR-NOT-AUTHORIZED)
      (asserts! (is-eq (get status order) "pending") ERR-ORDER-NOT-PENDING)
      (map-set orders
        order-id
        (merge order {
          status: "delivered",
          delivered-at: (some stacks-block-height)
        })
      )
      
      ;; Update farmer total sales
      (match (map-get? farmer-profiles tx-sender)
        farmer (map-set farmer-profiles
                       tx-sender
                       (merge farmer { total-sales: (+ (get total-sales farmer) (get total-amount order)) }))
        true
      )
      (ok true)
    )
  )
)

;; Cancel order (customer only, before delivery)
(define-public (cancel-order (order-id uint))
  (let ((order (unwrap! (map-get? orders order-id) ERR-ORDER-NOT-FOUND)))
    (asserts! (is-eq (get customer order) tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status order) "pending") ERR-ORDER-NOT-PENDING)
    
    ;; Refund customer
    (let ((product (unwrap! (map-get? products (get product-id order)) ERR-PRODUCT-NOT-FOUND)))
      (try! (stx-transfer? (get total-amount order) (get farmer product) tx-sender))
      
      ;; Restore product stock
      (map-set products
        (get product-id order)
        (merge product { stock-quantity: (+ (get stock-quantity product) (get quantity order)) })
      )
      
      ;; Update order status
      (map-set orders
        order-id
        (merge order { status: "cancelled" })
      )
      (ok true)
    )
  )
)

;; Read-only functions

;; Get product details
(define-read-only (get-product (product-id uint))
  (map-get? products product-id)
)

;; Get order details
(define-read-only (get-order (order-id uint))
  (map-get? orders order-id)
)

;; Get farmer profile
(define-read-only (get-farmer-profile (farmer principal))
  (map-get? farmer-profiles farmer)
)

;; Get customer profile
(define-read-only (get-customer-profile (customer principal))
  (map-get? customer-profiles customer)
)

;; Get next product ID
(define-read-only (get-next-product-id)
  (var-get next-product-id)
)

;; Get next order ID
(define-read-only (get-next-order-id)
  (var-get next-order-id)
)

;; Check if product is available
(define-read-only (is-product-available (product-id uint))
  (match (map-get? products product-id)
    product (and (get active product) (> (get stock-quantity product) u0))
    false
  )
)

;; Get contract stats
(define-read-only (get-contract-stats)
  {
    total-products: (- (var-get next-product-id) u1),
    total-orders: (- (var-get next-order-id) u1),
    contract-owner: (var-get contract-owner)
  }
)


;; title: farm-sales
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

