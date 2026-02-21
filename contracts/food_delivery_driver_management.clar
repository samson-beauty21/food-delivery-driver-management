;; title: food_delivery_driver_management
;; version: 1.0.0
;; summary: Smart contract for Food Delivery Driver Management

;; Error constants
(define-constant ERR-UNAUTHORIZED (err u1))
(define-constant ERR-NOT-FOUND (err u2))
(define-constant ERR-INVALID-STATUS (err u3))
(define-constant ERR-ALREADY-EXISTS (err u4))
(define-constant ERR-INSUFFICIENT-RATING (err u5))
(define-constant ERR-INVALID-INPUT (err u6))

;; Data structures
(define-map drivers
  { driver-id: principal }
  {
    name: (string-ascii 100),
    phone: (string-ascii 20),
    vehicle-type: (string-ascii 50),
    status: (string-ascii 20),
    rating: uint,
    total-deliveries: uint,
    joined-at: uint,
    is-active: bool
  }
)

(define-map delivery-history
  { driver-id: principal, delivery-id: uint }
  {
    customer-id: principal,
    pickup-location: (string-ascii 200),
    delivery-location: (string-ascii 200),
    delivery-time: uint,
    status: (string-ascii 20),
    amount: uint,
    rating-given: uint
  }
)

(define-map driver-ratings
  { driver-id: principal }
  {
    total-rating: uint,
    rating-count: uint,
    average-rating: uint
  }
)

(define-data-var next-delivery-id uint u1)
(define-data-var platform-fee-percent uint u5)
(define-data-var contract-owner principal tx-sender)

;; Register a new driver
(define-public (register-driver (name (string-ascii 100)) (phone (string-ascii 20)) (vehicle-type (string-ascii 50)))
  (let ((driver-principal tx-sender))
    (if (is-some (map-get? drivers { driver-id: driver-principal }))
      ERR-ALREADY-EXISTS
      (begin
        (map-set drivers
          { driver-id: driver-principal }
          {
            name: name,
            phone: phone,
            vehicle-type: vehicle-type,
            status: "available",
            rating: u0,
            total-deliveries: u0,
            joined-at: burn-block-height,
            is-active: true
          }
        )
        (map-set driver-ratings
          { driver-id: driver-principal }
          {
            total-rating: u0,
            rating-count: u0,
            average-rating: u0
          }
        )
        (ok true)
      )
    )
  )
)

;; Update driver status
(define-public (update-driver-status (new-status (string-ascii 20)))
  (let ((driver-principal tx-sender))
    (match (map-get? drivers { driver-id: driver-principal })
      driver-data
      (if (or (is-eq new-status "available") (is-eq new-status "busy") (is-eq new-status "offline"))
        (begin
          (map-set drivers
            { driver-id: driver-principal }
            (merge driver-data { status: new-status })
          )
          (ok true)
        )
        ERR-INVALID-STATUS
      )
      ERR-NOT-FOUND
    )
  )
)

;; Record a delivery completion
(define-public (complete-delivery (driver-id principal) (customer-id principal) (pickup-location (string-ascii 200)) (delivery-location (string-ascii 200)) (amount uint))
  (let ((delivery-id (var-get next-delivery-id)))
    (if (is-eq tx-sender (var-get contract-owner))
      (match (map-get? drivers { driver-id: driver-id })
        driver-data
        (begin
          (map-set delivery-history
            { driver-id: driver-id, delivery-id: delivery-id }
            {
              customer-id: customer-id,
              pickup-location: pickup-location,
              delivery-location: delivery-location,
              delivery-time: burn-block-height,
              status: "completed",
              amount: amount,
              rating-given: u0
            }
          )
          (map-set drivers
            { driver-id: driver-id }
            (merge driver-data { total-deliveries: (+ (get total-deliveries driver-data) u1) })
          )
          (var-set next-delivery-id (+ delivery-id u1))
          (ok delivery-id)
        )
        ERR-NOT-FOUND
      )
      ERR-UNAUTHORIZED
    )
  )
)

;; Rate a driver for a delivery
(define-public (rate-driver (driver-id principal) (delivery-id uint) (rating uint))
  (if (and (>= rating u1) (<= rating u5))
    (match (map-get? delivery-history { driver-id: driver-id, delivery-id: delivery-id })
      delivery-data
      (begin
        (map-set delivery-history
          { driver-id: driver-id, delivery-id: delivery-id }
          (merge delivery-data { rating-given: rating })
        )
        (match (map-get? driver-ratings { driver-id: driver-id })
          rating-data
          (let ((new-total (+ (get total-rating rating-data) rating))
                (new-count (+ (get rating-count rating-data) u1)))
            (map-set driver-ratings
              { driver-id: driver-id }
              {
                total-rating: new-total,
                rating-count: new-count,
                average-rating: (/ new-total new-count)
              }
            )
            (ok true)
          )
          ERR-NOT-FOUND
        )
      )
      ERR-NOT-FOUND
    )
    ERR-INVALID-INPUT
  )
)

;; Deactivate a driver
(define-public (deactivate-driver (driver-id principal))
  (if (is-eq tx-sender (var-get contract-owner))
    (match (map-get? drivers { driver-id: driver-id })
      driver-data
      (begin
        (map-set drivers
          { driver-id: driver-id }
          (merge driver-data { is-active: false, status: "offline" })
        )
        (ok true)
      )
      ERR-NOT-FOUND
    )
    ERR-UNAUTHORIZED
  )
)

;; Read-only: Get driver information
(define-read-only (get-driver-info (driver-id principal))
  (map-get? drivers { driver-id: driver-id })
)

;; Read-only: Get driver rating information
(define-read-only (get-driver-rating (driver-id principal))
  (map-get? driver-ratings { driver-id: driver-id })
)

;; Read-only: Get delivery history
(define-read-only (get-delivery-history (driver-id principal) (delivery-id uint))
  (map-get? delivery-history { driver-id: driver-id, delivery-id: delivery-id })
)

;; Read-only: Check if driver is active
(define-read-only (is-driver-active (driver-id principal))
  (match (map-get? drivers { driver-id: driver-id })
    driver-data (get is-active driver-data)
    false
  )
)
