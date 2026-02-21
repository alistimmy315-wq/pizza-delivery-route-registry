;; title: pizza_delivery_route_registry
;; version: 1.0.0
;; summary: Smart contract for Pizza Delivery Route Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ROUTE-EXISTS u1001)
(define-constant ERR-INVALID-INPUT u1002)
(define-constant ERR-ROUTE-NOT-ACTIVE u1003)

(define-map routes
  { route-id: uint }
  {
    driver-address: principal,
    restaurant-address: (string-ascii 64),
    destination-zone: (string-ascii 32),
    estimated-time: uint,
    max-deliveries: uint,
    is-active: bool,
    created-at: uint,
    total-deliveries: uint
  }
)

(define-map route-assignments
  { assignment-id: uint }
  {
    route-id: uint,
    delivery-address: (string-ascii 128),
    order-id: (string-ascii 32),
    assigned-at: uint,
    completed: bool
  }
)

(define-map driver-stats
  { driver: principal }
  {
    total-routes: uint,
    active-routes: uint,
    total-deliveries-completed: uint,
    rating: uint
  }
)

(define-data-var next-route-id uint u1)
(define-data-var next-assignment-id uint u1)
(define-data-var contract-owner principal tx-sender)

(define-public (register-route (destination-zone (string-ascii 32)) (restaurant-address (string-ascii 64)) (estimated-time uint) (max-deliveries uint))
  (let
    ((route-id (var-get next-route-id)))
    (if (> max-deliveries u0)
      (begin
        (map-set routes
          { route-id: route-id }
          {
            driver-address: tx-sender,
            restaurant-address: restaurant-address,
            destination-zone: destination-zone,
            estimated-time: estimated-time,
            max-deliveries: max-deliveries,
            is-active: true,
            created-at: burn-block-height,
            total-deliveries: u0
          }
        )
        (map-set driver-stats
          { driver: tx-sender }
          {
            total-routes: (+ (default-to u0 (get total-routes (map-get? driver-stats { driver: tx-sender }))) u1),
            active-routes: (+ (default-to u0 (get active-routes (map-get? driver-stats { driver: tx-sender }))) u1),
            total-deliveries-completed: (default-to u0 (get total-deliveries-completed (map-get? driver-stats { driver: tx-sender }))),
            rating: u100
          }
        )
        (var-set next-route-id (+ route-id u1))
        (ok route-id)
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

(define-public (add-delivery-to-route (route-id uint) (delivery-address (string-ascii 128)) (order-id (string-ascii 32)))
  (let
    ((route (map-get? routes { route-id: route-id }))
     (assignment-id (var-get next-assignment-id)))
    (match route
      route-data
      (if (and (get is-active route-data) (< (get total-deliveries route-data) (get max-deliveries route-data)))
        (begin
          (map-set route-assignments
            { assignment-id: assignment-id }
            {
              route-id: route-id,
              delivery-address: delivery-address,
              order-id: order-id,
              assigned-at: burn-block-height,
              completed: false
            }
          )
          (map-set routes
            { route-id: route-id }
            (merge route-data { total-deliveries: (+ (get total-deliveries route-data) u1) })
          )
          (var-set next-assignment-id (+ assignment-id u1))
          (ok assignment-id)
        )
        (err ERR-ROUTE-NOT-ACTIVE)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (complete-delivery (assignment-id uint))
  (let
    ((assignment (map-get? route-assignments { assignment-id: assignment-id })))
    (match assignment
      assign-data
      (begin
        (map-set route-assignments
          { assignment-id: assignment-id }
          (merge assign-data { completed: true })
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (deactivate-route (route-id uint))
  (let
    ((route (map-get? routes { route-id: route-id })))
    (match route
      route-data
      (if (is-eq (get driver-address route-data) tx-sender)
        (begin
          (map-set routes
            { route-id: route-id }
            (merge route-data { is-active: false })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-route (route-id uint))
  (map-get? routes { route-id: route-id })
)

(define-read-only (get-assignment (assignment-id uint))
  (map-get? route-assignments { assignment-id: assignment-id })
)

(define-read-only (get-driver-stats (driver principal))
  (map-get? driver-stats { driver: driver })
)
