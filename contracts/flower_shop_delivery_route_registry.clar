;; title: flower_shop_delivery_route_registry
;; version: 1.0.0
;; summary: Smart contract for Flower Shop Delivery Route Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-INVALID-ROUTE u400)
(define-constant ERR-ROUTE-EXISTS u409)

(define-data-var next-route-id uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map routes
  { route-id: uint }
  {
    name: (string-ascii 100),
    driver-address: principal,
    stops: uint,
    distance-km: uint,
    created-at: uint,
    is-active: bool
  }
)

(define-map driver-routes
  { driver: principal }
  { route-ids: (list 20 uint) }
)

(define-map route-deliveries
  { route-id: uint, stop-number: uint }
  {
    address: (string-ascii 100),
    recipient: (string-ascii 50),
    delivered: bool
  }
)

(define-read-only (get-route (route-id uint))
  (map-get? routes { route-id: route-id })
)

(define-read-only (get-driver-routes (driver principal))
  (map-get? driver-routes { driver: driver })
)

(define-read-only (get-route-delivery (route-id uint) (stop uint))
  (map-get? route-deliveries { route-id: route-id, stop-number: stop })
)

(define-public (register-route
  (name (string-ascii 100))
  (driver principal)
  (stops uint)
  (distance-km uint)
)
  (let ((route-id (var-get next-route-id)))
    (if (> stops u0)
      (begin
        (map-set routes
          { route-id: route-id }
          {
            name: name,
            driver-address: driver,
            stops: stops,
            distance-km: distance-km,
            created-at: burn-block-height,
            is-active: true
          }
        )
        (var-set next-route-id (+ route-id u1))
        (ok route-id)
      )
      (err ERR-INVALID-ROUTE)
    )
  )
)

(define-public (add-delivery-stop
  (route-id uint)
  (stop-number uint)
  (address (string-ascii 100))
  (recipient (string-ascii 50))
)
  (let ((route (map-get? routes { route-id: route-id })))
    (if (is-some route)
      (if (<= stop-number (get stops (unwrap-panic route)))
        (begin
          (map-set route-deliveries
            { route-id: route-id, stop-number: stop-number }
            {
              address: address,
              recipient: recipient,
              delivered: false
            }
          )
          (ok true)
        )
        (err ERR-INVALID-ROUTE)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (mark-delivery-complete
  (route-id uint)
  (stop-number uint)
)
  (let ((delivery (map-get? route-deliveries { route-id: route-id, stop-number: stop-number })))
    (if (is-some delivery)
      (begin
        (map-set route-deliveries
          { route-id: route-id, stop-number: stop-number }
          (merge (unwrap-panic delivery) { delivered: true })
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (deactivate-route (route-id uint))
  (if (is-eq (var-get contract-owner) tx-sender)
    (let ((route (map-get? routes { route-id: route-id })))
      (if (is-some route)
        (begin
          (map-set routes
            { route-id: route-id }
            (merge (unwrap-panic route) { is-active: false })
          )
          (ok true)
        )
        (err ERR-NOT-FOUND)
      )
    )
    (err ERR-UNAUTHORIZED)
  )
)
