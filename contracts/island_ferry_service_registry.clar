;; title: island_ferry_service_registry
;; version: 1.0.0
;; summary: Smart contract for Island Ferry Service Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)

(define-data-var contract-owner principal tx-sender)
(define-data-var ferry-counter uint u0)

(define-map ferries
  { ferry-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    source-island: (string-ascii 50),
    destination-island: (string-ascii 50),
    capacity: uint,
    registration-block: uint,
    is-active: bool
  }
)

(define-map routes
  { route-id: uint }
  {
    ferry-id: uint,
    departure-time: uint,
    arrival-time: uint,
    price-per-passenger: uint,
    available-seats: uint
  }
)

(define-map operator-reputation
  { operator: principal }
  {
    total-trips: uint,
    successful-trips: uint,
    rating: uint
  }
)

(define-public (register-ferry (name (string-ascii 100)) (source (string-ascii 50)) (destination (string-ascii 50)) (capacity uint))
  (let ((ferry-id (var-get ferry-counter)))
    (if (< capacity u1)
      (err ERR-INVALID-INPUT)
      (begin
        (map-set ferries
          { ferry-id: ferry-id }
          {
            owner: tx-sender,
            name: name,
            source-island: source,
            destination-island: destination,
            capacity: capacity,
            registration-block: burn-block-height,
            is-active: true
          }
        )
        (var-set ferry-counter (+ ferry-id u1))
        (ok ferry-id)
      )
    )
  )
)

(define-public (deactivate-ferry (ferry-id uint))
  (let ((ferry (map-get? ferries { ferry-id: ferry-id })))
    (match ferry
      ferry-data
        (if (is-eq (get owner ferry-data) tx-sender)
          (ok (map-set ferries
            { ferry-id: ferry-id }
            (merge ferry-data { is-active: false })
          ))
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (schedule-route (ferry-id uint) (departure uint) (arrival uint) (price uint) (seats uint))
  (let ((ferry (map-get? ferries { ferry-id: ferry-id })) (route-id (var-get ferry-counter)))
    (match ferry
      ferry-data
        (if (and (is-eq (get owner ferry-data) tx-sender) (get is-active ferry-data))
          (begin
            (map-set routes
              { route-id: route-id }
              {
                ferry-id: ferry-id,
                departure-time: departure,
                arrival-time: arrival,
                price-per-passenger: price,
                available-seats: (min-of seats (get capacity ferry-data))
              }
            )
            (var-set ferry-counter (+ route-id u1))
            (ok route-id)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (update-operator-rating (operator principal) (successful uint) (total uint))
  (if (is-eq tx-sender (var-get contract-owner))
    (ok (map-set operator-reputation
      { operator: operator }
      {
        total-trips: total,
        successful-trips: successful,
        rating: (if (> total u0) (/ (* successful u100) total) u0)
      }
    ))
    (err ERR-UNAUTHORIZED)
  )
)

(define-read-only (get-ferry-details (ferry-id uint))
  (map-get? ferries { ferry-id: ferry-id })
)

(define-read-only (get-route-info (route-id uint))
  (map-get? routes { route-id: route-id })
)

(define-read-only (get-operator-stats (operator principal))
  (map-get? operator-reputation { operator: operator })
)

(define-private (min-of (a uint) (b uint))
  (if (< a b) a b)
)
