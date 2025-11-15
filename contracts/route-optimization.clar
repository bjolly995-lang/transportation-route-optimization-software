;; Transportation Route Optimization Contract
;; Handles algorithmic routing, real-time adjustments, fuel efficiency, and performance metrics

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-INVALID-ROUTE (err u101))
(define-constant ERR-INVALID-VEHICLE (err u102))
(define-constant ERR-INVALID-STOP (err u103))
(define-constant MAX-ROUTES u10000)
(define-constant MAX-STOPS-PER-ROUTE u100)

(define-data-var route-counter uint u0)
(define-data-var vehicle-counter uint u0)
(define-data-var total-distance-miles uint u0)
(define-data-var total-fuel-savings uint u0)

(define-map routes
  { route-id: uint }
  {
    creator: principal,
    name: (string-ascii 64),
    status: (string-ascii 16),
    total-distance: uint,
    estimated-fuel: uint,
    stop-count: uint,
    created-at: uint
  }
)

(define-map vehicles
  { vehicle-id: uint }
  {
    owner: principal,
    vehicle-type: (string-ascii 32),
    fuel-economy: uint,
    capacity: uint,
    current-route: (optional uint)
  }
)

(define-map route-stops
  { stop-id: uint }
  {
    route-id: uint,
    sequence: uint,
    distance-from-prev: uint,
    latitude: uint,
    longitude: uint,
    delivery-time: uint
  }
)

(define-map route-performance
  { performance-id: uint }
  {
    route-id: uint,
    vehicle-id: uint,
    actual-distance: uint,
    actual-fuel: uint,
    completion-time: uint,
    efficiency-score: uint
  }
)

(define-map real-time-updates
  { update-id: uint }
  {
    route-id: uint,
    timestamp: uint,
    current-stop: uint,
    eta-minutes: uint,
    status-message: (string-ascii 128)
  }
)

(define-public (register-vehicle
  (vehicle-type (string-ascii 32))
  (fuel-economy uint)
  (capacity uint)
)
  (let
    (
      (new-id (+ (var-get vehicle-counter) u1))
    )
    (asserts! (> fuel-economy u0) ERR-INVALID-VEHICLE)
    (map-set vehicles
      { vehicle-id: new-id }
      {
        owner: tx-sender,
        vehicle-type: vehicle-type,
        fuel-economy: fuel-economy,
        capacity: capacity,
        current-route: none
      }
    )
    (var-set vehicle-counter new-id)
    (ok new-id)
  )
)

(define-public (create-route
  (name (string-ascii 64))
  (total-distance uint)
  (stop-count uint)
)
  (let
    (
      (new-id (+ (var-get route-counter) u1))
    )
    (asserts! (< new-id MAX-ROUTES) ERR-INVALID-ROUTE)
    (asserts! (< stop-count MAX-STOPS-PER-ROUTE) ERR-INVALID-ROUTE)
    (let
      (
        (estimated-fuel (calculate-fuel-consumption total-distance u15))
      )
      (map-set routes
        { route-id: new-id }
        {
          creator: tx-sender,
          name: name,
          status: "draft",
          total-distance: total-distance,
          estimated-fuel: estimated-fuel,
          stop-count: stop-count,
          created-at: burn-block-height
        }
      )
    )
    (var-set route-counter new-id)
    (ok new-id)
  )
)

(define-public (add-route-stop
  (route-id uint)
  (sequence uint)
  (distance-from-prev uint)
  (latitude uint)
  (longitude uint)
  (delivery-time uint)
)
  (let
    (
      (route (map-get? routes { route-id: route-id }))
      (stop-id (+ (var-get vehicle-counter) u1))
    )
    (match route
      route-data
      (begin
        (asserts! (is-eq tx-sender (get creator route-data)) ERR-UNAUTHORIZED)
        (asserts! (< sequence MAX-STOPS-PER-ROUTE) ERR-INVALID-STOP)
        (map-set route-stops
          { stop-id: stop-id }
          {
            route-id: route-id,
            sequence: sequence,
            distance-from-prev: distance-from-prev,
            latitude: latitude,
            longitude: longitude,
            delivery-time: delivery-time
          }
        )
        (ok stop-id)
      )
      ERR-INVALID-ROUTE
    )
  )
)

(define-public (optimize-route (route-id uint))
  (let
    (
      (route (map-get? routes { route-id: route-id }))
    )
    (match route
      route-data
      (begin
        (asserts! (is-eq tx-sender (get creator route-data)) ERR-UNAUTHORIZED)
        (let
          (
            (optimized-distance (calculate-optimized-distance (get total-distance route-data)))
            (fuel-savings (calculate-fuel-consumption (get total-distance route-data) u15))
          )
          (map-set routes
            { route-id: route-id }
            (merge route-data
              {
                status: "optimized",
                total-distance: optimized-distance
              }
            )
          )
          (var-set total-fuel-savings (+ (var-get total-fuel-savings) fuel-savings))
          (ok true)
        )
      )
      ERR-INVALID-ROUTE
    )
  )
)

(define-public (assign-vehicle-to-route (route-id uint) (vehicle-id uint))
  (let
    (
      (route (map-get? routes { route-id: route-id }))
      (vehicle (map-get? vehicles { vehicle-id: vehicle-id }))
    )
    (match route
      route-info
      (match vehicle
        vehicle-info
        (begin
          (asserts! (is-eq tx-sender (get creator route-info)) ERR-UNAUTHORIZED)
          (map-set vehicles
            { vehicle-id: vehicle-id }
            (merge vehicle-info { current-route: (some route-id) })
          )
          (ok true)
        )
        ERR-INVALID-VEHICLE
      )
      ERR-INVALID-ROUTE
    )
  )
)

(define-public (record-route-performance
  (route-id uint)
  (vehicle-id uint)
  (actual-distance uint)
  (actual-fuel uint)
  (completion-time uint)
)
  (let
    (
      (perf-id (+ (var-get vehicle-counter) u1))
      (efficiency (calculate-efficiency-score actual-distance actual-fuel))
    )
    (map-set route-performance
      { performance-id: perf-id }
      {
        route-id: route-id,
        vehicle-id: vehicle-id,
        actual-distance: actual-distance,
        actual-fuel: actual-fuel,
        completion-time: completion-time,
        efficiency-score: efficiency
      }
    )
    (var-set total-distance-miles (+ (var-get total-distance-miles) actual-distance))
    (ok perf-id)
  )
)

(define-public (update-route-status (route-id uint) (current-stop uint) (eta-minutes uint) (message (string-ascii 128)))
  (let
    (
      (update-id (+ (var-get vehicle-counter) u1))
    )
    (map-set real-time-updates
      { update-id: update-id }
      {
        route-id: route-id,
        timestamp: burn-block-height,
        current-stop: current-stop,
        eta-minutes: eta-minutes,
        status-message: message
      }
    )
    (ok update-id)
  )
)

(define-private (calculate-fuel-consumption (distance uint) (mpg uint))
  (/ distance mpg)
)

(define-private (calculate-optimized-distance (original-distance uint))
  (let
    (
      (reduction (/ original-distance u20))
    )
    (- original-distance reduction)
  )
)

(define-private (calculate-efficiency-score (distance uint) (fuel uint))
  (let
    (
      (base-score (/ (* distance u100) (+ fuel u1)))
    )
    (if (> base-score u100)
      u100
      base-score
    )
  )
)

(define-read-only (get-route (route-id uint))
  (map-get? routes { route-id: route-id })
)

(define-read-only (get-vehicle (vehicle-id uint))
  (map-get? vehicles { vehicle-id: vehicle-id })
)

(define-read-only (get-route-stop (stop-id uint))
  (map-get? route-stops { stop-id: stop-id })
)

(define-read-only (get-route-performance (perf-id uint))
  (map-get? route-performance { performance-id: perf-id })
)

(define-read-only (get-real-time-update (update-id uint))
  (map-get? real-time-updates { update-id: update-id })
)

(define-read-only (get-total-distance)
  (var-get total-distance-miles)
)

(define-read-only (get-total-fuel-savings)
  (var-get total-fuel-savings)
)

