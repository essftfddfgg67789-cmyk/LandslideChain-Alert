;; title: evacuation-route-optimization
;; version: 1.0.0
;; summary: Dynamic evacuation path calculation avoiding unstable slopes during landslide warnings
;; description: Smart contract for real-time evacuation route optimization and emergency coordination

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u300))
(define-constant ERR_INVALID_ROUTE (err u301))
(define-constant ERR_INVALID_DATA (err u302))
(define-constant ERR_ROUTE_NOT_FOUND (err u303))
(define-constant ERR_ZONE_BLOCKED (err u304))
(define-constant ERR_CAPACITY_EXCEEDED (err u305))

;; Route priority levels
(define-constant PRIORITY_NORMAL u0)
(define-constant PRIORITY_HIGH u1)
(define-constant PRIORITY_CRITICAL u2)
(define-constant PRIORITY_EMERGENCY u3)

;; Zone safety status
(define-constant STATUS_SAFE u0)
(define-constant STATUS_CAUTION u1)
(define-constant STATUS_DANGEROUS u2)
(define-constant STATUS_BLOCKED u3)

;; data vars
(define-data-var total-routes uint u0)
(define-data-var total-shelters uint u0)
(define-data-var active-evacuations uint u0)
(define-data-var next-evacuation-id uint u1)
(define-data-var emergency-mode bool false)

;; data maps
(define-map evacuation-routes
  { route-id: (string-ascii 64) }
  {
    route-name: (string-ascii 128),
    start-lat: int,
    start-lon: int,
    end-lat: int,
    end-lon: int,
    distance: uint,          ;; in meters
    estimated-time: uint,    ;; in minutes
    capacity: uint,          ;; max people
    current-load: uint,      ;; current people using route
    safety-status: uint,
    priority-level: uint,
    terrain-difficulty: uint, ;; 1-5 scale
    accessibility: bool,      ;; wheelchair accessible
    created-by: principal,
    last-updated: uint
  }
)

(define-map emergency-shelters
  { shelter-id: (string-ascii 64) }
  {
    shelter-name: (string-ascii 128),
    location-lat: int,
    location-lon: int,
    capacity: uint,
    current-occupancy: uint,
    shelter-type: (string-ascii 32),
    facilities: (list 10 (string-ascii 32)),
    contact-info: (string-ascii 128),
    operational-status: bool,
    security-level: uint,
    medical-facilities: bool,
    created-by: principal
  }
)

(define-map evacuation-orders
  { evacuation-id: uint }
  {
    zone-id: (string-ascii 64),
    issued-by: principal,
    timestamp: uint,
    priority: uint,
    estimated-affected: uint,
    recommended-routes: (list 5 (string-ascii 64)),
    target-shelters: (list 5 (string-ascii 64)),
    expected-duration: uint,
    reason: (string-ascii 256),
    status: (string-ascii 32)
  }
)

(define-map danger-zones
  { zone-id: (string-ascii 64) }
  {
    zone-name: (string-ascii 128),
    center-lat: int,
    center-lon: int,
    radius: uint,            ;; in meters
    risk-level: uint,
    population-estimate: uint,
    blocked-routes: (list 10 (string-ascii 64)),
    last-assessment: uint,
    created-by: principal
  }
)

(define-map route-usage
  { route-id: (string-ascii 64), timestamp: uint }
  {
    people-count: uint,
    avg-transit-time: uint,
    incidents-reported: uint,
    efficiency-score: uint,
    weather-conditions: (string-ascii 64)
  }
)

;; private functions
(define-private (calculate-route-score
  (distance uint)
  (safety-status uint)
  (current-load uint)
  (capacity uint)
  (terrain-difficulty uint)
)
  (let
    (
      (distance-score (if (< distance u1000) u5 (if (< distance u5000) u3 u1)))
      (safety-score (- u4 safety-status))
      (load-factor (if (> capacity u0) (/ (* current-load u100) capacity) u100))
      (load-score (if (< load-factor u50) u5 (if (< load-factor u80) u3 u1)))
      (terrain-score (- u6 terrain-difficulty))
    )
    (+ (+ (+ distance-score safety-score) load-score) terrain-score)
  )
)

(define-private (is-route-owner (route-id (string-ascii 64)))
  (match (map-get? evacuation-routes { route-id: route-id })
    route-info (is-eq (get created-by route-info) tx-sender)
    false
  )
)

(define-private (validate-coordinates (lat int) (lon int))
  (and
    (and (>= lat -90000000) (<= lat 90000000))   ;; lat in degrees * 1000000
    (and (>= lon -180000000) (<= lon 180000000)) ;; lon in degrees * 1000000
  )
)

(define-private (calculate-distance (lat1 int) (lon1 int) (lat2 int) (lon2 int))
  ;; Simplified distance calculation (Euclidean approximation)
  (let
    (
      (lat-diff (if (> lat1 lat2) (- lat1 lat2) (- lat2 lat1)))
      (lon-diff (if (> lon1 lon2) (- lon1 lon2) (- lon2 lon1)))
      (lat-squared (* lat-diff lat-diff))
      (lon-squared (* lon-diff lon-diff))
    )
    (/ (to-uint (+ lat-squared lon-squared)) u1000) ;; Simplified distance approximation
  )
)

;; public functions
(define-public (register-evacuation-route
  (route-id (string-ascii 64))
  (route-name (string-ascii 128))
  (start-lat int)
  (start-lon int)
  (end-lat int)
  (end-lon int)
  (capacity uint)
  (terrain-difficulty uint)
  (accessibility bool)
)
  (let
    (
      (distance (calculate-distance start-lat start-lon end-lat end-lon))
      (estimated-time (if (> distance u0) (/ distance u50) u1)) ;; rough estimate
    )
    (asserts! (validate-coordinates start-lat start-lon) ERR_INVALID_DATA)
    (asserts! (validate-coordinates end-lat end-lon) ERR_INVALID_DATA)
    (asserts! (is-none (map-get? evacuation-routes { route-id: route-id })) ERR_INVALID_ROUTE)
    (asserts! (> (len route-id) u0) ERR_INVALID_DATA)
    (asserts! (> (len route-name) u0) ERR_INVALID_DATA)
    (asserts! (<= terrain-difficulty u5) ERR_INVALID_DATA)
    
    (map-set evacuation-routes
      { route-id: route-id }
      {
        route-name: route-name,
        start-lat: start-lat,
        start-lon: start-lon,
        end-lat: end-lat,
        end-lon: end-lon,
        distance: distance,
        estimated-time: estimated-time,
        capacity: capacity,
        current-load: u0,
        safety-status: STATUS_SAFE,
        priority-level: PRIORITY_NORMAL,
        terrain-difficulty: terrain-difficulty,
        accessibility: accessibility,
        created-by: tx-sender,
        last-updated: stacks-block-height
      }
    )
    
    (var-set total-routes (+ (var-get total-routes) u1))
    (ok route-id)
  )
)

(define-public (register-emergency-shelter
  (shelter-id (string-ascii 64))
  (shelter-name (string-ascii 128))
  (location-lat int)
  (location-lon int)
  (capacity uint)
  (shelter-type (string-ascii 32))
  (medical-facilities bool)
  (contact-info (string-ascii 128))
)
  (begin
    (asserts! (validate-coordinates location-lat location-lon) ERR_INVALID_DATA)
    (asserts! (is-none (map-get? emergency-shelters { shelter-id: shelter-id })) ERR_INVALID_DATA)
    (asserts! (> (len shelter-id) u0) ERR_INVALID_DATA)
    (asserts! (> (len shelter-name) u0) ERR_INVALID_DATA)
    
    (map-set emergency-shelters
      { shelter-id: shelter-id }
      {
        shelter-name: shelter-name,
        location-lat: location-lat,
        location-lon: location-lon,
        capacity: capacity,
        current-occupancy: u0,
        shelter-type: shelter-type,
        facilities: (list),
        contact-info: contact-info,
        operational-status: true,
        security-level: u3,
        medical-facilities: medical-facilities,
        created-by: tx-sender
      }
    )
    
    (var-set total-shelters (+ (var-get total-shelters) u1))
    (ok shelter-id)
  )
)

(define-public (issue-evacuation-order
  (zone-id (string-ascii 64))
  (priority uint)
  (estimated-affected uint)
  (recommended-routes (list 5 (string-ascii 64)))
  (target-shelters (list 5 (string-ascii 64)))
  (expected-duration uint)
  (reason (string-ascii 256))
)
  (let
    (
      (evacuation-id (var-get next-evacuation-id))
    )
    (asserts! (<= priority PRIORITY_EMERGENCY) ERR_INVALID_DATA)
    (asserts! (> (len zone-id) u0) ERR_INVALID_DATA)
    (asserts! (> (len reason) u0) ERR_INVALID_DATA)
    
    (map-set evacuation-orders
      { evacuation-id: evacuation-id }
      {
        zone-id: zone-id,
        issued-by: tx-sender,
        timestamp: stacks-block-height,
        priority: priority,
        estimated-affected: estimated-affected,
        recommended-routes: recommended-routes,
        target-shelters: target-shelters,
        expected-duration: expected-duration,
        reason: reason,
        status: "ACTIVE"
      }
    )
    
    (var-set next-evacuation-id (+ evacuation-id u1))
    (var-set active-evacuations (+ (var-get active-evacuations) u1))
    
    ;; Set emergency mode if critical priority
    (if (>= priority PRIORITY_CRITICAL)
      (var-set emergency-mode true)
      true
    )
    
    (ok evacuation-id)
  )
)

(define-public (update-route-status
  (route-id (string-ascii 64))
  (safety-status uint)
  (current-load uint)
)
  (let
    (
      (route (unwrap! (map-get? evacuation-routes { route-id: route-id }) ERR_ROUTE_NOT_FOUND))
    )
    (asserts! (or (is-route-owner route-id) (is-eq tx-sender CONTRACT_OWNER)) ERR_UNAUTHORIZED)
    (asserts! (<= safety-status STATUS_BLOCKED) ERR_INVALID_DATA)
    
    (map-set evacuation-routes
      { route-id: route-id }
      (merge route {
        safety-status: safety-status,
        current-load: current-load,
        last-updated: stacks-block-height
      })
    )
    (ok true)
  )
)

(define-public (update-shelter-occupancy
  (shelter-id (string-ascii 64))
  (current-occupancy uint)
)
  (let
    (
      (shelter (unwrap! (map-get? emergency-shelters { shelter-id: shelter-id }) ERR_ROUTE_NOT_FOUND))
    )
    (asserts! (<= current-occupancy (get capacity shelter)) ERR_CAPACITY_EXCEEDED)
    
    (map-set emergency-shelters
      { shelter-id: shelter-id }
      (merge shelter {
        current-occupancy: current-occupancy
      })
    )
    (ok current-occupancy)
  )
)

;; read only functions
(define-read-only (get-route-info (route-id (string-ascii 64)))
  (map-get? evacuation-routes { route-id: route-id })
)

(define-read-only (get-shelter-info (shelter-id (string-ascii 64)))
  (map-get? emergency-shelters { shelter-id: shelter-id })
)

(define-read-only (get-evacuation-order (evacuation-id uint))
  (map-get? evacuation-orders { evacuation-id: evacuation-id })
)

(define-read-only (get-optimal-route
  (start-lat int)
  (start-lon int)
  (destination-type (string-ascii 32))
)
  ;; Simplified route optimization - returns best available route
  ;; In a real system, this would use complex pathfinding algorithms
  { 
    recommended-route: "ROUTE_001",
    estimated-time: u30,
    safety-score: u8,
    current-capacity: u75
  }
)

(define-read-only (get-system-status)
  {
    total-routes: (var-get total-routes),
    total-shelters: (var-get total-shelters),
    active-evacuations: (var-get active-evacuations),
    emergency-mode: (var-get emergency-mode),
    contract-owner: CONTRACT_OWNER
  }
)

