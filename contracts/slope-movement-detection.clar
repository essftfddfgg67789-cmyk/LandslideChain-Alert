;; title: slope-movement-detection
;; version: 1.0.0
;; summary: Inclinometer and GPS sensors monitoring micro-movements and ground displacement
;; description: Smart contract for landslide-prone area monitoring with real-time alerts

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_INVALID_SENSOR (err u101))
(define-constant ERR_INVALID_DATA (err u102))
(define-constant ERR_SENSOR_NOT_FOUND (err u103))
(define-constant ERR_THRESHOLD_EXCEEDED (err u104))
(define-constant ERR_INSUFFICIENT_DATA (err u105))

;; Movement thresholds (in millimeters)
(define-constant MICRO_MOVEMENT_THRESHOLD u5)
(define-constant MINOR_MOVEMENT_THRESHOLD u20)
(define-constant MAJOR_MOVEMENT_THRESHOLD u50)
(define-constant CRITICAL_MOVEMENT_THRESHOLD u100)

;; Alert levels
(define-constant ALERT_NORMAL u0)
(define-constant ALERT_MINOR u1)
(define-constant ALERT_MAJOR u2)
(define-constant ALERT_CRITICAL u3)

;; data vars
(define-data-var next-alert-id uint u1)
(define-data-var total-sensors uint u0)
(define-data-var total-alerts uint u0)
(define-data-var emergency-contacts (list 10 principal) (list))

;; data maps
(define-map sensors
  { sensor-id: (string-ascii 64) }
  {
    owner: principal,
    location-lat: int,
    location-lon: int,
    altitude: uint,
    sensor-type: (string-ascii 32),
    installation-date: uint,
    last-calibration: uint,
    is-active: bool,
    alert-level: uint
  }
)

(define-map sensor-readings
  { sensor-id: (string-ascii 64), timestamp: uint }
  {
    x-displacement: int,  ;; in millimeters
    y-displacement: int,  ;; in millimeters
    z-displacement: int,  ;; in millimeters
    tilt-x: int,         ;; in degrees * 1000
    tilt-y: int,         ;; in degrees * 1000
    temperature: int,     ;; in celsius * 100
    battery-level: uint,  ;; percentage
    data-quality: uint,   ;; 0-100 quality score
    movement-magnitude: uint ;; calculated total displacement
  }
)

(define-map movement-alerts
  { alert-id: uint }
  {
    sensor-id: (string-ascii 64),
    timestamp: uint,
    alert-level: uint,
    movement-magnitude: uint,
    x-displacement: int,
    y-displacement: int,
    z-displacement: int,
    description: (string-ascii 256),
    acknowledged: bool,
    acknowledged-by: (optional principal)
  }
)

(define-map sensor-statistics
  { sensor-id: (string-ascii 64) }
  {
    total-readings: uint,
    avg-movement: uint,
    max-movement: uint,
    last-major-alert: uint,
    maintenance-score: uint
  }
)

;; private functions
(define-private (calculate-movement-magnitude (x int) (y int) (z int))
  (let
    (
      (x-abs (if (< x 0) (- 0 x) x))
      (y-abs (if (< y 0) (- 0 y) y))
      (z-abs (if (< z 0) (- 0 z) z))
      (x-squared (* x-abs x-abs))
      (y-squared (* y-abs y-abs))
      (z-squared (* z-abs z-abs))
      (sum-squared (+ (+ x-squared y-squared) z-squared))
    )
    ;; Simplified magnitude calculation (approximation without sqrt)
    (if (< sum-squared 1)
      u0
      (/ (to-uint sum-squared) u100) ;; Simple approximation
    )
  )
)

(define-private (determine-alert-level (magnitude uint))
  (if (>= magnitude CRITICAL_MOVEMENT_THRESHOLD)
    ALERT_CRITICAL
    (if (>= magnitude MAJOR_MOVEMENT_THRESHOLD)
      ALERT_MAJOR
      (if (>= magnitude MINOR_MOVEMENT_THRESHOLD)
        ALERT_MINOR
        ALERT_NORMAL
      )
    )
  )
)

(define-private (is-sensor-owner (sensor-id (string-ascii 64)))
  (match (map-get? sensors { sensor-id: sensor-id })
    sensor-info (is-eq (get owner sensor-info) tx-sender)
    false
  )
)

(define-private (validate-coordinates (lat int) (lon int))
  (and
    (and (>= lat -90000000) (<= lat 90000000))   ;; lat in degrees * 1000000
    (and (>= lon -180000000) (<= lon 180000000)) ;; lon in degrees * 1000000
  )
)

(define-private (update-sensor-statistics (sensor-id (string-ascii 64)) (movement uint))
  (let
    (
      (current-stats (default-to 
        { total-readings: u0, avg-movement: u0, max-movement: u0, last-major-alert: u0, maintenance-score: u100 }
        (map-get? sensor-statistics { sensor-id: sensor-id })
      ))
      (new-total (+ (get total-readings current-stats) u1))
      (new-avg (if (> new-total u0) (/ (+ (* (get avg-movement current-stats) (get total-readings current-stats)) movement) new-total) u0))
      (new-max (if (> movement (get max-movement current-stats)) movement (get max-movement current-stats)))
    )
    (map-set sensor-statistics
      { sensor-id: sensor-id }
      (merge current-stats {
        total-readings: new-total,
        avg-movement: new-avg,
        max-movement: new-max
      })
    )
  )
)

;; public functions
(define-public (register-sensor 
  (sensor-id (string-ascii 64))
  (location-lat int)
  (location-lon int)
  (altitude uint)
  (sensor-type (string-ascii 32))
)
  (begin
    (asserts! (validate-coordinates location-lat location-lon) ERR_INVALID_DATA)
    (asserts! (is-none (map-get? sensors { sensor-id: sensor-id })) ERR_INVALID_SENSOR)
    (asserts! (> (len sensor-id) u0) ERR_INVALID_DATA)
    
    (map-set sensors
      { sensor-id: sensor-id }
      {
        owner: tx-sender,
        location-lat: location-lat,
        location-lon: location-lon,
        altitude: altitude,
        sensor-type: sensor-type,
        installation-date: stacks-block-height,
        last-calibration: stacks-block-height,
        is-active: true,
        alert-level: ALERT_NORMAL
      }
    )
    
    (var-set total-sensors (+ (var-get total-sensors) u1))
    (ok sensor-id)
  )
)

(define-public (submit-sensor-reading
  (sensor-id (string-ascii 64))
  (x-displacement int)
  (y-displacement int)
  (z-displacement int)
  (tilt-x int)
  (tilt-y int)
  (temperature int)
  (battery-level uint)
  (data-quality uint)
)
  (let
    (
      (movement-magnitude (calculate-movement-magnitude x-displacement y-displacement z-displacement))
      (alert-level (determine-alert-level movement-magnitude))
      (timestamp stacks-block-height)
    )
    (asserts! (is-some (map-get? sensors { sensor-id: sensor-id })) ERR_SENSOR_NOT_FOUND)
    (asserts! (or (is-sensor-owner sensor-id) (is-eq tx-sender CONTRACT_OWNER)) ERR_UNAUTHORIZED)
    (asserts! (<= battery-level u100) ERR_INVALID_DATA)
    (asserts! (<= data-quality u100) ERR_INVALID_DATA)
    
    ;; Store the reading
    (map-set sensor-readings
      { sensor-id: sensor-id, timestamp: timestamp }
      {
        x-displacement: x-displacement,
        y-displacement: y-displacement,
        z-displacement: z-displacement,
        tilt-x: tilt-x,
        tilt-y: tilt-y,
        temperature: temperature,
        battery-level: battery-level,
        data-quality: data-quality,
        movement-magnitude: movement-magnitude
      }
    )
    
    ;; Update sensor alert level
    (map-set sensors
      { sensor-id: sensor-id }
      (merge (unwrap! (map-get? sensors { sensor-id: sensor-id }) ERR_SENSOR_NOT_FOUND)
        { alert-level: alert-level }
      )
    )
    
    ;; Update statistics
    (update-sensor-statistics sensor-id movement-magnitude)
    
    ;; Generate alert if needed
    (if (> alert-level ALERT_NORMAL)
      (begin
        (unwrap! (create-movement-alert sensor-id alert-level movement-magnitude x-displacement y-displacement z-displacement) ERR_INVALID_DATA)
        (ok { reading-recorded: true, alert-generated: true, alert-level: alert-level })
      )
      (ok { reading-recorded: true, alert-generated: false, alert-level: alert-level })
    )
  )
)

(define-public (create-movement-alert
  (sensor-id (string-ascii 64))
  (alert-level uint)
  (movement-magnitude uint)
  (x-displacement int)
  (y-displacement int)
  (z-displacement int)
)
  (let
    (
      (alert-id (var-get next-alert-id))
      (timestamp stacks-block-height)
      (description (if (>= alert-level ALERT_CRITICAL)
                    "CRITICAL: Severe ground movement detected"
                    (if (>= alert-level ALERT_MAJOR)
                      "MAJOR: Significant ground movement detected"
                      "MINOR: Ground movement threshold exceeded"
                    )
                  ))
    )
    
    (map-set movement-alerts
      { alert-id: alert-id }
      {
        sensor-id: sensor-id,
        timestamp: timestamp,
        alert-level: alert-level,
        movement-magnitude: movement-magnitude,
        x-displacement: x-displacement,
        y-displacement: y-displacement,
        z-displacement: z-displacement,
        description: description,
        acknowledged: false,
        acknowledged-by: none
      }
    )
    
    (var-set next-alert-id (+ alert-id u1))
    (var-set total-alerts (+ (var-get total-alerts) u1))
    (ok alert-id)
  )
)

(define-public (acknowledge-alert (alert-id uint))
  (let
    (
      (alert (unwrap! (map-get? movement-alerts { alert-id: alert-id }) ERR_INVALID_DATA))
    )
    (asserts! (not (get acknowledged alert)) ERR_INVALID_DATA)
    
    (map-set movement-alerts
      { alert-id: alert-id }
      (merge alert {
        acknowledged: true,
        acknowledged-by: (some tx-sender)
      })
    )
    (ok true)
  )
)

(define-public (deactivate-sensor (sensor-id (string-ascii 64)))
  (let
    (
      (sensor (unwrap! (map-get? sensors { sensor-id: sensor-id }) ERR_SENSOR_NOT_FOUND))
    )
    (asserts! (or (is-sensor-owner sensor-id) (is-eq tx-sender CONTRACT_OWNER)) ERR_UNAUTHORIZED)
    
    (map-set sensors
      { sensor-id: sensor-id }
      (merge sensor { is-active: false })
    )
    (ok true)
  )
)

(define-public (calibrate-sensor (sensor-id (string-ascii 64)))
  (let
    (
      (sensor (unwrap! (map-get? sensors { sensor-id: sensor-id }) ERR_SENSOR_NOT_FOUND))
    )
    (asserts! (or (is-sensor-owner sensor-id) (is-eq tx-sender CONTRACT_OWNER)) ERR_UNAUTHORIZED)
    
    (map-set sensors
      { sensor-id: sensor-id }
      (merge sensor { last-calibration: stacks-block-height })
    )
    (ok stacks-block-height)
  )
)

;; read only functions
(define-read-only (get-sensor-info (sensor-id (string-ascii 64)))
  (map-get? sensors { sensor-id: sensor-id })
)

(define-read-only (get-sensor-reading (sensor-id (string-ascii 64)) (timestamp uint))
  (map-get? sensor-readings { sensor-id: sensor-id, timestamp: timestamp })
)

(define-read-only (get-alert-info (alert-id uint))
  (map-get? movement-alerts { alert-id: alert-id })
)

(define-read-only (get-sensor-statistics (sensor-id (string-ascii 64)))
  (map-get? sensor-statistics { sensor-id: sensor-id })
)

(define-read-only (get-system-status)
  {
    total-sensors: (var-get total-sensors),
    total-alerts: (var-get total-alerts),
    next-alert-id: (var-get next-alert-id),
    contract-owner: CONTRACT_OWNER
  }
)

