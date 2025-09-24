;; title: rainfall-threshold-analysis
;; version: 1.0.0
;; summary: Weather station data correlating precipitation with historical landslide triggers
;; description: Advanced rainfall analysis for landslide prediction and risk assessment

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u200))
(define-constant ERR_INVALID_STATION (err u201))
(define-constant ERR_INVALID_DATA (err u202))
(define-constant ERR_STATION_NOT_FOUND (err u203))
(define-constant ERR_INSUFFICIENT_DATA (err u204))
(define-constant ERR_THRESHOLD_BREACH (err u205))

;; Rainfall thresholds (in millimeters per hour)
(define-constant LIGHT_RAIN_THRESHOLD u5)
(define-constant MODERATE_RAIN_THRESHOLD u15)
(define-constant HEAVY_RAIN_THRESHOLD u30)
(define-constant EXTREME_RAIN_THRESHOLD u50)

;; Risk levels
(define-constant RISK_MINIMAL u0)
(define-constant RISK_LOW u1)
(define-constant RISK_MODERATE u2)
(define-constant RISK_HIGH u3)
(define-constant RISK_EXTREME u4)

;; Time windows for analysis (in blocks)
(define-constant HOUR_BLOCKS u6)     ;; ~1 hour
(define-constant DAY_BLOCKS u144)    ;; ~24 hours
(define-constant WEEK_BLOCKS u1008)  ;; ~7 days

;; data vars
(define-data-var total-stations uint u0)
(define-data-var total-readings uint u0)
(define-data-var total-risk-alerts uint u0)
(define-data-var next-risk-alert-id uint u1)
(define-data-var global-risk-level uint RISK_MINIMAL)

;; data maps
(define-map weather-stations
  { station-id: (string-ascii 64) }
  {
    owner: principal,
    station-name: (string-ascii 128),
    location-lat: int,
    location-lon: int,
    elevation: uint,
    station-type: (string-ascii 32),
    installation-date: uint,
    last-maintenance: uint,
    is-operational: bool,
    current-risk-level: uint
  }
)

(define-map rainfall-data
  { station-id: (string-ascii 64), timestamp: uint }
  {
    precipitation-rate: uint,    ;; mm/hour * 100
    cumulative-1hr: uint,       ;; mm * 100
    cumulative-24hr: uint,      ;; mm * 100
    cumulative-7day: uint,      ;; mm * 100
    temperature: int,           ;; celsius * 100
    humidity: uint,             ;; percentage
    wind-speed: uint,           ;; km/h * 10
    atmospheric-pressure: uint, ;; hPa * 10
    data-quality: uint          ;; 0-100 quality score
  }
)

(define-map risk-assessments
  { station-id: (string-ascii 64), assessment-id: uint }
  {
    timestamp: uint,
    risk-level: uint,
    rainfall-intensity: uint,
    duration-factor: uint,
    historical-correlation: uint,
    soil-saturation-index: uint,
    confidence-score: uint,
    recommendations: (string-ascii 256)
  }
)

(define-map rainfall-alerts
  { alert-id: uint }
  {
    station-id: (string-ascii 64),
    timestamp: uint,
    alert-type: (string-ascii 32),
    risk-level: uint,
    precipitation-rate: uint,
    cumulative-rainfall: uint,
    trigger-threshold: uint,
    estimated-duration: uint,
    affected-zones: (list 20 (string-ascii 32)),
    emergency-contacts: (list 10 principal)
  }
)

(define-map historical-triggers
  { trigger-id: uint }
  {
    date: uint,
    location-lat: int,
    location-lon: int,
    rainfall-24hr: uint,
    rainfall-intensity: uint,
    landslide-magnitude: uint,
    casualties: uint,
    damage-assessment: (string-ascii 128)
  }
)

(define-map station-statistics
  { station-id: (string-ascii 64) }
  {
    total-readings: uint,
    avg-daily-rainfall: uint,
    max-recorded-intensity: uint,
    last-extreme-event: uint,
    accuracy-score: uint,
    maintenance-alerts: uint
  }
)

;; private functions
(define-private (calculate-risk-level 
  (current-intensity uint) 
  (cumulative-24hr uint) 
  (soil-saturation uint)
)
  (let
    (
      (intensity-factor (if (>= current-intensity EXTREME_RAIN_THRESHOLD)
                         u4
                         (if (>= current-intensity HEAVY_RAIN_THRESHOLD)
                           u3
                           (if (>= current-intensity MODERATE_RAIN_THRESHOLD)
                             u2
                             u1
                           )
                         )
                       ))
      (cumulative-factor (if (>= cumulative-24hr u10000) ;; 100mm
                          u3
                          (if (>= cumulative-24hr u5000)  ;; 50mm
                            u2
                            u1
                          )
                        ))
      (saturation-factor (if (>= soil-saturation u80)
                          u3
                          (if (>= soil-saturation u60)
                            u2
                            u1
                          )
                        ))
      (combined-risk (+ (+ intensity-factor cumulative-factor) saturation-factor))
    )
    (if (>= combined-risk u9)
      RISK_EXTREME
      (if (>= combined-risk u7)
        RISK_HIGH
        (if (>= combined-risk u5)
          RISK_MODERATE
          (if (>= combined-risk u3)
            RISK_LOW
            RISK_MINIMAL
          )
        )
      )
    )
  )
)

(define-private (validate-station-coordinates (lat int) (lon int))
  (and
    (and (>= lat -90000000) (<= lat 90000000))   ;; lat in degrees * 1000000
    (and (>= lon -180000000) (<= lon 180000000)) ;; lon in degrees * 1000000
  )
)

(define-private (is-station-owner (station-id (string-ascii 64)))
  (match (map-get? weather-stations { station-id: station-id })
    station-info (is-eq (get owner station-info) tx-sender)
    false
  )
)

(define-private (calculate-soil-saturation 
  (station-id (string-ascii 64)) 
  (current-timestamp uint)
)
  ;; Simplified soil saturation calculation based on recent rainfall
  (let
    (
      (recent-rainfall (get-cumulative-rainfall station-id current-timestamp u144)) ;; 24 hours
    )
    (if (>= recent-rainfall u20000) ;; 200mm
      u100
      (if (>= recent-rainfall u10000) ;; 100mm
        u80
        (if (>= recent-rainfall u5000)  ;; 50mm
          u60
          (if (>= recent-rainfall u2500) ;; 25mm
            u40
            u20
          )
        )
      )
    )
  )
)

(define-private (get-cumulative-rainfall 
  (station-id (string-ascii 64)) 
  (current-timestamp uint) 
  (lookback-blocks uint)
)
  ;; Simplified function to calculate cumulative rainfall
  (let
    (
      (start-timestamp (if (>= current-timestamp lookback-blocks) 
                        (- current-timestamp lookback-blocks) 
                        u0))
    )
    ;; In a real implementation, this would iterate through historical data
    ;; For now, return a placeholder value based on current reading
    (match (map-get? rainfall-data { station-id: station-id, timestamp: current-timestamp })
      current-data (get cumulative-24hr current-data)
      u0
    )
  )
)

(define-private (update-station-statistics 
  (station-id (string-ascii 64)) 
  (intensity uint)
)
  (let
    (
      (current-stats (default-to 
        { total-readings: u0, avg-daily-rainfall: u0, max-recorded-intensity: u0, 
          last-extreme-event: u0, accuracy-score: u100, maintenance-alerts: u0 }
        (map-get? station-statistics { station-id: station-id })
      ))
      (new-total (+ (get total-readings current-stats) u1))
      (new-max (if (> intensity (get max-recorded-intensity current-stats)) 
                intensity 
                (get max-recorded-intensity current-stats)))
    )
    (map-set station-statistics
      { station-id: station-id }
      (merge current-stats {
        total-readings: new-total,
        max-recorded-intensity: new-max
      })
    )
  )
)

;; public functions
(define-public (register-weather-station
  (station-id (string-ascii 64))
  (station-name (string-ascii 128))
  (location-lat int)
  (location-lon int)
  (elevation uint)
  (station-type (string-ascii 32))
)
  (begin
    (asserts! (validate-station-coordinates location-lat location-lon) ERR_INVALID_DATA)
    (asserts! (is-none (map-get? weather-stations { station-id: station-id })) ERR_INVALID_STATION)
    (asserts! (> (len station-id) u0) ERR_INVALID_DATA)
    (asserts! (> (len station-name) u0) ERR_INVALID_DATA)
    
    (map-set weather-stations
      { station-id: station-id }
      {
        owner: tx-sender,
        station-name: station-name,
        location-lat: location-lat,
        location-lon: location-lon,
        elevation: elevation,
        station-type: station-type,
        installation-date: stacks-block-height,
        last-maintenance: stacks-block-height,
        is-operational: true,
        current-risk-level: RISK_MINIMAL
      }
    )
    
    (var-set total-stations (+ (var-get total-stations) u1))
    (ok station-id)
  )
)

(define-public (submit-weather-reading
  (station-id (string-ascii 64))
  (precipitation-rate uint)
  (cumulative-1hr uint)
  (cumulative-24hr uint)
  (cumulative-7day uint)
  (temperature int)
  (humidity uint)
  (wind-speed uint)
  (atmospheric-pressure uint)
  (data-quality uint)
)
  (let
    (
      (timestamp stacks-block-height)
      (soil-saturation (calculate-soil-saturation station-id timestamp))
      (risk-level (calculate-risk-level precipitation-rate cumulative-24hr soil-saturation))
    )
    (asserts! (is-some (map-get? weather-stations { station-id: station-id })) ERR_STATION_NOT_FOUND)
    (asserts! (or (is-station-owner station-id) (is-eq tx-sender CONTRACT_OWNER)) ERR_UNAUTHORIZED)
    (asserts! (<= humidity u100) ERR_INVALID_DATA)
    (asserts! (<= data-quality u100) ERR_INVALID_DATA)
    
    ;; Store weather reading
    (map-set rainfall-data
      { station-id: station-id, timestamp: timestamp }
      {
        precipitation-rate: precipitation-rate,
        cumulative-1hr: cumulative-1hr,
        cumulative-24hr: cumulative-24hr,
        cumulative-7day: cumulative-7day,
        temperature: temperature,
        humidity: humidity,
        wind-speed: wind-speed,
        atmospheric-pressure: atmospheric-pressure,
        data-quality: data-quality
      }
    )
    
    ;; Update station risk level
    (map-set weather-stations
      { station-id: station-id }
      (merge (unwrap! (map-get? weather-stations { station-id: station-id }) ERR_STATION_NOT_FOUND)
        { current-risk-level: risk-level }
      )
    )
    
    ;; Update statistics
    (update-station-statistics station-id precipitation-rate)
    (var-set total-readings (+ (var-get total-readings) u1))
    
    ;; Generate risk alert if needed
    (if (>= risk-level RISK_MODERATE)
      (begin
        (unwrap! (create-rainfall-alert station-id risk-level precipitation-rate cumulative-24hr) ERR_INVALID_DATA)
        (ok { reading-recorded: true, risk-alert-generated: true, risk-level: risk-level })
      )
      (ok { reading-recorded: true, risk-alert-generated: false, risk-level: risk-level })
    )
  )
)

(define-public (create-rainfall-alert
  (station-id (string-ascii 64))
  (risk-level uint)
  (precipitation-rate uint)
  (cumulative-rainfall uint)
)
  (let
    (
      (alert-id (var-get next-risk-alert-id))
      (timestamp stacks-block-height)
      (alert-type (if (>= risk-level RISK_EXTREME)
                   "EXTREME_RAINFALL"
                   (if (>= risk-level RISK_HIGH)
                     "HIGH_RISK_RAINFALL"
                     "MODERATE_RISK_RAINFALL"
                   )
                 ))
      (trigger-threshold (if (>= risk-level RISK_EXTREME)
                          EXTREME_RAIN_THRESHOLD
                          (if (>= risk-level RISK_HIGH)
                            HEAVY_RAIN_THRESHOLD
                            MODERATE_RAIN_THRESHOLD
                          )
                        ))
    )
    
    (map-set rainfall-alerts
      { alert-id: alert-id }
      {
        station-id: station-id,
        timestamp: timestamp,
        alert-type: alert-type,
        risk-level: risk-level,
        precipitation-rate: precipitation-rate,
        cumulative-rainfall: cumulative-rainfall,
        trigger-threshold: trigger-threshold,
        estimated-duration: u6, ;; Default 6 blocks (~1 hour)
        affected-zones: (list),
        emergency-contacts: (list)
      }
    )
    
    (var-set next-risk-alert-id (+ alert-id u1))
    (var-set total-risk-alerts (+ (var-get total-risk-alerts) u1))
    (ok alert-id)
  )
)

(define-public (create-risk-assessment
  (station-id (string-ascii 64))
  (assessment-id uint)
  (rainfall-intensity uint)
  (duration-factor uint)
  (historical-correlation uint)
  (confidence-score uint)
  (recommendations (string-ascii 256))
)
  (let
    (
      (timestamp stacks-block-height)
      (soil-saturation (calculate-soil-saturation station-id timestamp))
      (risk-level (calculate-risk-level rainfall-intensity u0 soil-saturation))
    )
    (asserts! (is-some (map-get? weather-stations { station-id: station-id })) ERR_STATION_NOT_FOUND)
    (asserts! (or (is-station-owner station-id) (is-eq tx-sender CONTRACT_OWNER)) ERR_UNAUTHORIZED)
    (asserts! (<= confidence-score u100) ERR_INVALID_DATA)
    
    (map-set risk-assessments
      { station-id: station-id, assessment-id: assessment-id }
      {
        timestamp: timestamp,
        risk-level: risk-level,
        rainfall-intensity: rainfall-intensity,
        duration-factor: duration-factor,
        historical-correlation: historical-correlation,
        soil-saturation-index: soil-saturation,
        confidence-score: confidence-score,
        recommendations: recommendations
      }
    )
    (ok assessment-id)
  )
)

(define-public (deactivate-station (station-id (string-ascii 64)))
  (let
    (
      (station (unwrap! (map-get? weather-stations { station-id: station-id }) ERR_STATION_NOT_FOUND))
    )
    (asserts! (or (is-station-owner station-id) (is-eq tx-sender CONTRACT_OWNER)) ERR_UNAUTHORIZED)
    
    (map-set weather-stations
      { station-id: station-id }
      (merge station { is-operational: false })
    )
    (ok true)
  )
)

;; read only functions
(define-read-only (get-station-info (station-id (string-ascii 64)))
  (map-get? weather-stations { station-id: station-id })
)

(define-read-only (get-weather-reading (station-id (string-ascii 64)) (timestamp uint))
  (map-get? rainfall-data { station-id: station-id, timestamp: timestamp })
)

(define-read-only (get-risk-assessment (station-id (string-ascii 64)) (assessment-id uint))
  (map-get? risk-assessments { station-id: station-id, assessment-id: assessment-id })
)

(define-read-only (get-rainfall-alert (alert-id uint))
  (map-get? rainfall-alerts { alert-id: alert-id })
)

(define-read-only (get-station-statistics (station-id (string-ascii 64)))
  (map-get? station-statistics { station-id: station-id })
)

(define-read-only (get-system-overview)
  {
    total-stations: (var-get total-stations),
    total-readings: (var-get total-readings),
    total-risk-alerts: (var-get total-risk-alerts),
    global-risk-level: (var-get global-risk-level),
    contract-owner: CONTRACT_OWNER
  }
)

