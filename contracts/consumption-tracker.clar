;; Energy Efficiency Monitoring - Consumption Tracker
;; Tracks real-time energy consumption by building systems
;; Provides comprehensive monitoring and threshold management

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u700))
(define-constant ERR_BUILDING_NOT_FOUND (err u701))
(define-constant ERR_INVALID_CONSUMPTION_DATA (err u702))
(define-constant ERR_SYSTEM_NOT_FOUND (err u703))
(define-constant ERR_THRESHOLD_EXCEEDED (err u704))
(define-constant ERR_INVALID_TIMESTAMP (err u705))
(define-constant ERR_INSUFFICIENT_DATA (err u706))
(define-constant ERR_SENSOR_MALFUNCTION (err u707))

;; System Types
(define-constant SYSTEM_HVAC u1)
(define-constant SYSTEM_LIGHTING u2)
(define-constant SYSTEM_EQUIPMENT u3)
(define-constant SYSTEM_RENEWABLE u4)
(define-constant SYSTEM_WATER_HEATING u5)

;; Alert Levels
(define-constant ALERT_NORMAL u1)
(define-constant ALERT_WARNING u2)
(define-constant ALERT_CRITICAL u3)
(define-constant ALERT_EMERGENCY u4)

;; Consumption Units
(define-constant UNIT_KWH u1)      ;; Kilowatt hours
(define-constant UNIT_THERMS u2)   ;; Natural gas therms
(define-constant UNIT_GALLONS u3)  ;; Water gallons
(define-constant UNIT_BTU u4)      ;; British thermal units

;; Data Variables
(define-data-var next-building-id uint u1)
(define-data-var next-system-id uint u1)
(define-data-var next-reading-id uint u1)
(define-data-var total-buildings uint u0)
(define-data-var total-consumption-readings uint u0)
(define-data-var alert-threshold-percentage uint u20) ;; 20% above baseline triggers alert

;; Data Maps

;; Building registry and configuration
(define-map buildings
  { building-id: uint }
  {
    building-name: (string-ascii 64),
    address: (string-ascii 128),
    square-footage: uint,
    building-type: uint, ;; 1: Office, 2: Industrial, 3: Retail, 4: Healthcare
    manager: principal,
    registration-date: uint,
    is-active: bool,
    total-systems: uint,
    baseline-consumption: uint ;; kWh per month
  }
)

;; Energy systems within buildings
(define-map energy-systems
  { system-id: uint }
  {
    building-id: uint,
    system-name: (string-ascii 32),
    system-type: uint,
    capacity: uint, ;; Maximum capacity in watts
    efficiency-rating: uint, ;; Percentage efficiency
    installation-date: uint,
    last-maintenance: uint,
    is-operational: bool,
    sensor-count: uint
  }
)

;; Real-time consumption readings
(define-map consumption-readings
  { reading-id: uint }
  {
    system-id: uint,
    timestamp: uint,
    consumption-amount: uint, ;; Energy consumed in specified units
    unit-type: uint,
    power-factor: uint, ;; Power quality metric (0-100)
    temperature: int, ;; Ambient temperature in Fahrenheit
    occupancy-level: uint, ;; Occupancy percentage (0-100)
    weather-condition: uint, ;; 1: Clear, 2: Cloudy, 3: Rain, 4: Snow
    cost-per-unit: uint, ;; Cost in microstx per unit
    is-validated: bool
  }
)

;; Consumption thresholds and alerts
(define-map consumption-thresholds
  { system-id: uint }
  {
    baseline-consumption: uint, ;; Expected consumption per hour
    warning-threshold: uint, ;; Consumption level triggering warning
    critical-threshold: uint, ;; Consumption level triggering critical alert
    emergency-threshold: uint, ;; Consumption level triggering emergency response
    peak-demand-limit: uint, ;; Maximum demand in kW
    off-hours-limit: uint ;; Maximum consumption during off hours
  }
)

;; Active alerts and notifications
(define-map active-alerts
  { alert-id: uint }
  {
    system-id: uint,
    alert-level: uint,
    trigger-reading-id: uint,
    alert-timestamp: uint,
    message: (string-ascii 128),
    resolved: bool,
    resolved-by: (optional principal),
    resolution-timestamp: (optional uint)
  }
)

;; Historical consumption summaries
(define-map consumption-summaries
  { building-id: uint, period: uint }
  {
    total-consumption: uint,
    average-consumption: uint,
    peak-consumption: uint,
    off-peak-consumption: uint,
    total-cost: uint,
    efficiency-score: uint, ;; 0-100 efficiency rating
    carbon-footprint: uint, ;; CO2 emissions in pounds
    renewable-percentage: uint ;; Percentage from renewable sources
  }
)

;; System performance metrics
(define-map system-performance
  { system-id: uint, date: uint }
  {
    operating-hours: uint,
    energy-consumed: uint,
    efficiency-rating: uint,
    maintenance-alerts: uint,
    downtime-minutes: uint,
    cost-efficiency: uint, ;; Cost per unit of service
    environmental-impact: uint ;; Sustainability score
  }
)

;; Building manager access control
(define-map building-access
  { building-id: uint, user: principal }
  {
    access-level: uint, ;; 1: View, 2: Monitor, 3: Control, 4: Admin
    granted-by: principal,
    granted-at: uint,
    expires-at: (optional uint),
    last-access: uint
  }
)

;; Private Functions

(define-private (is-authorized-user (building-id uint) (user principal) (required-level uint))
  (let (
    (building (map-get? buildings { building-id: building-id }))
    (access (map-get? building-access { building-id: building-id, user: user }))
  )
    (or 
      (is-eq user CONTRACT_OWNER)
      (and (is-some building) (is-eq user (get manager (unwrap-panic building))))
      (and (is-some access) (>= (get access-level (unwrap-panic access)) required-level))
    )
  )
)

(define-private (calculate-efficiency-score (actual-consumption uint) (baseline-consumption uint))
  (if (is-eq baseline-consumption u0)
    u50 ;; Default score if no baseline
    (let (
      (efficiency-ratio (/ (* baseline-consumption u100) actual-consumption))
    )
      (if (> efficiency-ratio u100) u100 efficiency-ratio)
    )
  )
)

(define-private (determine-alert-level (consumption uint) (thresholds (optional {baseline-consumption: uint, warning-threshold: uint, critical-threshold: uint, emergency-threshold: uint, peak-demand-limit: uint, off-hours-limit: uint})))
  (match thresholds
    threshold-data (if (>= consumption (get emergency-threshold threshold-data))
                     ALERT_EMERGENCY
                     (if (>= consumption (get critical-threshold threshold-data))
                       ALERT_CRITICAL
                       (if (>= consumption (get warning-threshold threshold-data))
                         ALERT_WARNING
                         ALERT_NORMAL
                       )
                     )
                   )
    ALERT_NORMAL
  )
)

(define-private (calculate-carbon-footprint (consumption uint) (unit-type uint))
  ;; Simplified carbon footprint calculation (lbs CO2 per kWh = 0.85)
  (if (is-eq unit-type UNIT_KWH)
    (/ (* consumption u85) u100)
    u0 ;; For other units, default to 0
  )
)

(define-private (is-peak-hours (timestamp uint))
  ;; Simplified peak hours detection (9 AM to 5 PM weekdays)
  (let ((hour-of-day (mod (/ timestamp u144) u24))) ;; Assuming 144 blocks per day
    (and (>= hour-of-day u9) (<= hour-of-day u17))
  )
)

(define-private (update-consumption-summary (building-id uint) (consumption uint) (cost uint))
  (let (
    (current-period (/ block-height u4320)) ;; Monthly periods (30 days)
    (current-summary (default-to
      { total-consumption: u0, average-consumption: u0, peak-consumption: u0, off-peak-consumption: u0, total-cost: u0, efficiency-score: u50, carbon-footprint: u0, renewable-percentage: u0 }
      (map-get? consumption-summaries { building-id: building-id, period: current-period })
    ))
    (new-total (+ (get total-consumption current-summary) consumption))
  )
    (map-set consumption-summaries
      { building-id: building-id, period: current-period }
      (merge current-summary {
        total-consumption: new-total,
        total-cost: (+ (get total-cost current-summary) cost),
        peak-consumption: (if (is-peak-hours block-height)
                            (+ (get peak-consumption current-summary) consumption)
                            (get peak-consumption current-summary)),
        off-peak-consumption: (if (not (is-peak-hours block-height))
                                (+ (get off-peak-consumption current-summary) consumption)
                                (get off-peak-consumption current-summary)),
        carbon-footprint: (+ (get carbon-footprint current-summary) (calculate-carbon-footprint consumption UNIT_KWH))
      })
    )
  )
)

;; Public Functions

;; Register new building for monitoring
(define-public (register-building
  (building-name (string-ascii 64))
  (address (string-ascii 128))
  (square-footage uint)
  (building-type uint)
  (baseline-consumption uint)
)
  (let (
    (building-id (var-get next-building-id))
  )
    (asserts! (<= building-type u4) ERR_INVALID_CONSUMPTION_DATA)
    (asserts! (> square-footage u0) ERR_INVALID_CONSUMPTION_DATA)
    
    ;; Create building record
    (map-set buildings
      { building-id: building-id }
      {
        building-name: building-name,
        address: address,
        square-footage: square-footage,
        building-type: building-type,
        manager: tx-sender,
        registration-date: block-height,
        is-active: true,
        total-systems: u0,
        baseline-consumption: baseline-consumption
      }
    )
    
    ;; Grant admin access to building manager
    (map-set building-access
      { building-id: building-id, user: tx-sender }
      {
        access-level: u4, ;; Admin level
        granted-by: tx-sender,
        granted-at: block-height,
        expires-at: none,
        last-access: block-height
      }
    )
    
    ;; Update counters
    (var-set next-building-id (+ building-id u1))
    (var-set total-buildings (+ (var-get total-buildings) u1))
    
    (ok building-id)
  )
)

;; Register energy system within building
(define-public (register-energy-system
  (building-id uint)
  (system-name (string-ascii 32))
  (system-type uint)
  (capacity uint)
  (efficiency-rating uint)
)
  (let (
    (system-id (var-get next-system-id))
    (building (unwrap! (map-get? buildings { building-id: building-id }) ERR_BUILDING_NOT_FOUND))
  )
    (asserts! (is-authorized-user building-id tx-sender u3) ERR_NOT_AUTHORIZED)
    (asserts! (<= system-type u5) ERR_INVALID_CONSUMPTION_DATA)
    (asserts! (and (> efficiency-rating u0) (<= efficiency-rating u100)) ERR_INVALID_CONSUMPTION_DATA)
    
    ;; Create system record
    (map-set energy-systems
      { system-id: system-id }
      {
        building-id: building-id,
        system-name: system-name,
        system-type: system-type,
        capacity: capacity,
        efficiency-rating: efficiency-rating,
        installation-date: block-height,
        last-maintenance: block-height,
        is-operational: true,
        sensor-count: u0
      }
    )
    
    ;; Set default thresholds
    (map-set consumption-thresholds
      { system-id: system-id }
      {
        baseline-consumption: (/ capacity u10), ;; 10% of capacity as baseline
        warning-threshold: (/ capacity u5), ;; 20% of capacity
        critical-threshold: (/ capacity u3), ;; 33% of capacity
        emergency-threshold: (/ capacity u2), ;; 50% of capacity
        peak-demand-limit: capacity,
        off-hours-limit: (/ capacity u20) ;; 5% of capacity during off hours
      }
    )
    
    ;; Update building system count
    (map-set buildings
      { building-id: building-id }
      (merge building { total-systems: (+ (get total-systems building) u1) })
    )
    
    (var-set next-system-id (+ system-id u1))
    (ok system-id)
  )
)

;; Record energy consumption reading
(define-public (record-consumption
  (system-id uint)
  (consumption-amount uint)
  (unit-type uint)
  (power-factor uint)
  (temperature int)
  (occupancy-level uint)
  (weather-condition uint)
  (cost-per-unit uint)
)
  (let (
    (reading-id (var-get next-reading-id))
    (system (unwrap! (map-get? energy-systems { system-id: system-id }) ERR_SYSTEM_NOT_FOUND))
    (building-id (get building-id system))
    (thresholds (map-get? consumption-thresholds { system-id: system-id }))
    (alert-level (determine-alert-level consumption-amount thresholds))
  )
    (asserts! (is-authorized-user building-id tx-sender u2) ERR_NOT_AUTHORIZED)
    (asserts! (<= unit-type u4) ERR_INVALID_CONSUMPTION_DATA)
    (asserts! (<= power-factor u100) ERR_INVALID_CONSUMPTION_DATA)
    (asserts! (<= occupancy-level u100) ERR_INVALID_CONSUMPTION_DATA)
    (asserts! (<= weather-condition u4) ERR_INVALID_CONSUMPTION_DATA)
    
    ;; Record consumption reading
    (map-set consumption-readings
      { reading-id: reading-id }
      {
        system-id: system-id,
        timestamp: block-height,
        consumption-amount: consumption-amount,
        unit-type: unit-type,
        power-factor: power-factor,
        temperature: temperature,
        occupancy-level: occupancy-level,
        weather-condition: weather-condition,
        cost-per-unit: cost-per-unit,
        is-validated: false
      }
    )
    
    ;; Create alert if threshold exceeded
    (if (> alert-level ALERT_NORMAL)
      (map-set active-alerts
        { alert-id: reading-id } ;; Use reading-id as alert-id for simplicity
        {
          system-id: system-id,
          alert-level: alert-level,
          trigger-reading-id: reading-id,
          alert-timestamp: block-height,
          message: "High energy consumption detected",
          resolved: false,
          resolved-by: none,
          resolution-timestamp: none
        }
      )
      true
    )
    
    ;; Update consumption summary
    (update-consumption-summary building-id consumption-amount (* consumption-amount cost-per-unit))
    
    ;; Update counters
    (var-set next-reading-id (+ reading-id u1))
    (var-set total-consumption-readings (+ (var-get total-consumption-readings) u1))
    
    (ok reading-id)
  )
)

;; Update consumption thresholds for a system
(define-public (update-thresholds
  (system-id uint)
  (baseline-consumption uint)
  (warning-threshold uint)
  (critical-threshold uint)
  (emergency-threshold uint)
)
  (let (
    (system (unwrap! (map-get? energy-systems { system-id: system-id }) ERR_SYSTEM_NOT_FOUND))
    (building-id (get building-id system))
  )
    (asserts! (is-authorized-user building-id tx-sender u3) ERR_NOT_AUTHORIZED)
    (asserts! (< baseline-consumption warning-threshold) ERR_INVALID_CONSUMPTION_DATA)
    (asserts! (< warning-threshold critical-threshold) ERR_INVALID_CONSUMPTION_DATA)
    (asserts! (< critical-threshold emergency-threshold) ERR_INVALID_CONSUMPTION_DATA)
    
    (map-set consumption-thresholds
      { system-id: system-id }
      (merge 
        (unwrap-panic (map-get? consumption-thresholds { system-id: system-id }))
        {
          baseline-consumption: baseline-consumption,
          warning-threshold: warning-threshold,
          critical-threshold: critical-threshold,
          emergency-threshold: emergency-threshold
        }
      )
    )
    (ok true)
  )
)

;; Resolve active alert
(define-public (resolve-alert (alert-id uint) (resolution-notes (string-ascii 128)))
  (let (
    (alert (unwrap! (map-get? active-alerts { alert-id: alert-id }) ERR_SYSTEM_NOT_FOUND))
    (system-id (get system-id alert))
    (system (unwrap! (map-get? energy-systems { system-id: system-id }) ERR_SYSTEM_NOT_FOUND))
    (building-id (get building-id system))
  )
    (asserts! (is-authorized-user building-id tx-sender u2) ERR_NOT_AUTHORIZED)
    (asserts! (not (get resolved alert)) ERR_INVALID_CONSUMPTION_DATA)
    
    (map-set active-alerts
      { alert-id: alert-id }
      (merge alert {
        resolved: true,
        resolved-by: (some tx-sender),
        resolution-timestamp: (some block-height)
      })
    )
    (ok true)
  )
)

;; Read-only Functions

;; Get building information
(define-read-only (get-building (building-id uint))
  (map-get? buildings { building-id: building-id })
)

;; Get energy system information
(define-read-only (get-energy-system (system-id uint))
  (map-get? energy-systems { system-id: system-id })
)

;; Get consumption reading
(define-read-only (get-consumption-reading (reading-id uint))
  (map-get? consumption-readings { reading-id: reading-id })
)

;; Get consumption thresholds
(define-read-only (get-thresholds (system-id uint))
  (map-get? consumption-thresholds { system-id: system-id })
)

;; Get active alerts for a building
(define-read-only (get-active-alerts (building-id uint))
  ;; Simplified - returns basic alert info
  (some { total-alerts: u1, critical-alerts: u0 }) ;; Placeholder implementation
)

;; Get consumption summary for a building and period
(define-read-only (get-consumption-summary (building-id uint) (period uint))
  (map-get? consumption-summaries { building-id: building-id, period: period })
)

;; Get current consumption for a system
(define-read-only (get-current-consumption (system-id uint))
  (let (
    (latest-reading-id (- (var-get next-reading-id) u1))
  )
    (map-get? consumption-readings { reading-id: latest-reading-id })
  )
)

;; Get platform statistics
(define-read-only (get-platform-stats)
  {
    total-buildings: (var-get total-buildings),
    total-readings: (var-get total-consumption-readings),
    alert-threshold: (var-get alert-threshold-percentage),
    next-building-id: (var-get next-building-id)
  }
)

;; Administrative Functions

;; Grant building access to user
(define-public (grant-building-access
  (building-id uint)
  (user principal)
  (access-level uint)
  (expires-in-blocks (optional uint))
)
  (let (
    (building (unwrap! (map-get? buildings { building-id: building-id }) ERR_BUILDING_NOT_FOUND))
    (expires-at (match expires-in-blocks
      blocks (some (+ block-height blocks))
      none
    ))
  )
    (asserts! (is-authorized-user building-id tx-sender u4) ERR_NOT_AUTHORIZED)
    (asserts! (<= access-level u4) ERR_INVALID_CONSUMPTION_DATA)
    
    (map-set building-access
      { building-id: building-id, user: user }
      {
        access-level: access-level,
        granted-by: tx-sender,
        granted-at: block-height,
        expires-at: expires-at,
        last-access: block-height
      }
    )
    (ok true)
  )
)

;; Set global alert threshold
(define-public (set-alert-threshold (new-threshold uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (asserts! (<= new-threshold u100) ERR_INVALID_CONSUMPTION_DATA)
    (var-set alert-threshold-percentage new-threshold)
    (ok new-threshold)
  )
)

;; Deactivate building
(define-public (deactivate-building (building-id uint))
  (let (
    (building (unwrap! (map-get? buildings { building-id: building-id }) ERR_BUILDING_NOT_FOUND))
  )
    (asserts! (is-authorized-user building-id tx-sender u4) ERR_NOT_AUTHORIZED)
    (map-set buildings
      { building-id: building-id }
      (merge building { is-active: false })
    )
    (ok true)
  )
)

