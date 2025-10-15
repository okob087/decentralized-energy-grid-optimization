;; Grid Stability Manager Contract
;; Monitor grid stability metrics, predict demand patterns, coordinate load balancing,
;; manage energy storage systems, and prevent blackouts through automated responses

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-OWNER-ONLY (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-ALREADY-EXISTS (err u102))
(define-constant ERR-INVALID-AMOUNT (err u103))
(define-constant ERR-INVALID-THRESHOLD (err u104))
(define-constant ERR-EMERGENCY-ACTIVE (err u105))
(define-constant ERR-UNAUTHORIZED (err u106))
(define-constant ERR-INVALID-STATUS (err u107))
(define-constant ERR-INSUFFICIENT-CAPACITY (err u108))

;; Grid stability thresholds
(define-constant CRITICAL-LOAD-THRESHOLD u95) ;; 95% load triggers emergency
(define-constant HIGH-LOAD-THRESHOLD u85) ;; 85% load triggers warnings
(define-constant LOW-FREQUENCY-THRESHOLD u4980) ;; 49.8Hz triggers response
(define-constant HIGH-FREQUENCY-THRESHOLD u5020) ;; 50.2Hz triggers response
(define-constant MIN-RESERVE-CAPACITY u10) ;; 10% minimum reserve

;; Data Variables
(define-data-var next-storage-id uint u1)
(define-data-var next-alert-id uint u1)
(define-data-var grid-frequency uint u5000) ;; 50.00Hz in hundredths
(define-data-var grid-voltage uint u23000) ;; 230.00V in hundredths
(define-data-var total-grid-capacity uint u100000) ;; kW
(define-data-var current-grid-load uint u65000) ;; kW
(define-data-var reserve-capacity uint u15000) ;; kW
(define-data-var emergency-mode bool false)
(define-data-var load-shedding-active bool false)

;; Data Maps
(define-map stability-metrics
  { timestamp: uint }
  {
    frequency: uint, ;; Hz in hundredths (5000 = 50.00Hz)
    voltage: uint, ;; V in hundredths (23000 = 230.00V)
    load-percentage: uint, ;; 0-100
    total-demand: uint, ;; kW
    total-supply: uint, ;; kW
    renewable-percentage: uint, ;; 0-100
    storage-level: uint, ;; percentage 0-100
    grid-health-score: uint ;; 0-100
  }
)

(define-map demand-predictions
  { prediction-hour: uint }
  {
    predicted-demand: uint, ;; kW
    confidence-level: uint, ;; 0-100
    peak-probability: uint, ;; 0-100
    renewable-forecast: uint, ;; kW expected from renewables
    storage-requirement: uint, ;; kW needed from storage
    created-at: uint
  }
)

(define-map energy-storage-systems
  { storage-id: uint }
  {
    owner: principal,
    capacity: uint, ;; kWh
    current-charge: uint, ;; kWh
    max-discharge-rate: uint, ;; kW
    max-charge-rate: uint, ;; kW
    efficiency: uint, ;; percentage 0-100
    location: (string-ascii 50),
    status: (string-ascii 20), ;; available, charging, discharging, maintenance
    is-grid-connected: bool,
    last-used: uint
  }
)

(define-map load-balancing-actions
  { action-id: uint }
  {
    action-type: (string-ascii 30), ;; load-shed, storage-discharge, demand-response
    target-amount: uint, ;; kW to adjust
    affected-zones: (list 10 (string-ascii 20)),
    priority-level: uint, ;; 1-5 (5 = critical)
    executed-at: uint,
    completion-status: (string-ascii 20), ;; pending, executing, completed, failed
    effectiveness: uint ;; 0-100 percentage of target achieved
  }
)

(define-map emergency-alerts
  { alert-id: uint }
  {
    alert-type: (string-ascii 30),
    severity: uint, ;; 1-5
    description: (string-ascii 100),
    affected-areas: (list 5 (string-ascii 30)),
    triggered-at: uint,
    resolved-at: (optional uint),
    automated-response: bool,
    manual-intervention: bool
  }
)

(define-map grid-operators
  { operator: principal }
  {
    authorization-level: uint, ;; 1-5
    assigned-zones: (list 10 (string-ascii 20)),
    active-since: uint,
    total-interventions: uint
  }
)

;; Private Functions
(define-private (calculate-grid-health-score 
  (frequency uint) 
  (voltage uint) 
  (load-pct uint) 
  (reserve-pct uint)
)
  (let (
    (frequency-score (if (and (>= frequency u4990) (<= frequency u5010)) u100 
                      (if (and (>= frequency u4980) (<= frequency u5020)) u75 u25)))
    (voltage-score (if (and (>= voltage u22700) (<= voltage u23300)) u100
                    (if (and (>= voltage u22000) (<= voltage u24000)) u75 u25)))
    (load-score (if (< load-pct u70) u100
                 (if (< load-pct u85) u75
                  (if (< load-pct u95) u50 u10))))
    (reserve-score (if (> reserve-pct u20) u100
                    (if (> reserve-pct u10) u75 u25)))
  )
    (/ (+ frequency-score voltage-score load-score reserve-score) u4)
  )
)

(define-private (trigger-emergency-response (load-pct uint))
  (begin
    (if (>= load-pct CRITICAL-LOAD-THRESHOLD)
      (begin
        (var-set emergency-mode true)
        (var-set load-shedding-active true)
        true
      )
      false
    )
  )
)

(define-private (calculate-storage-needed (predicted-demand uint) (available-supply uint))
  (if (> predicted-demand available-supply)
    (- predicted-demand available-supply)
    u0
  )
)

;; Public Functions

;; Record real-time grid stability metrics
(define-public (record-stability-metrics 
  (frequency uint) 
  (voltage uint) 
  (total-demand uint) 
  (total-supply uint) 
  (renewable-pct uint) 
  (storage-level uint)
)
  (let (
    (load-percentage (if (> (var-get total-grid-capacity) u0) 
                      (/ (* total-demand u100) (var-get total-grid-capacity)) 
                      u0))
    (reserve-pct (if (> (var-get total-grid-capacity) u0)
                  (/ (* (var-get reserve-capacity) u100) (var-get total-grid-capacity))
                  u0))
    (health-score (calculate-grid-health-score frequency voltage load-percentage reserve-pct))
  )
    ;; Update current grid state
    (var-set grid-frequency frequency)
    (var-set grid-voltage voltage)
    (var-set current-grid-load total-demand)
    
    ;; Record metrics
    (map-set stability-metrics
      { timestamp: burn-block-height }
      {
        frequency: frequency,
        voltage: voltage,
        load-percentage: load-percentage,
        total-demand: total-demand,
        total-supply: total-supply,
        renewable-percentage: renewable-pct,
        storage-level: storage-level,
        grid-health-score: health-score
      }
    )
    
    ;; Trigger emergency response if needed
    (trigger-emergency-response load-percentage)
    
    (ok health-score)
  )
)

;; Create demand prediction
(define-public (create-demand-prediction 
  (prediction-hour uint) 
  (predicted-demand uint) 
  (confidence-level uint) 
  (renewable-forecast uint)
)
  (let (
    (storage-needed (calculate-storage-needed predicted-demand renewable-forecast))
    (peak-probability (if (> predicted-demand (var-get current-grid-load)) u75 u25))
  )
    (asserts! (<= confidence-level u100) ERR-INVALID-AMOUNT)
    
    (map-set demand-predictions
      { prediction-hour: prediction-hour }
      {
        predicted-demand: predicted-demand,
        confidence-level: confidence-level,
        peak-probability: peak-probability,
        renewable-forecast: renewable-forecast,
        storage-requirement: storage-needed,
        created-at: burn-block-height
      }
    )
    (ok true)
  )
)

;; Register energy storage system
(define-public (register-storage-system 
  (capacity uint) 
  (max-discharge-rate uint) 
  (max-charge-rate uint) 
  (efficiency uint) 
  (location (string-ascii 50))
)
  (let (
    (storage-id (var-get next-storage-id))
    (caller tx-sender)
  )
    (asserts! (> capacity u0) ERR-INVALID-AMOUNT)
    (asserts! (> max-discharge-rate u0) ERR-INVALID-AMOUNT)
    (asserts! (<= efficiency u100) ERR-INVALID-AMOUNT)
    
    (map-set energy-storage-systems
      { storage-id: storage-id }
      {
        owner: caller,
        capacity: capacity,
        current-charge: u0,
        max-discharge-rate: max-discharge-rate,
        max-charge-rate: max-charge-rate,
        efficiency: efficiency,
        location: location,
        status: "available",
        is-grid-connected: true,
        last-used: burn-block-height
      }
    )
    
    (var-set next-storage-id (+ storage-id u1))
    (ok storage-id)
  )
)

;; Execute load balancing action
(define-public (execute-load-balancing 
  (action-type (string-ascii 30)) 
  (target-amount uint) 
  (affected-zones (list 10 (string-ascii 20))) 
  (priority-level uint)
)
  (let (
    (action-id (var-get next-alert-id))
  )
    (asserts! (> target-amount u0) ERR-INVALID-AMOUNT)
    (asserts! (<= priority-level u5) ERR-INVALID-AMOUNT)
    
    (map-set load-balancing-actions
      { action-id: action-id }
      {
        action-type: action-type,
        target-amount: target-amount,
        affected-zones: affected-zones,
        priority-level: priority-level,
        executed-at: burn-block-height,
        completion-status: "executing",
        effectiveness: u0
      }
    )
    
    ;; Update grid load based on action
    (begin
      (if (is-eq action-type "load-shed")
        (var-set current-grid-load (- (var-get current-grid-load) target-amount))
        (if (is-eq action-type "storage-discharge")
          (var-set reserve-capacity (+ (var-get reserve-capacity) target-amount))
          true
        )
      )
      true
    )
    
    (var-set next-alert-id (+ action-id u1))
    (ok action-id)
  )
)

;; Activate storage system for grid support
(define-public (activate-storage (storage-id uint) (discharge-amount uint))
  (let (
    (storage (unwrap! (map-get? energy-storage-systems { storage-id: storage-id }) ERR-NOT-FOUND))
    (caller tx-sender)
  )
    (asserts! (is-eq caller (get owner storage)) ERR-UNAUTHORIZED)
    (asserts! (get is-grid-connected storage) ERR-INVALID-STATUS)
    (asserts! (>= (get current-charge storage) discharge-amount) ERR-INSUFFICIENT-CAPACITY)
    (asserts! (<= discharge-amount (get max-discharge-rate storage)) ERR-INVALID-AMOUNT)
    
    ;; Update storage status
    (map-set energy-storage-systems
      { storage-id: storage-id }
      (merge storage {
        status: "discharging",
        current-charge: (- (get current-charge storage) discharge-amount),
        last-used: burn-block-height
      })
    )
    
    ;; Add to grid supply
    (var-set reserve-capacity (+ (var-get reserve-capacity) discharge-amount))
    
    (ok true)
  )
)

;; Create emergency alert
(define-public (create-emergency-alert 
  (alert-type (string-ascii 30)) 
  (severity uint) 
  (description (string-ascii 100)) 
  (affected-areas (list 5 (string-ascii 30)))
)
  (let (
    (alert-id (var-get next-alert-id))
  )
    (asserts! (<= severity u5) ERR-INVALID-AMOUNT)
    
    (map-set emergency-alerts
      { alert-id: alert-id }
      {
        alert-type: alert-type,
        severity: severity,
        description: description,
        affected-areas: affected-areas,
        triggered-at: burn-block-height,
        resolved-at: none,
        automated-response: true,
        manual-intervention: false
      }
    )
    
    (var-set next-alert-id (+ alert-id u1))
    (ok alert-id)
  )
)

;; Register grid operator
(define-public (register-grid-operator 
  (operator principal) 
  (authorization-level uint) 
  (assigned-zones (list 10 (string-ascii 20)))
)
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    (asserts! (<= authorization-level u5) ERR-INVALID-AMOUNT)
    
    (map-set grid-operators
      { operator: operator }
      {
        authorization-level: authorization-level,
        assigned-zones: assigned-zones,
        active-since: burn-block-height,
        total-interventions: u0
      }
    )
    (ok true)
  )
)

;; Resolve emergency situation
(define-public (resolve-emergency (alert-id uint) (manual-intervention bool))
  (let (
    (alert (unwrap! (map-get? emergency-alerts { alert-id: alert-id }) ERR-NOT-FOUND))
    (operator (map-get? grid-operators { operator: tx-sender }))
  )
    (asserts! (is-some operator) ERR-UNAUTHORIZED)
    (asserts! (is-none (get resolved-at alert)) ERR-INVALID-STATUS)
    
    ;; Update alert status
    (map-set emergency-alerts
      { alert-id: alert-id }
      (merge alert {
        resolved-at: (some burn-block-height),
        manual-intervention: manual-intervention
      })
    )
    
    ;; Deactivate emergency mode if this was critical
    (if (>= (get severity alert) u4)
      (begin
        (var-set emergency-mode false)
        (var-set load-shedding-active false)
      )
      true
    )
    
    (ok true)
  )
)

;; Update storage charge level
(define-public (update-storage-charge (storage-id uint) (new-charge uint))
  (let (
    (storage (unwrap! (map-get? energy-storage-systems { storage-id: storage-id }) ERR-NOT-FOUND))
    (caller tx-sender)
  )
    (asserts! (is-eq caller (get owner storage)) ERR-UNAUTHORIZED)
    (asserts! (<= new-charge (get capacity storage)) ERR-INVALID-AMOUNT)
    
    (map-set energy-storage-systems
      { storage-id: storage-id }
      (merge storage {
        current-charge: new-charge,
        status: (if (is-eq new-charge u0) "available" 
                 (if (is-eq new-charge (get capacity storage)) "charged" "charging"))
      })
    )
    (ok true)
  )
)

;; Read-only functions

(define-read-only (get-stability-metrics (timestamp uint))
  (map-get? stability-metrics { timestamp: timestamp })
)

(define-read-only (get-demand-prediction (prediction-hour uint))
  (map-get? demand-predictions { prediction-hour: prediction-hour })
)

(define-read-only (get-storage-system (storage-id uint))
  (map-get? energy-storage-systems { storage-id: storage-id })
)

(define-read-only (get-emergency-alert (alert-id uint))
  (map-get? emergency-alerts { alert-id: alert-id })
)

(define-read-only (get-current-grid-status)
  {
    frequency: (var-get grid-frequency),
    voltage: (var-get grid-voltage),
    load: (var-get current-grid-load),
    capacity: (var-get total-grid-capacity),
    reserve: (var-get reserve-capacity),
    emergency-mode: (var-get emergency-mode),
    load-shedding: (var-get load-shedding-active)
  }
)

(define-read-only (get-load-percentage)
  (if (> (var-get total-grid-capacity) u0)
    (/ (* (var-get current-grid-load) u100) (var-get total-grid-capacity))
    u0
  )
)

(define-read-only (is-emergency-active)
  (var-get emergency-mode)
)

(define-read-only (get-grid-operator (operator principal))
  (map-get? grid-operators { operator: operator })
)

;; title: grid-stability-manager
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

