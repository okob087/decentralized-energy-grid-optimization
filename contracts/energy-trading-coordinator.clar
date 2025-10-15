;; Energy Trading Coordinator Contract
;; Facilitate peer-to-peer energy trading between prosumers, manage real-time pricing,
;; balance supply and demand, handle energy contracts, and optimize grid efficiency

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-OWNER-ONLY (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-ALREADY-EXISTS (err u102))
(define-constant ERR-INSUFFICIENT-BALANCE (err u103))
(define-constant ERR-INVALID-AMOUNT (err u104))
(define-constant ERR-INVALID-PRICE (err u105))
(define-constant ERR-TRADE-NOT-ACTIVE (err u106))
(define-constant ERR-UNAUTHORIZED (err u107))
(define-constant ERR-INVALID-RATING (err u108))

;; Data Variables
(define-data-var next-prosumer-id uint u1)
(define-data-var next-trade-id uint u1)
(define-data-var base-energy-price uint u100) ;; Base price per kWh in microSTX
(define-data-var grid-efficiency-score uint u85) ;; Grid efficiency percentage
(define-data-var total-energy-traded uint u0)
(define-data-var platform-fee-rate uint u250) ;; 2.5% fee in basis points

;; Data Maps
(define-map prosumers
  { prosumer-id: uint }
  {
    owner: principal,
    energy-capacity: uint, ;; kWh capacity
    available-energy: uint, ;; kWh currently available
    energy-type: (string-ascii 20), ;; solar, wind, hydro, etc.
    price-per-kwh: uint, ;; microSTX per kWh
    location: (string-ascii 50),
    reputation-score: uint, ;; 0-100
    total-trades: uint,
    is-active: bool,
    created-at: uint
  }
)

(define-map energy-trades
  { trade-id: uint }
  {
    seller-id: uint,
    buyer-id: uint,
    energy-amount: uint, ;; kWh
    price-per-kwh: uint, ;; microSTX
    total-cost: uint, ;; microSTX
    trade-status: (string-ascii 20), ;; pending, active, completed, cancelled
    created-at: uint,
    completed-at: (optional uint),
    delivery-deadline: uint
  }
)

(define-map user-balances
  { user: principal }
  { balance: uint }
)

(define-map grid-metrics
  { timestamp: uint }
  {
    total-supply: uint,
    total-demand: uint,
    supply-demand-ratio: uint, ;; percentage
    peak-demand-hour: uint,
    renewable-percentage: uint,
    grid-load: uint
  }
)

(define-map prosumer-by-owner
  { owner: principal }
  { prosumer-id: uint }
)

;; Private Functions
(define-private (calculate-platform-fee (amount uint))
  (/ (* amount (var-get platform-fee-rate)) u10000)
)

(define-private (update-grid-efficiency)
  (let (
    (current-efficiency (var-get grid-efficiency-score))
    (total-traded (var-get total-energy-traded))
  )
    (if (> total-traded u10000) ;; High trading volume improves efficiency
      (var-set grid-efficiency-score (if (>= (+ current-efficiency u1) u100) u100 (+ current-efficiency u1)))
      (var-set grid-efficiency-score (if (<= (- current-efficiency u1) u60) u60 (- current-efficiency u1)))
    )
  )
)

(define-private (adjust-base-price (supply uint) (demand uint))
  (let (
    (current-price (var-get base-energy-price))
    (supply-demand-ratio (if (> demand u0) (/ (* supply u100) demand) u100))
  )
    (begin
      (if (< supply-demand-ratio u90) ;; High demand, increase price
        (var-set base-energy-price (if (>= (+ current-price u10) u500) u500 (+ current-price u10)))
        (if (> supply-demand-ratio u110) ;; High supply, decrease price
          (var-set base-energy-price (if (<= (- current-price u5) u50) u50 (- current-price u5)))
          true
        )
      )
      (var-get base-energy-price)
    )
  )
)

;; Public Functions

;; Register as a prosumer (energy producer/consumer)
(define-public (register-prosumer 
  (energy-capacity uint) 
  (energy-type (string-ascii 20)) 
  (location (string-ascii 50))
  (initial-price uint)
)
  (let (
    (prosumer-id (var-get next-prosumer-id))
    (caller tx-sender)
  )
    (asserts! (is-none (map-get? prosumer-by-owner { owner: caller })) ERR-ALREADY-EXISTS)
    (asserts! (> energy-capacity u0) ERR-INVALID-AMOUNT)
    (asserts! (> initial-price u0) ERR-INVALID-PRICE)
    
    (map-set prosumers
      { prosumer-id: prosumer-id }
      {
        owner: caller,
        energy-capacity: energy-capacity,
        available-energy: u0,
        energy-type: energy-type,
        price-per-kwh: initial-price,
        location: location,
        reputation-score: u75, ;; Starting reputation
        total-trades: u0,
        is-active: true,
        created-at: burn-block-height
      }
    )
    
    (map-set prosumer-by-owner
      { owner: caller }
      { prosumer-id: prosumer-id }
    )
    
    (var-set next-prosumer-id (+ prosumer-id u1))
    (ok prosumer-id)
  )
)

;; Update available energy for a prosumer
(define-public (update-available-energy (energy-amount uint))
  (let (
    (caller tx-sender)
    (prosumer-info (unwrap! (map-get? prosumer-by-owner { owner: caller }) ERR-NOT-FOUND))
    (prosumer-id (get prosumer-id prosumer-info))
    (prosumer (unwrap! (map-get? prosumers { prosumer-id: prosumer-id }) ERR-NOT-FOUND))
  )
    (asserts! (<= energy-amount (get energy-capacity prosumer)) ERR-INVALID-AMOUNT)
    
    (map-set prosumers
      { prosumer-id: prosumer-id }
      (merge prosumer { available-energy: energy-amount })
    )
    (ok true)
  )
)

;; Create an energy trade offer
(define-public (create-trade-offer 
  (buyer-id uint) 
  (energy-amount uint) 
  (delivery-hours uint)
)
  (let (
    (trade-id (var-get next-trade-id))
    (caller tx-sender)
    (seller-info (unwrap! (map-get? prosumer-by-owner { owner: caller }) ERR-NOT-FOUND))
    (seller-id (get prosumer-id seller-info))
    (seller (unwrap! (map-get? prosumers { prosumer-id: seller-id }) ERR-NOT-FOUND))
    (buyer (unwrap! (map-get? prosumers { prosumer-id: buyer-id }) ERR-NOT-FOUND))
    (price-per-kwh (get price-per-kwh seller))
    (total-cost (* energy-amount price-per-kwh))
  )
    (asserts! (get is-active seller) ERR-UNAUTHORIZED)
    (asserts! (get is-active buyer) ERR-NOT-FOUND)
    (asserts! (>= (get available-energy seller) energy-amount) ERR-INSUFFICIENT-BALANCE)
    (asserts! (> energy-amount u0) ERR-INVALID-AMOUNT)
    (asserts! (> delivery-hours u0) ERR-INVALID-AMOUNT)
    
    ;; Create the trade
    (map-set energy-trades
      { trade-id: trade-id }
      {
        seller-id: seller-id,
        buyer-id: buyer-id,
        energy-amount: energy-amount,
        price-per-kwh: price-per-kwh,
        total-cost: total-cost,
        trade-status: "pending",
        created-at: burn-block-height,
        completed-at: none,
        delivery-deadline: (+ burn-block-height delivery-hours)
      }
    )
    
    ;; Update seller's available energy
    (map-set prosumers
      { prosumer-id: seller-id }
      (merge seller { available-energy: (- (get available-energy seller) energy-amount) })
    )
    
    (var-set next-trade-id (+ trade-id u1))
    (ok trade-id)
  )
)

;; Execute/complete an energy trade
(define-public (execute-trade (trade-id uint))
  (let (
    (trade (unwrap! (map-get? energy-trades { trade-id: trade-id }) ERR-NOT-FOUND))
    (seller (unwrap! (map-get? prosumers { prosumer-id: (get seller-id trade) }) ERR-NOT-FOUND))
    (buyer (unwrap! (map-get? prosumers { prosumer-id: (get buyer-id trade) }) ERR-NOT-FOUND))
    (total-cost (get total-cost trade))
    (platform-fee (calculate-platform-fee total-cost))
    (net-payment (- total-cost platform-fee))
  )
    (asserts! (is-eq (get trade-status trade) "pending") ERR-TRADE-NOT-ACTIVE)
    (asserts! (<= burn-block-height (get delivery-deadline trade)) ERR-TRADE-NOT-ACTIVE)
    (asserts! (or (is-eq tx-sender (get owner seller)) (is-eq tx-sender (get owner buyer))) ERR-UNAUTHORIZED)
    
    ;; Update trade status
    (map-set energy-trades
      { trade-id: trade-id }
      (merge trade {
        trade-status: "completed",
        completed-at: (some burn-block-height)
      })
    )
    
    ;; Update prosumer statistics
    (map-set prosumers
      { prosumer-id: (get seller-id trade) }
      (merge seller { total-trades: (+ (get total-trades seller) u1) })
    )
    
    (map-set prosumers
      { prosumer-id: (get buyer-id trade) }
      (merge buyer { total-trades: (+ (get total-trades buyer) u1) })
    )
    
    ;; Update total energy traded
    (var-set total-energy-traded (+ (var-get total-energy-traded) (get energy-amount trade)))
    
    ;; Update grid efficiency
    (update-grid-efficiency)
    
    (ok true)
  )
)

;; Update pricing based on market conditions
(define-public (update-pricing (new-price uint))
  (let (
    (caller tx-sender)
    (prosumer-info (unwrap! (map-get? prosumer-by-owner { owner: caller }) ERR-NOT-FOUND))
    (prosumer-id (get prosumer-id prosumer-info))
    (prosumer (unwrap! (map-get? prosumers { prosumer-id: prosumer-id }) ERR-NOT-FOUND))
  )
    (asserts! (> new-price u0) ERR-INVALID-PRICE)
    (asserts! (get is-active prosumer) ERR-UNAUTHORIZED)
    
    (map-set prosumers
      { prosumer-id: prosumer-id }
      (merge prosumer { price-per-kwh: new-price })
    )
    (ok true)
  )
)

;; Record grid metrics (admin only)
(define-public (record-grid-metrics 
  (total-supply uint) 
  (total-demand uint) 
  (peak-hour uint) 
  (renewable-pct uint)
)
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    
    (let (
      (supply-demand-ratio (if (> total-demand u0) (/ (* total-supply u100) total-demand) u100))
    )
      (map-set grid-metrics
        { timestamp: burn-block-height }
        {
          total-supply: total-supply,
          total-demand: total-demand,
          supply-demand-ratio: supply-demand-ratio,
          peak-demand-hour: peak-hour,
          renewable-percentage: renewable-pct,
          grid-load: (if (> total-supply u0) (/ (* total-demand u100) total-supply) u100)
        }
      )
      
      ;; Adjust base price based on supply/demand
      (adjust-base-price total-supply total-demand)
      (ok true)
    )
  )
)

;; Update prosumer reputation
(define-public (rate-prosumer (prosumer-id uint) (rating uint))
  (let (
    (prosumer (unwrap! (map-get? prosumers { prosumer-id: prosumer-id }) ERR-NOT-FOUND))
    (current-score (get reputation-score prosumer))
    (total-trades (get total-trades prosumer))
  )
    (asserts! (<= rating u100) ERR-INVALID-RATING)
    (asserts! (> total-trades u0) ERR-UNAUTHORIZED) ;; Must have completed trades
    
    ;; Calculate weighted average reputation
    (let (
      (new-score (/ (+ (* current-score total-trades) rating) (+ total-trades u1)))
    )
      (map-set prosumers
        { prosumer-id: prosumer-id }
        (merge prosumer { reputation-score: new-score })
      )
      (ok new-score)
    )
  )
)

;; Read-only functions

(define-read-only (get-prosumer (prosumer-id uint))
  (map-get? prosumers { prosumer-id: prosumer-id })
)

(define-read-only (get-trade (trade-id uint))
  (map-get? energy-trades { trade-id: trade-id })
)

(define-read-only (get-grid-metrics (timestamp uint))
  (map-get? grid-metrics { timestamp: timestamp })
)

(define-read-only (get-base-price)
  (var-get base-energy-price)
)

(define-read-only (get-grid-efficiency)
  (var-get grid-efficiency-score)
)

(define-read-only (get-total-energy-traded)
  (var-get total-energy-traded)
)

(define-read-only (get-prosumer-by-owner (owner principal))
  (map-get? prosumer-by-owner { owner: owner })
)

;; title: energy-trading-coordinator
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

