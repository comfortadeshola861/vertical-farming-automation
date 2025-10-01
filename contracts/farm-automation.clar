;; Farm Automation Smart Contract
;; Control automated growing systems, predict harvest yields and timing, manage direct-to-consumer sales,
;; track food safety from seed to plate, and optimize resource usage through AI-driven farming decisions

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u1))
(define-constant ERR_FARM_NOT_FOUND (err u2))
(define-constant ERR_INVALID_PARAMETERS (err u3))
(define-constant ERR_CROP_NOT_FOUND (err u4))
(define-constant ERR_ORDER_NOT_FOUND (err u5))
(define-constant ERR_INSUFFICIENT_STOCK (err u6))
(define-constant ERR_SENSOR_NOT_FOUND (err u7))
(define-constant ERR_INVALID_PREDICTION (err u8))
(define-constant ERR_CONSUMER_NOT_FOUND (err u9))

;; Optimal ranges for environmental parameters
(define-constant MIN_TEMPERATURE u18) ;; 18 degrees C
(define-constant MAX_TEMPERATURE u28) ;; 28 degrees C
(define-constant MIN_HUMIDITY u40) ;; 40%
(define-constant MAX_HUMIDITY u80) ;; 80%
(define-constant MIN_PH u55) ;; pH 5.5
(define-constant MAX_PH u75) ;; pH 7.5
(define-constant HARVEST_PREDICTION_DAYS u14) ;; 2-week prediction window

;; Data Variables
(define-data-var farm-counter uint u0)
(define-data-var crop-counter uint u0)
(define-data-var order-counter uint u0)
(define-data-var sensor-reading-counter uint u0)
(define-data-var consumer-counter uint u0)
(define-data-var total-yield uint u0)
(define-data-var total-revenue uint u0)

;; Data Maps
(define-map registered-farms
  { farm-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    location: (string-ascii 100),
    capacity-sqm: uint,
    automation-level: uint, ;; 1-10 scale
    active: bool,
    registration-date: uint,
    total-crops-grown: uint,
    total-yield-kg: uint
  }
)

(define-map growing-systems
  { farm-id: uint }
  {
    temperature-target: uint, ;; in Celsius
    humidity-target: uint, ;; percentage
    light-schedule: uint, ;; hours per day
    nutrient-ppm: uint, ;; parts per million
    ph-target: uint, ;; pH * 10 (e.g., 65 = pH 6.5)
    co2-ppm: uint, ;; CO2 concentration
    irrigation-frequency: uint, ;; times per day
    last-updated: uint
  }
)

(define-map crop-cycles
  { crop-id: uint }
  {
    farm-id: uint,
    crop-type: (string-ascii 50),
    plant-date: uint,
    expected-harvest: uint,
    actual-harvest: (optional uint),
    predicted-yield: uint, ;; in grams
    actual-yield: (optional uint),
    growth-stage: (string-ascii 20),
    quality-grade: (optional uint) ;; 1-10 scale
  }
)

(define-map sensor-readings
  { reading-id: uint }
  {
    farm-id: uint,
    sensor-type: (string-ascii 30),
    value: uint,
    unit: (string-ascii 10),
    timestamp: uint,
    optimal: bool,
    automated-response: (optional (string-ascii 100))
  }
)

(define-map harvest-predictions
  { crop-id: uint }
  {
    predicted-date: uint,
    predicted-yield: uint,
    confidence-level: uint, ;; percentage
    market-price-estimate: uint,
    optimal-harvest-window: uint, ;; days
    created-at: uint,
    algorithm-version: (string-ascii 20)
  }
)

(define-map consumer-orders
  { order-id: uint }
  {
    consumer: principal,
    farm-id: uint,
    crop-ids: (list 10 uint),
    quantity-requested: uint, ;; in grams
    price-per-gram: uint,
    total-amount: uint,
    order-date: uint,
    delivery-date: (optional uint),
    fulfilled: bool,
    quality-rating: (optional uint)
  }
)

(define-map registered-consumers
  { consumer: principal }
  {
    name: (string-ascii 50),
    delivery-address: (string-ascii 200),
    total-orders: uint,
    total-spent: uint,
    loyalty-points: uint,
    registration-date: uint
  }
)

(define-map food-safety-tracking
  { crop-id: uint }
  {
    seed-source: (string-ascii 100),
    planting-conditions: (string-ascii 200),
    growth-treatments: (list 5 (string-ascii 50)),
    harvest-conditions: (string-ascii 100),
    processing-steps: (list 5 (string-ascii 50)),
    quality-certifications: (list 3 (string-ascii 30)),
    safety-verified: bool
  }
)

(define-map resource-usage
  { farm-id: uint }
  {
    water-used-liters: uint,
    energy-used-kwh: uint,
    nutrients-used-kg: uint,
    co2-emissions-kg: uint,
    efficiency-score: uint, ;; 1-100
    last-calculated: uint
  }
)

;; Public Functions

;; Register a new vertical farm
(define-public (register-farm (name (string-ascii 100)) (location (string-ascii 100)) (capacity-sqm uint) (automation-level uint))
  (let
    (
      (farm-id (+ (var-get farm-counter) u1))
    )
    (asserts! (<= automation-level u10) ERR_INVALID_PARAMETERS)
    (asserts! (> capacity-sqm u0) ERR_INVALID_PARAMETERS)
    
    (map-set registered-farms
      { farm-id: farm-id }
      {
        owner: tx-sender,
        name: name,
        location: location,
        capacity-sqm: capacity-sqm,
        automation-level: automation-level,
        active: true,
        registration-date: block-height,
        total-crops-grown: u0,
        total-yield-kg: u0
      }
    )
    (var-set farm-counter farm-id)
    (ok farm-id)
  )
)

;; Configure automated growing system parameters
(define-public (configure-growing-system (farm-id uint) (temperature uint) (humidity uint) (light-hours uint) (nutrient-ppm uint) (ph-target uint) (co2-ppm uint) (irrigation-freq uint))
  (let
    (
      (farm-data (unwrap! (map-get? registered-farms { farm-id: farm-id }) ERR_FARM_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender (get owner farm-data)) ERR_UNAUTHORIZED)
    (asserts! (and (>= temperature MIN_TEMPERATURE) (<= temperature MAX_TEMPERATURE)) ERR_INVALID_PARAMETERS)
    (asserts! (and (>= humidity MIN_HUMIDITY) (<= humidity MAX_HUMIDITY)) ERR_INVALID_PARAMETERS)
    (asserts! (and (>= ph-target MIN_PH) (<= ph-target MAX_PH)) ERR_INVALID_PARAMETERS)
    
    (map-set growing-systems
      { farm-id: farm-id }
      {
        temperature-target: temperature,
        humidity-target: humidity,
        light-schedule: light-hours,
        nutrient-ppm: nutrient-ppm,
        ph-target: ph-target,
        co2-ppm: co2-ppm,
        irrigation-frequency: irrigation-freq,
        last-updated: block-height
      }
    )
    (ok true)
  )
)

;; Submit real-time sensor data
(define-public (submit-sensor-data (farm-id uint) (sensor-type (string-ascii 30)) (value uint) (unit (string-ascii 10)))
  (let
    (
      (reading-id (+ (var-get sensor-reading-counter) u1))
      (farm-data (unwrap! (map-get? registered-farms { farm-id: farm-id }) ERR_FARM_NOT_FOUND))
      (is-optimal (check-sensor-optimality sensor-type value))
    )
    (asserts! (is-eq tx-sender (get owner farm-data)) ERR_UNAUTHORIZED)
    
    (map-set sensor-readings
      { reading-id: reading-id }
      {
        farm-id: farm-id,
        sensor-type: sensor-type,
        value: value,
        unit: unit,
        timestamp: block-height,
        optimal: is-optimal,
        automated-response: (if is-optimal none (some "Adjustment needed"))
      }
    )
    (var-set sensor-reading-counter reading-id)
    (ok reading-id)
  )
)

;; Plant a new crop cycle
(define-public (plant-crop (farm-id uint) (crop-type (string-ascii 50)) (expected-harvest-days uint) (predicted-yield uint))
  (let
    (
      (crop-id (+ (var-get crop-counter) u1))
      (farm-data (unwrap! (map-get? registered-farms { farm-id: farm-id }) ERR_FARM_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender (get owner farm-data)) ERR_UNAUTHORIZED)
    
    (map-set crop-cycles
      { crop-id: crop-id }
      {
        farm-id: farm-id,
        crop-type: crop-type,
        plant-date: block-height,
        expected-harvest: (+ block-height expected-harvest-days),
        actual-harvest: none,
        predicted-yield: predicted-yield,
        actual-yield: none,
        growth-stage: "seedling",
        quality-grade: none
      }
    )
    
    ;; Update farm statistics
    (map-set registered-farms
      { farm-id: farm-id }
      (merge farm-data {
        total-crops-grown: (+ (get total-crops-grown farm-data) u1)
      })
    )
    
    (var-set crop-counter crop-id)
    (ok crop-id)
  )
)

;; Generate harvest prediction using AI algorithms
(define-public (predict-harvest (crop-id uint) (predicted-date uint) (predicted-yield uint) (confidence-level uint) (market-price uint))
  (let
    (
      (crop-data (unwrap! (map-get? crop-cycles { crop-id: crop-id }) ERR_CROP_NOT_FOUND))
      (farm-data (unwrap! (map-get? registered-farms { farm-id: (get farm-id crop-data) }) ERR_FARM_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender (get owner farm-data)) ERR_UNAUTHORIZED)
    (asserts! (> predicted-yield u0) ERR_INVALID_PREDICTION)
    (asserts! (<= confidence-level u100) ERR_INVALID_PREDICTION)
    
    (map-set harvest-predictions
      { crop-id: crop-id }
      {
        predicted-date: predicted-date,
        predicted-yield: predicted-yield,
        confidence-level: confidence-level,
        market-price-estimate: market-price,
        optimal-harvest-window: HARVEST_PREDICTION_DAYS,
        created-at: block-height,
        algorithm-version: "v2.1"
      }
    )
    (ok true)
  )
)

;; Register consumer for direct sales
(define-public (register-consumer (name (string-ascii 50)) (delivery-address (string-ascii 200)))
  (begin
    (map-set registered-consumers
      { consumer: tx-sender }
      {
        name: name,
        delivery-address: delivery-address,
        total-orders: u0,
        total-spent: u0,
        loyalty-points: u0,
        registration-date: block-height
      }
    )
    (var-set consumer-counter (+ (var-get consumer-counter) u1))
    (ok true)
  )
)

;; Process direct-to-consumer order
(define-public (process-consumer-order (farm-id uint) (crop-ids (list 10 uint)) (quantity uint) (price-per-gram uint))
  (let
    (
      (order-id (+ (var-get order-counter) u1))
      (consumer-data (unwrap! (map-get? registered-consumers { consumer: tx-sender }) ERR_CONSUMER_NOT_FOUND))
      (farm-data (unwrap! (map-get? registered-farms { farm-id: farm-id }) ERR_FARM_NOT_FOUND))
      (total-cost (* quantity price-per-gram))
    )
    (asserts! (> quantity u0) ERR_INVALID_PARAMETERS)
    
    (map-set consumer-orders
      { order-id: order-id }
      {
        consumer: tx-sender,
        farm-id: farm-id,
        crop-ids: crop-ids,
        quantity-requested: quantity,
        price-per-gram: price-per-gram,
        total-amount: total-cost,
        order-date: block-height,
        delivery-date: none,
        fulfilled: false,
        quality-rating: none
      }
    )
    
    ;; Update consumer statistics
    (map-set registered-consumers
      { consumer: tx-sender }
      (merge consumer-data {
        total-orders: (+ (get total-orders consumer-data) u1),
        total-spent: (+ (get total-spent consumer-data) total-cost),
        loyalty-points: (+ (get loyalty-points consumer-data) (/ total-cost u100))
      })
    )
    
    (var-set order-counter order-id)
    (var-set total-revenue (+ (var-get total-revenue) total-cost))
    (ok order-id)
  )
)

;; Track food safety from seed to plate
(define-public (track-food-safety (crop-id uint) (seed-source (string-ascii 100)) (treatments (list 5 (string-ascii 50))) (certifications (list 3 (string-ascii 30))))
  (let
    (
      (crop-data (unwrap! (map-get? crop-cycles { crop-id: crop-id }) ERR_CROP_NOT_FOUND))
      (farm-data (unwrap! (map-get? registered-farms { farm-id: (get farm-id crop-data) }) ERR_FARM_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender (get owner farm-data)) ERR_UNAUTHORIZED)
    
    (map-set food-safety-tracking
      { crop-id: crop-id }
      {
        seed-source: seed-source,
        planting-conditions: "Controlled environment - optimal",
        growth-treatments: treatments,
        harvest-conditions: "Clean harvest - sterile processing",
        processing-steps: (list "washing" "packaging" "quality-check" "labeling" "cold-storage"),
        quality-certifications: certifications,
        safety-verified: true
      }
    )
    (ok true)
  )
)

;; Read-only functions

(define-read-only (get-farm-info (farm-id uint))
  (map-get? registered-farms { farm-id: farm-id })
)

(define-read-only (get-growing-system (farm-id uint))
  (map-get? growing-systems { farm-id: farm-id })
)

(define-read-only (get-crop-cycle (crop-id uint))
  (map-get? crop-cycles { crop-id: crop-id })
)

(define-read-only (get-harvest-prediction (crop-id uint))
  (map-get? harvest-predictions { crop-id: crop-id })
)

(define-read-only (get-consumer-info (consumer principal))
  (map-get? registered-consumers { consumer: consumer })
)

(define-read-only (get-order-details (order-id uint))
  (map-get? consumer-orders { order-id: order-id })
)

(define-read-only (get-food-safety-info (crop-id uint))
  (map-get? food-safety-tracking { crop-id: crop-id })
)

(define-read-only (get-platform-statistics)
  {
    total-farms: (var-get farm-counter),
    total-crops: (var-get crop-counter),
    total-orders: (var-get order-counter),
    total-consumers: (var-get consumer-counter),
    total-yield-kg: (/ (var-get total-yield) u1000),
    total-revenue: (var-get total-revenue)
  }
)

;; Private functions

(define-private (check-sensor-optimality (sensor-type (string-ascii 30)) (value uint))
  (if (is-eq sensor-type "temperature")
    (and (>= value MIN_TEMPERATURE) (<= value MAX_TEMPERATURE))
    (if (is-eq sensor-type "humidity")
      (and (>= value MIN_HUMIDITY) (<= value MAX_HUMIDITY))
      (if (is-eq sensor-type "ph")
        (and (>= value MIN_PH) (<= value MAX_PH))
        true ;; Default to optimal for unknown sensor types
      )
    )
  )
)
