
;; title: weather-insurance
;; version: 1.0
;; summary: Parametric weather-based insurance contract
;; description: Automates insurance payouts based on verified weather data

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u401))
(define-constant ERR_POLICY_NOT_FOUND (err u404))
(define-constant ERR_POLICY_EXPIRED (err u403))
(define-constant ERR_ALREADY_CLAIMED (err u409))
(define-constant ERR_INVALID_PREMIUM (err u400))
(define-constant ERR_INSUFFICIENT_FUNDS (err u402))

;; data vars
(define-data-var next-policy-id uint u1)
(define-data-var oracle-address principal tx-sender)

;; data maps
(define-map policies
  { policy-id: uint }
  {
    holder: principal,
    premium: uint,
    coverage-amount: uint,
    location: (string-ascii 50),
    weather-trigger: (string-ascii 20),
    trigger-threshold: uint,
    start-block: uint,
    end-block: uint,
    claimed: bool
  }
)

(define-map weather-reports
  { location: (string-ascii 50), block-height: uint }
  {
    temperature: int,
    rainfall: uint,
    wind-speed: uint,
    reporter: principal
  }
)

;; public functions
(define-public (create-policy 
    (premium uint)
    (coverage-amount uint)
    (location (string-ascii 50))
    (weather-trigger (string-ascii 20))
    (trigger-threshold uint)
    (duration-blocks uint))
  (let
    (
      (policy-id (var-get next-policy-id))
      (start-block stacks-block-height)
      (end-block (+ stacks-block-height duration-blocks))
    )
    (asserts! (> premium u0) ERR_INVALID_PREMIUM)
    (asserts! (> coverage-amount u0) ERR_INVALID_PREMIUM)
    (try! (stx-transfer? premium tx-sender (as-contract tx-sender)))
    (map-set policies
      { policy-id: policy-id }
      {
        holder: tx-sender,
        premium: premium,
        coverage-amount: coverage-amount,
        location: location,
        weather-trigger: weather-trigger,
        trigger-threshold: trigger-threshold,
        start-block: start-block,
        end-block: end-block,
        claimed: false
      }
    )
    (var-set next-policy-id (+ policy-id u1))
    (ok policy-id)
  )
)

(define-public (submit-weather-data 
    (location (string-ascii 50))
    (temperature int)
    (rainfall uint)
    (wind-speed uint))
  (begin
    (asserts! (is-eq tx-sender (var-get oracle-address)) ERR_NOT_AUTHORIZED)
    (map-set weather-reports
      { location: location, block-height: stacks-block-height }
      {
        temperature: temperature,
        rainfall: rainfall,
        wind-speed: wind-speed,
        reporter: tx-sender
      }
    )
    (ok true)
  )
)

(define-public (claim-payout (policy-id uint))
  (let
    (
      (policy (unwrap! (map-get? policies { policy-id: policy-id }) ERR_POLICY_NOT_FOUND))
      (current-block stacks-block-height)
    )
    (asserts! (is-eq tx-sender (get holder policy)) ERR_NOT_AUTHORIZED)
    (asserts! (>= current-block (get start-block policy)) ERR_POLICY_EXPIRED)
    (asserts! (<= current-block (get end-block policy)) ERR_POLICY_EXPIRED)
    (asserts! (is-eq (get claimed policy) false) ERR_ALREADY_CLAIMED)
    (asserts! (is-trigger-met policy-id) ERR_NOT_AUTHORIZED)
    (try! (as-contract (stx-transfer? (get coverage-amount policy) tx-sender (get holder policy))))
    (map-set policies
      { policy-id: policy-id }
      (merge policy { claimed: true })
    )
    (ok true)
  )
)

(define-public (set-oracle-address (new-oracle principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (var-set oracle-address new-oracle)
    (ok true)
  )
)

;; read only functions
(define-read-only (get-policy (policy-id uint))
  (map-get? policies { policy-id: policy-id })
)

(define-read-only (get-weather-report (location (string-ascii 50)) (block-height-param uint))
  (map-get? weather-reports { location: location, block-height: block-height-param })
)

(define-read-only (get-oracle-address)
  (var-get oracle-address)
)

(define-read-only (is-trigger-met (policy-id uint))
  (let
    (
      (policy (unwrap! (map-get? policies { policy-id: policy-id }) false))
      (location (get location policy))
      (trigger (get weather-trigger policy))
      (threshold (get trigger-threshold policy))
      (weather-data (map-get? weather-reports { location: location, block-height: stacks-block-height }))
    )
    (match weather-data
      data
      (if (is-eq trigger "rainfall")
        (>= (get rainfall data) threshold)
        (if (is-eq trigger "temperature")
          (<= (get temperature data) (if (< threshold u2147483648) (to-int threshold) 0))
          (if (is-eq trigger "wind-speed")
            (>= (get wind-speed data) threshold)
            false
          )
        )
      )
      false
    )
  )
)
