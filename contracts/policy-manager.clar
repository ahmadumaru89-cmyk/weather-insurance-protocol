
;; title: policy-manager
;; version: 1.0
;; summary: Policy management and premium calculation contract
;; description: Manages insurance policy templates and calculates premiums based on risk factors

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u401))
(define-constant ERR_TEMPLATE_NOT_FOUND (err u404))
(define-constant ERR_INVALID_PARAMETERS (err u400))
(define-constant ERR_TEMPLATE_EXISTS (err u409))

;; Base premium rates (in microSTX)
(define-constant BASE_PREMIUM_RATE u1000000) ;; 1 STX base rate
(define-constant RISK_MULTIPLIER_LOW u100)   ;; 1.0x
(define-constant RISK_MULTIPLIER_MEDIUM u150) ;; 1.5x
(define-constant RISK_MULTIPLIER_HIGH u200)   ;; 2.0x

;; data vars
(define-data-var next-template-id uint u1)
(define-data-var total-policies-created uint u0)

;; data maps
(define-map policy-templates
  { template-id: uint }
  {
    name: (string-ascii 50),
    coverage-type: (string-ascii 20),
    base-premium: uint,
    max-coverage: uint,
    duration-blocks: uint,
    risk-level: (string-ascii 10),
    active: bool
  }
)

(define-map location-risk-factors
  { location: (string-ascii 50) }
  {
    rainfall-risk: uint,
    temperature-risk: uint,
    wind-risk: uint,
    overall-risk: (string-ascii 10)
  }
)

(define-map user-policies
  { user: principal }
  {
    active-policies: uint,
    total-premiums-paid: uint,
    claims-made: uint
  }
)

;; public functions
(define-public (create-policy-template
    (name (string-ascii 50))
    (coverage-type (string-ascii 20))
    (base-premium uint)
    (max-coverage uint)
    (duration-blocks uint)
    (risk-level (string-ascii 10)))
  (let
    (
      (template-id (var-get next-template-id))
    )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (asserts! (> base-premium u0) ERR_INVALID_PARAMETERS)
    (asserts! (> max-coverage u0) ERR_INVALID_PARAMETERS)
    (asserts! (> duration-blocks u0) ERR_INVALID_PARAMETERS)
    (map-set policy-templates
      { template-id: template-id }
      {
        name: name,
        coverage-type: coverage-type,
        base-premium: base-premium,
        max-coverage: max-coverage,
        duration-blocks: duration-blocks,
        risk-level: risk-level,
        active: true
      }
    )
    (var-set next-template-id (+ template-id u1))
    (ok template-id)
  )
)

(define-public (set-location-risk
    (location (string-ascii 50))
    (rainfall-risk uint)
    (temperature-risk uint)
    (wind-risk uint)
    (overall-risk (string-ascii 10)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (asserts! (<= rainfall-risk u100) ERR_INVALID_PARAMETERS)
    (asserts! (<= temperature-risk u100) ERR_INVALID_PARAMETERS)
    (asserts! (<= wind-risk u100) ERR_INVALID_PARAMETERS)
    (map-set location-risk-factors
      { location: location }
      {
        rainfall-risk: rainfall-risk,
        temperature-risk: temperature-risk,
        wind-risk: wind-risk,
        overall-risk: overall-risk
      }
    )
    (ok true)
  )
)

(define-public (update-user-stats
    (user principal)
    (active-policies uint)
    (total-premiums-paid uint)
    (claims-made uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (map-set user-policies
      { user: user }
      {
        active-policies: active-policies,
        total-premiums-paid: total-premiums-paid,
        claims-made: claims-made
      }
    )
    (ok true)
  )
)

(define-public (deactivate-template (template-id uint))
  (let
    (
      (template (unwrap! (map-get? policy-templates { template-id: template-id }) ERR_TEMPLATE_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (map-set policy-templates
      { template-id: template-id }
      (merge template { active: false })
    )
    (ok true)
  )
)

;; read only functions
(define-read-only (get-policy-template (template-id uint))
  (map-get? policy-templates { template-id: template-id })
)

(define-read-only (get-location-risk (location (string-ascii 50)))
  (map-get? location-risk-factors { location: location })
)

(define-read-only (get-user-stats (user principal))
  (map-get? user-policies { user: user })
)

(define-read-only (calculate-premium
    (template-id uint)
    (coverage-amount uint)
    (location (string-ascii 50))
    (weather-trigger (string-ascii 20)))
  (let
    (
      (template (unwrap! (map-get? policy-templates { template-id: template-id }) (err u0)))
      (location-risk (default-to 
        { rainfall-risk: u50, temperature-risk: u50, wind-risk: u50, overall-risk: "medium" }
        (map-get? location-risk-factors { location: location })
      ))
      (base-premium (get base-premium template))
      (coverage-ratio (/ (* coverage-amount u100) (get max-coverage template)))
    )
    (ok (* base-premium 
         (+ u100 coverage-ratio)
         (get-risk-multiplier (get overall-risk location-risk) weather-trigger)
         (/ u1 u10000)
    ))
  )
)

(define-read-only (get-total-templates)
  (- (var-get next-template-id) u1)
)

(define-read-only (is-template-active (template-id uint))
  (match (map-get? policy-templates { template-id: template-id })
    template (get active template)
    false
  )
)

;; private functions
(define-private (get-risk-multiplier (risk-level (string-ascii 10)) (weather-trigger (string-ascii 20)))
  (if (is-eq risk-level "high")
    RISK_MULTIPLIER_HIGH
    (if (is-eq risk-level "medium")
      RISK_MULTIPLIER_MEDIUM
      RISK_MULTIPLIER_LOW
    )
  )
)

(define-private (get-weather-risk-factor (location-risk { rainfall-risk: uint, temperature-risk: uint, wind-risk: uint, overall-risk: (string-ascii 10) }) (weather-trigger (string-ascii 20)))
  (if (is-eq weather-trigger "rainfall")
    (get rainfall-risk location-risk)
    (if (is-eq weather-trigger "temperature")
      (get temperature-risk location-risk)
      (if (is-eq weather-trigger "wind-speed")
        (get wind-risk location-risk)
        u50
      )
    )
  )
)
