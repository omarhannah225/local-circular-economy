;; Sustainability Metrics Contract
;; Measure and report circular economy impact and sustainability metrics

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u600))
(define-constant ERR_NOT_FOUND (err u601))
(define-constant ERR_INVALID_DATA (err u602))

;; Data Variables
(define-data-var total-waste-diverted uint u0)
(define-data-var total-co2-saved uint u0)
(define-data-var total-economic-value uint u0)
(define-data-var reporting-period uint u0)

;; Data Maps
(define-map business-metrics
  principal
  {
    waste-diverted: uint,
    co2-reduction: uint,
    economic-benefit: uint,
    efficiency-score: uint,
    last-updated: uint,
    certification-level: (string-ascii 20)
  }
)

(define-map impact-reports
  uint
  {
    reporting-business: principal,
    report-period: uint,
    waste-metrics: {diverted: uint, recycled: uint, reused: uint},
    carbon-metrics: {co2-saved: uint, emissions-reduced: uint},
    economic-metrics: {value-created: uint, cost-savings: uint},
    resource-efficiency: uint,
    report-date: uint
  }
)

(define-map material-impact-factors
  (string-ascii 50)
  {
    carbon-factor: uint,
    economic-factor: uint,
    recyclability-factor: uint,
    environmental-score: uint
  }
)

(define-map sustainability-certifications
  principal
  {
    certification-type: (string-ascii 50),
    certification-level: (string-ascii 20),
    issue-date: uint,
    expiry-date: uint,
    certifying-authority: principal,
    performance-score: uint
  }
)

;; Public Functions
(define-public (record-impact-metrics (waste-diverted uint) (co2-saved uint) (economic-value uint) (efficiency-score uint))
  (let
    (
      (current-metrics (default-to 
        {waste-diverted: u0, co2-reduction: u0, economic-benefit: u0, efficiency-score: u0, last-updated: u0, certification-level: "none"}
        (map-get? business-metrics tx-sender)
      ))
    )
    (asserts! (> waste-diverted u0) ERR_INVALID_DATA)
    
    (map-set business-metrics tx-sender
      {
        waste-diverted: (+ (get waste-diverted current-metrics) waste-diverted),
        co2-reduction: (+ (get co2-reduction current-metrics) co2-saved),
        economic-benefit: (+ (get economic-benefit current-metrics) economic-value),
        efficiency-score: efficiency-score,
        last-updated: block-height,
        certification-level: (get certification-level current-metrics)
      }
    )
    
    ;; Update global metrics
    (var-set total-waste-diverted (+ (var-get total-waste-diverted) waste-diverted))
    (var-set total-co2-saved (+ (var-get total-co2-saved) co2-saved))
    (var-set total-economic-value (+ (var-get total-economic-value) economic-value))
    
    (ok true)
  )
)

(define-public (submit-impact-report (waste-data {diverted: uint, recycled: uint, reused: uint}) (carbon-data {co2-saved: uint, emissions-reduced: uint}) (economic-data {value-created: uint, cost-savings: uint}) (efficiency uint))
  (let
    (
      (report-id (+ (var-get reporting-period) u1))
    )
    (map-set impact-reports report-id
      {
        reporting-business: tx-sender,
        report-period: report-id,
        waste-metrics: waste-data,
        carbon-metrics: carbon-data,
        economic-metrics: economic-data,
        resource-efficiency: efficiency,
        report-date: block-height
      }
    )
    
    (var-set reporting-period report-id)
    (ok report-id)
  )
)

(define-public (issue-certification (business principal) (cert-type (string-ascii 50)) (level (string-ascii 20)) (expiry-blocks uint) (score uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    
    (map-set sustainability-certifications business
      {
        certification-type: cert-type,
        certification-level: level,
        issue-date: block-height,
        expiry-date: (+ block-height expiry-blocks),
        certifying-authority: tx-sender,
        performance-score: score
      }
    )
    
    ;; Update business metrics with certification level
    (let
      (
        (current-metrics (default-to
          {waste-diverted: u0, co2-reduction: u0, economic-benefit: u0, efficiency-score: u0, last-updated: u0, certification-level: "none"}
          (map-get? business-metrics business)
        ))
      )
      (map-set business-metrics business
        (merge current-metrics { certification-level: level })
      )
    )
    
    (ok true)
  )
)

(define-public (set-material-impact-factors (material (string-ascii 50)) (carbon-factor uint) (economic-factor uint) (recyclability uint) (env-score uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    
    (map-set material-impact-factors material
      {
        carbon-factor: carbon-factor,
        economic-factor: economic-factor,
        recyclability-factor: recyclability,
        environmental-score: env-score
      }
    )
    
    (ok true)
  )
)

(define-public (calculate-business-sustainability-score (business principal))
  (let
    (
      (metrics (unwrap! (map-get? business-metrics business) ERR_NOT_FOUND))
      (waste-score (* (get waste-diverted metrics) u2))
      (carbon-score (* (get co2-reduction metrics) u3))
      (economic-score (/ (get economic-benefit metrics) u100))
      (efficiency-score (get efficiency-score metrics))
    )
    (ok (/ (+ waste-score carbon-score economic-score efficiency-score) u4))
  )
)

;; Private Functions
(define-private (calculate-environmental-impact (material-type (string-ascii 50)) (quantity uint))
  (let
    (
      (factors (map-get? material-impact-factors material-type))
    )
    (match factors
      factor-data (* quantity (get environmental-score factor-data))
      (* quantity u10) ;; Default impact calculation
    )
  )
)

(define-private (validate-certification-requirements (business principal) (cert-type (string-ascii 50)))
  (let
    (
      (metrics (map-get? business-metrics business))
    )
    (match metrics
      business-data (> (get efficiency-score business-data) u50)
      false
    )
  )
)

;; Read-only Functions
(define-read-only (get-business-metrics (business principal))
  (map-get? business-metrics business)
)

(define-read-only (get-impact-report (report-id uint))
  (map-get? impact-reports report-id)
)

(define-read-only (get-material-factors (material (string-ascii 50)))
  (map-get? material-impact-factors material)
)

(define-read-only (get-certification (business principal))
  (map-get? sustainability-certifications business)
)

(define-read-only (get-global-impact-metrics)
  {
    total-waste-diverted: (var-get total-waste-diverted),
    total-co2-saved: (var-get total-co2-saved),
    total-economic-value: (var-get total-economic-value),
    active-reports: (var-get reporting-period)
  }
)

(define-read-only (calculate-circular-economy-index)
  (let
    (
      (waste-score (/ (var-get total-waste-diverted) u1000))
      (carbon-score (/ (var-get total-co2-saved) u100))
      (economic-score (/ (var-get total-economic-value) u10000))
    )
    (/ (+ waste-score carbon-score economic-score) u3)
  )
)
