;; Material Flow Tracking Contract
;; Track material flows and waste outputs from local businesses

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u400))
(define-constant ERR_NOT_FOUND (err u401))
(define-constant ERR_INVALID_DATA (err u402))
(define-constant ERR_BUSINESS_EXISTS (err u403))

;; Data Variables
(define-data-var flow-counter uint u0)
(define-data-var business-counter uint u0)
(define-data-var total-waste-tracked uint u0)

;; Data Maps
(define-map registered-businesses
  principal
  {
    business-name: (string-ascii 100),
    business-type: (string-ascii 50),
    location: (string-ascii 200),
    registration-date: uint,
    verified: bool,
    sustainability-score: uint
  }
)

(define-map material-flows
  uint
  {
    business: principal,
    material-type: (string-ascii 50),
    quantity: uint,
    unit: (string-ascii 20),
    quality-score: uint,
    flow-date: uint,
    flow-type: (string-ascii 20),
    destination: (optional principal),
    environmental-impact: uint
  }
)

(define-map material-categories
  (string-ascii 50)
  {
    category-name: (string-ascii 100),
    recyclability: uint,
    toxicity-level: uint,
    economic-value: uint,
    processing-requirements: (string-ascii 300)
  }
)

;; Public Functions
(define-public (register-business (name (string-ascii 100)) (type (string-ascii 50)) (location (string-ascii 200)))
  (begin
    (asserts! (is-none (map-get? registered-businesses tx-sender)) ERR_BUSINESS_EXISTS)
    
    (map-set registered-businesses tx-sender
      {
        business-name: name,
        business-type: type,
        location: location,
        registration-date: block-height,
        verified: false,
        sustainability-score: u0
      }
    )
    
    (var-set business-counter (+ (var-get business-counter) u1))
    (ok true)
  )
)

(define-public (record-material-flow (material-type (string-ascii 50)) (quantity uint) (unit (string-ascii 20)) (quality uint) (flow-type (string-ascii 20)) (destination (optional principal)))
  (let
    (
      (flow-id (+ (var-get flow-counter) u1))
      (business-info (unwrap! (map-get? registered-businesses tx-sender) ERR_NOT_FOUND))
    )
    (asserts! (> quantity u0) ERR_INVALID_DATA)
    (asserts! (<= quality u100) ERR_INVALID_DATA)
    
    (map-set material-flows flow-id
      {
        business: tx-sender,
        material-type: material-type,
        quantity: quantity,
        unit: unit,
        quality-score: quality,
        flow-date: block-height,
        flow-type: flow-type,
        destination: destination,
        environmental-impact: (calculate-environmental-impact material-type quantity)
      }
    )
    
    (var-set flow-counter flow-id)
    (var-set total-waste-tracked (+ (var-get total-waste-tracked) quantity))
    (ok flow-id)
  )
)

(define-public (verify-business (business principal))
  (let
    (
      (business-info (unwrap! (map-get? registered-businesses business) ERR_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    
    (map-set registered-businesses business
      (merge business-info { verified: true })
    )
    
    (ok true)
  )
)

(define-public (update-sustainability-score (business principal) (score uint))
  (let
    (
      (business-info (unwrap! (map-get? registered-businesses business) ERR_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (<= score u100) ERR_INVALID_DATA)
    
    (map-set registered-businesses business
      (merge business-info { sustainability-score: score })
    )
    
    (ok true)
  )
)

(define-public (define-material-category (material (string-ascii 50)) (name (string-ascii 100)) (recyclability uint) (toxicity uint) (value uint) (processing (string-ascii 300)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    
    (map-set material-categories material
      {
        category-name: name,
        recyclability: recyclability,
        toxicity-level: toxicity,
        economic-value: value,
        processing-requirements: processing
      }
    )
    
    (ok true)
  )
)

;; Private Functions
(define-private (calculate-environmental-impact (material-type (string-ascii 50)) (quantity uint))
  (let
    (
      (category (map-get? material-categories material-type))
    )
    (match category
      cat-data (* quantity (get toxicity-level cat-data))
      (* quantity u5) ;; Default impact multiplier
    )
  )
)

;; Read-only Functions
(define-read-only (get-business-info (business principal))
  (map-get? registered-businesses business)
)

(define-read-only (get-material-flow (flow-id uint))
  (map-get? material-flows flow-id)
)

(define-read-only (get-material-category (material (string-ascii 50)))
  (map-get? material-categories material)
)

(define-read-only (get-business-flows (business principal))
  ;; Simplified - in practice would use iteration or indexing
  (some {total-flows: u0, last-flow: u0})
)

(define-read-only (get-platform-stats)
  {
    total-businesses: (var-get business-counter),
    total-flows: (var-get flow-counter),
    total-waste-tracked: (var-get total-waste-tracked)
  }
)
