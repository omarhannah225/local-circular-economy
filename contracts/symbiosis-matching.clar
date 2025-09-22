;; Symbiosis Matching Contract
;; Match waste outputs with businesses that can use them as inputs

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u500))
(define-constant ERR_NOT_FOUND (err u501))
(define-constant ERR_INVALID_MATCH (err u502))
(define-constant ERR_MATCH_EXISTS (err u503))

;; Data Variables
(define-data-var match-counter uint u0)
(define-data-var successful-matches uint u0)
(define-data-var total-transactions uint u0)

;; Data Maps
(define-map waste-listings
  uint
  {
    provider: principal,
    material-type: (string-ascii 50),
    quantity: uint,
    unit: (string-ascii 20),
    quality-score: uint,
    price-per-unit: uint,
    availability-date: uint,
    location: (string-ascii 200),
    status: (string-ascii 20)
  }
)

(define-map resource-requests
  uint
  {
    requester: principal,
    material-needed: (string-ascii 50),
    quantity-needed: uint,
    max-price: uint,
    quality-requirements: uint,
    deadline: uint,
    processing-capability: (string-ascii 300),
    status: (string-ascii 20)
  }
)

(define-map matches
  uint
  {
    waste-listing-id: uint,
    request-id: uint,
    match-score: uint,
    match-date: uint,
    transaction-amount: uint,
    status: (string-ascii 20),
    environmental-benefit: uint
  }
)

(define-map business-profiles
  principal
  {
    business-type: (string-ascii 50),
    processing-capabilities: (list 10 (string-ascii 50)),
    preferred-materials: (list 10 (string-ascii 50)),
    location: (string-ascii 200),
    reputation-score: uint,
    successful-transactions: uint
  }
)

;; Public Functions
(define-public (create-waste-listing (material (string-ascii 50)) (quantity uint) (unit (string-ascii 20)) (quality uint) (price uint) (availability uint) (location (string-ascii 200)))
  (let
    (
      (listing-id (+ (var-get match-counter) u1))
    )
    (asserts! (> quantity u0) ERR_INVALID_MATCH)
    
    (map-set waste-listings listing-id
      {
        provider: tx-sender,
        material-type: material,
        quantity: quantity,
        unit: unit,
        quality-score: quality,
        price-per-unit: price,
        availability-date: availability,
        location: location,
        status: "available"
      }
    )
    
    (var-set match-counter listing-id)
    (ok listing-id)
  )
)

(define-public (create-resource-request (material (string-ascii 50)) (quantity uint) (max-price uint) (min-quality uint) (deadline uint) (processing (string-ascii 300)))
  (let
    (
      (request-id (+ (var-get match-counter) u1))
    )
    (asserts! (> quantity u0) ERR_INVALID_MATCH)
    
    (map-set resource-requests request-id
      {
        requester: tx-sender,
        material-needed: material,
        quantity-needed: quantity,
        max-price: max-price,
        quality-requirements: min-quality,
        deadline: deadline,
        processing-capability: processing,
        status: "active"
      }
    )
    
    (var-set match-counter request-id)
    (ok request-id)
  )
)

(define-public (propose-match (listing-id uint) (request-id uint))
  (let
    (
      (listing (unwrap! (map-get? waste-listings listing-id) ERR_NOT_FOUND))
      (request (unwrap! (map-get? resource-requests request-id) ERR_NOT_FOUND))
      (match-id (+ (var-get match-counter) u1))
      (score (calculate-match-score listing request))
    )
    (asserts! (is-eq (get material-type listing) (get material-needed request)) ERR_INVALID_MATCH)
    (asserts! (>= (get quality-score listing) (get quality-requirements request)) ERR_INVALID_MATCH)
    
    (map-set matches match-id
      {
        waste-listing-id: listing-id,
        request-id: request-id,
        match-score: score,
        match-date: block-height,
        transaction-amount: (* (get quantity listing) (get price-per-unit listing)),
        status: "proposed",
        environmental-benefit: (calculate-environmental-benefit listing-id request-id)
      }
    )
    
    (var-set match-counter match-id)
    (ok match-id)
  )
)

(define-public (accept-match (match-id uint))
  (let
    (
      (match-info (unwrap! (map-get? matches match-id) ERR_NOT_FOUND))
      (listing (unwrap! (map-get? waste-listings (get waste-listing-id match-info)) ERR_NOT_FOUND))
      (request (unwrap! (map-get? resource-requests (get request-id match-info)) ERR_NOT_FOUND))
    )
    (asserts! (or (is-eq tx-sender (get provider listing)) 
                  (is-eq tx-sender (get requester request))) ERR_UNAUTHORIZED)
    
    ;; Update match status
    (map-set matches match-id
      (merge match-info { status: "accepted" })
    )
    
    ;; Update listing and request status
    (map-set waste-listings (get waste-listing-id match-info)
      (merge listing { status: "matched" })
    )
    
    (map-set resource-requests (get request-id match-info)
      (merge request { status: "fulfilled" })
    )
    
    (var-set successful-matches (+ (var-get successful-matches) u1))
    (var-set total-transactions (+ (var-get total-transactions) (get transaction-amount match-info)))
    
    (ok true)
  )
)

(define-public (update-business-profile (business-type (string-ascii 50)) (capabilities (list 10 (string-ascii 50))) (preferred (list 10 (string-ascii 50))) (location (string-ascii 200)))
  (begin
    (map-set business-profiles tx-sender
      {
        business-type: business-type,
        processing-capabilities: capabilities,
        preferred-materials: preferred,
        location: location,
        reputation-score: u75,
        successful-transactions: u0
      }
    )
    
    (ok true)
  )
)

;; Private Functions
(define-private (calculate-match-score (listing {provider: principal, material-type: (string-ascii 50), quantity: uint, unit: (string-ascii 20), quality-score: uint, price-per-unit: uint, availability-date: uint, location: (string-ascii 200), status: (string-ascii 20)}) (request {requester: principal, material-needed: (string-ascii 50), quantity-needed: uint, max-price: uint, quality-requirements: uint, deadline: uint, processing-capability: (string-ascii 300), status: (string-ascii 20)}))
  (let
    (
      (quality-match (if (>= (get quality-score listing) (get quality-requirements request)) u30 u0))
      (price-match (if (<= (get price-per-unit listing) (get max-price request)) u25 u0))
      (quantity-match (if (>= (get quantity listing) (get quantity-needed request)) u25 u0))
      (timing-match (if (<= (get availability-date listing) (get deadline request)) u20 u0))
    )
    (+ quality-match price-match quantity-match timing-match)
  )
)

(define-private (calculate-environmental-benefit (listing-id uint) (request-id uint))
  ;; Simplified calculation - in practice would be more complex
  u100
)

;; Read-only Functions
(define-read-only (get-waste-listing (listing-id uint))
  (map-get? waste-listings listing-id)
)

(define-read-only (get-resource-request (request-id uint))
  (map-get? resource-requests request-id)
)

(define-read-only (get-match-info (match-id uint))
  (map-get? matches match-id)
)

(define-read-only (get-business-profile (business principal))
  (map-get? business-profiles business)
)

(define-read-only (get-matching-stats)
  {
    total-matches: (var-get match-counter),
    successful-matches: (var-get successful-matches),
    total-transaction-value: (var-get total-transactions)
  }
)
