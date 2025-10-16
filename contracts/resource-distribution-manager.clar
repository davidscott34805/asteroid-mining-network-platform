;; title: resource-distribution-manager
;; version: 1.0.0
;; summary: Manage asteroid resource distribution to Earth markets
;; description: Calculate fair pricing, coordinate space transportation, track market impact, and optimize space resource economics

;; traits
;;

;; token definitions
;;

;; constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u400))
(define-constant ERR-SHIPMENT-NOT-FOUND (err u401))
(define-constant ERR-INVALID-PARAMETERS (err u402))
(define-constant ERR-MARKET-NOT-FOUND (err u403))
(define-constant ERR-INSUFFICIENT-INVENTORY (err u404))
(define-constant ERR-TRANSPORT-FAILED (err u405))
(define-constant ERR-PRICING-ERROR (err u406))
(define-constant ERR-QUALITY-VERIFICATION-FAILED (err u407))

;; Shipment status constants
(define-constant SHIPMENT-PREPARING u0)
(define-constant SHIPMENT-IN-TRANSIT u1)
(define-constant SHIPMENT-ARRIVED u2)
(define-constant SHIPMENT-PROCESSED u3)
(define-constant SHIPMENT-DELIVERED u4)
(define-constant SHIPMENT-FAILED u5)

;; Market regions
(define-constant MARKET-NORTH-AMERICA u0)
(define-constant MARKET-EUROPE u1)
(define-constant MARKET-ASIA-PACIFIC u2)
(define-constant MARKET-LATIN-AMERICA u3)
(define-constant MARKET-AFRICA u4)

;; Quality certifications
(define-constant QUALITY-PREMIUM u0)
(define-constant QUALITY-STANDARD u1)
(define-constant QUALITY-INDUSTRIAL u2)

;; data vars
(define-data-var total-shipments uint u0)
(define-data-var total-markets uint u0)
(define-data-var global-resource-inventory uint u0)
(define-data-var market-disruption-index uint u0)
(define-data-var transport-efficiency-rating uint u100)

;; data maps
(define-map resource-inventory
  { resource-type: uint }
  {
    total-quantity: uint,
    available-quantity: uint,
    reserved-quantity: uint,
    quality-distribution: (list 3 uint),
    current-market-price: uint,
    price-trend: int,
    last-updated: uint
  }
)

(define-map resource-shipments
  { shipment-id: uint }
  {
    resource-type: uint,
    quantity: uint,
    source-operation: uint,
    destination-market: uint,
    shipper: principal,
    transport-cost: uint,
    insurance-value: uint,
    departure-time: uint,
    estimated-arrival: uint,
    actual-arrival: (optional uint),
    status: uint,
    quality-certificate: (optional uint)
  }
)

(define-map earth-markets
  { market-id: uint }
  {
    region: uint,
    market-name: (string-ascii 50),
    demand-levels: (list 6 uint),
    price-multipliers: (list 6 uint),
    processing-capacity: uint,
    current-inventory: (list 6 uint),
    market-coordinator: principal,
    regulatory-status: bool
  }
)

(define-map transportation-routes
  { route-id: uint }
  {
    origin: (string-ascii 100),
    destination: uint,
    distance: uint,
    travel-time: uint,
    fuel-cost-per-unit: uint,
    cargo-capacity: uint,
    reliability-rating: uint,
    active: bool
  }
)

(define-map pricing-models
  { resource-type: uint, market-region: uint }
  {
    base-price: uint,
    demand-multiplier: uint,
    scarcity-bonus: uint,
    quality-premium: uint,
    transport-surcharge: uint,
    market-impact-discount: uint,
    last-price-update: uint
  }
)

(define-map quality-certifications
  { cert-id: uint }
  {
    shipment-id: uint,
    resource-type: uint,
    quality-grade: uint,
    purity-level: uint,
    certification-authority: principal,
    certification-date: uint,
    expiry-date: uint,
    verification-status: bool
  }
)

(define-map market-impact-analysis
  { analysis-id: uint }
  {
    resource-type: uint,
    market-region: uint,
    supply-increase: uint,
    price-impact: int,
    demand-shift: int,
    economic-disruption-score: uint,
    analysis-date: uint,
    recommendations: (list 3 (string-ascii 100))
  }
)

;; public functions

;; Register Earth market for resource distribution
(define-public (register-earth-market 
    (region uint)
    (market-name (string-ascii 50))
    (demand-levels (list 6 uint))
    (price-multipliers (list 6 uint))
    (processing-capacity uint))
  (let (
    (market-id (+ (var-get total-markets) u1))
  )
    (asserts! (<= region MARKET-AFRICA) ERR-INVALID-PARAMETERS)
    (asserts! (> processing-capacity u0) ERR-INVALID-PARAMETERS)
    
    (map-set earth-markets
      { market-id: market-id }
      {
        region: region,
        market-name: market-name,
        demand-levels: demand-levels,
        price-multipliers: price-multipliers,
        processing-capacity: processing-capacity,
        current-inventory: (list u0 u0 u0 u0 u0 u0),
        market-coordinator: tx-sender,
        regulatory-status: true
      }
    )
    
    (var-set total-markets market-id)
    (ok market-id)
  )
)

;; Create resource shipment to Earth
(define-public (create-resource-shipment 
    (resource-type uint)
    (quantity uint)
    (source-operation uint)
    (destination-market uint)
    (transport-cost uint)
    (insurance-value uint)
    (estimated-transit-time uint))
  (let (
    (shipment-id (+ (var-get total-shipments) u1))
    (inventory (unwrap! (map-get? resource-inventory { resource-type: resource-type }) ERR-INSUFFICIENT-INVENTORY))
    (market (unwrap! (map-get? earth-markets { market-id: destination-market }) ERR-MARKET-NOT-FOUND))
  )
    (asserts! (<= quantity (get available-quantity inventory)) ERR-INSUFFICIENT-INVENTORY)
    
    (map-set resource-shipments
      { shipment-id: shipment-id }
      {
        resource-type: resource-type,
        quantity: quantity,
        source-operation: source-operation,
        destination-market: destination-market,
        shipper: tx-sender,
        transport-cost: transport-cost,
        insurance-value: insurance-value,
        departure-time: stacks-block-height,
        estimated-arrival: (+ stacks-block-height estimated-transit-time),
        actual-arrival: none,
        status: SHIPMENT-IN-TRANSIT,
        quality-certificate: none
      }
    )
    
    ;; Update inventory
    (map-set resource-inventory
      { resource-type: resource-type }
      (merge inventory {
        available-quantity: (- (get available-quantity inventory) quantity),
        reserved-quantity: (+ (get reserved-quantity inventory) quantity)
      })
    )
    
    (var-set total-shipments shipment-id)
    (ok shipment-id)
  )
)

;; Update shipment status upon arrival
(define-public (update-shipment-arrival (shipment-id uint))
  (let (
    (shipment (unwrap! (map-get? resource-shipments { shipment-id: shipment-id }) ERR-SHIPMENT-NOT-FOUND))
  )
    (asserts! (is-eq (get shipper shipment) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status shipment) SHIPMENT-IN-TRANSIT) ERR-INVALID-PARAMETERS)
    
    (map-set resource-shipments
      { shipment-id: shipment-id }
      (merge shipment {
        status: SHIPMENT-ARRIVED,
        actual-arrival: (some stacks-block-height)
      })
    )
    
    ;; Update market inventory
    (update-market-inventory (get destination-market shipment) (get resource-type shipment) (get quantity shipment))
    (ok true)
  )
)

;; Calculate dynamic pricing based on market conditions
(define-public (calculate-market-price (resource-type uint) (market-region uint) (quantity uint))
  (let (
    (pricing (unwrap! (map-get? pricing-models { resource-type: resource-type, market-region: market-region }) ERR-PRICING-ERROR))
    (inventory (unwrap! (map-get? resource-inventory { resource-type: resource-type }) ERR-INSUFFICIENT-INVENTORY))
    (base-price (get base-price pricing))
    (demand-factor (get demand-multiplier pricing))
    (scarcity-factor (calculate-scarcity-multiplier resource-type))
    (quantity-discount (calculate-volume-discount quantity))
  )
    (let (
      (adjusted-price (* base-price (+ u100 demand-factor scarcity-factor)))
      (final-price (/ (* adjusted-price (- u100 quantity-discount)) u100))
    )
      (ok final-price)
    )
  )
)

;; Issue quality certification for shipment
(define-public (issue-quality-certification 
    (shipment-id uint)
    (quality-grade uint)
    (purity-level uint)
    (expiry-blocks uint))
  (let (
    (shipment (unwrap! (map-get? resource-shipments { shipment-id: shipment-id }) ERR-SHIPMENT-NOT-FOUND))
    (cert-id (+ (var-get total-shipments) u1))
  )
    (asserts! (is-eq (get status shipment) SHIPMENT-ARRIVED) ERR-INVALID-PARAMETERS)
    (asserts! (<= quality-grade QUALITY-INDUSTRIAL) ERR-INVALID-PARAMETERS)
    (asserts! (<= purity-level u100) ERR-INVALID-PARAMETERS)
    
    (map-set quality-certifications
      { cert-id: cert-id }
      {
        shipment-id: shipment-id,
        resource-type: (get resource-type shipment),
        quality-grade: quality-grade,
        purity-level: purity-level,
        certification-authority: tx-sender,
        certification-date: stacks-block-height,
        expiry-date: (+ stacks-block-height expiry-blocks),
        verification-status: true
      }
    )
    
    ;; Update shipment with certification
    (map-set resource-shipments
      { shipment-id: shipment-id }
      (merge shipment {
        status: SHIPMENT-PROCESSED,
        quality-certificate: (some cert-id)
      })
    )
    (ok cert-id)
  )
)

;; Analyze market impact of resource influx
(define-public (analyze-market-impact 
    (resource-type uint)
    (market-region uint)
    (projected-supply uint))
  (let (
    (analysis-id (+ (var-get total-markets) u1))
    (current-supply (get-market-supply resource-type market-region))
    (supply-increase-percent (/ (* projected-supply u100) current-supply))
    (price-impact (calculate-price-impact supply-increase-percent))
    (disruption-score (calculate-disruption-score supply-increase-percent price-impact))
  )
    (map-set market-impact-analysis
      { analysis-id: analysis-id }
      {
        resource-type: resource-type,
        market-region: market-region,
        supply-increase: projected-supply,
        price-impact: price-impact,
        demand-shift: (/ price-impact 2),
        economic-disruption-score: disruption-score,
        analysis-date: stacks-block-height,
        recommendations: (generate-market-recommendations disruption-score)
      }
    )
    
    ;; Update global market disruption index
    (var-set market-disruption-index (+ (var-get market-disruption-index) disruption-score))
    (ok analysis-id)
  )
)

;; read only functions

;; Get shipment information
(define-read-only (get-shipment-info (shipment-id uint))
  (map-get? resource-shipments { shipment-id: shipment-id })
)

;; Get market information
(define-read-only (get-market-info (market-id uint))
  (map-get? earth-markets { market-id: market-id })
)

;; Get resource inventory status
(define-read-only (get-resource-inventory (resource-type uint))
  (map-get? resource-inventory { resource-type: resource-type })
)

;; Get quality certification
(define-read-only (get-quality-certification (cert-id uint))
  (map-get? quality-certifications { cert-id: cert-id })
)

;; Get pricing model for resource and market
(define-read-only (get-pricing-model (resource-type uint) (market-region uint))
  (map-get? pricing-models { resource-type: resource-type, market-region: market-region })
)

;; Get market impact analysis
(define-read-only (get-market-analysis (analysis-id uint))
  (map-get? market-impact-analysis { analysis-id: analysis-id })
)

;; Get global distribution statistics
(define-read-only (get-global-distribution-stats)
  (ok {
    total-shipments: (var-get total-shipments),
    total-markets: (var-get total-markets),
    global-inventory: (var-get global-resource-inventory),
    market-disruption-index: (var-get market-disruption-index),
    transport-efficiency: (var-get transport-efficiency-rating)
  })
)

;; private functions

;; Calculate scarcity multiplier based on available inventory
(define-private (calculate-scarcity-multiplier (resource-type uint))
  (match (map-get? resource-inventory { resource-type: resource-type })
    inventory
      (let (
        (availability-ratio (/ (get available-quantity inventory) (get total-quantity inventory)))
      )
        (if (< availability-ratio u20)
          u50  ;; High scarcity bonus
          (if (< availability-ratio u50)
            u25  ;; Medium scarcity bonus
            u0   ;; No scarcity bonus
          )
        )
      )
    u0
  )
)

;; Calculate volume discount based on quantity
(define-private (calculate-volume-discount (quantity uint))
  (if (> quantity u1000)
    u15  ;; 15% discount for large orders
    (if (> quantity u100)
      u10  ;; 10% discount for medium orders
      u5   ;; 5% discount for small orders
    )
  )
)

;; Get current market supply for resource type and region
(define-private (get-market-supply (resource-type uint) (market-region uint))
  ;; Simplified calculation - in reality would aggregate from multiple sources
  (match (map-get? resource-inventory { resource-type: resource-type })
    inventory (get total-quantity inventory)
    u1  ;; Default minimal supply
  )
)

;; Calculate price impact from supply increase
(define-private (calculate-price-impact (supply-increase-percent uint))
  ;; Negative impact (price decrease) from increased supply
  (if (> supply-increase-percent u50)
    -50  ;; Major price decrease
    (if (> supply-increase-percent u20)
      -25  ;; Moderate price decrease
      -10  ;; Minor price decrease
    )
  )
)

;; Calculate economic disruption score
(define-private (calculate-disruption-score (supply-increase uint) (price-impact int))
  (let (
    (supply-factor (/ supply-increase u10))
    (price-factor (if (< price-impact 0) (to-uint (- 0 price-impact)) u0))
  )
    (+ supply-factor price-factor)
  )
)

;; Generate market recommendations based on disruption score
(define-private (generate-market-recommendations (disruption-score uint))
  (if (> disruption-score u50)
    (list "Gradual market introduction recommended" "Monitor price stability" "Coordinate with industry stakeholders")
    (if (> disruption-score u25)
      (list "Moderate supply increase acceptable" "Track market response" "Adjust pricing strategy")
      (list "Normal market entry" "Standard monitoring" "Competitive pricing")
    )
  )
)

;; Update market inventory when shipment arrives
(define-private (update-market-inventory (market-id uint) (resource-type uint) (quantity uint))
  (match (map-get? earth-markets { market-id: market-id })
    market
      (let (
        (current-inventory (get current-inventory market))
        ;; Simplified update - would normally update specific resource index
        (updated-inventory current-inventory)
      )
        (map-set earth-markets
          { market-id: market-id }
          (merge market { current-inventory: updated-inventory })
        )
      )
    false
  )
)

