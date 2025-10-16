;; title: mining-operation-coordinator
;; version: 1.0.0
;; summary: Coordinate asteroid mining operations and resource extraction
;; description: Manage space logistics, optimize mining efficiency, track resource yields, and ensure sustainable space resource utilization

;; traits
;;

;; token definitions
;;

;; constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u300))
(define-constant ERR-MINING-SITE-NOT-FOUND (err u301))
(define-constant ERR-INVALID-PARAMETERS (err u302))
(define-constant ERR-OPERATION-NOT-FOUND (err u303))
(define-constant ERR-EQUIPMENT-NOT-FOUND (err u304))
(define-constant ERR-INSUFFICIENT-FUEL (err u305))
(define-constant ERR-SAFETY-VIOLATION (err u306))
(define-constant ERR-CLAIM-ALREADY-EXISTS (err u307))
(define-constant ERR-MISSION-FAILED (err u308))

;; Mining operation status constants
(define-constant STATUS-PLANNING u0)
(define-constant STATUS-DEPLOYING u1)
(define-constant STATUS-ACTIVE u2)
(define-constant STATUS-MAINTENANCE u3)
(define-constant STATUS-COMPLETED u4)
(define-constant STATUS-FAILED u5)
(define-constant STATUS-EMERGENCY u6)

;; Resource types
(define-constant RESOURCE-PLATINUM u0)
(define-constant RESOURCE-GOLD u1)
(define-constant RESOURCE-RARE-EARTH u2)
(define-constant RESOURCE-WATER u3)
(define-constant RESOURCE-HELIUM3 u4)
(define-constant RESOURCE-IRON u5)

;; Equipment types
(define-constant EQUIPMENT-MINING-ROBOT u0)
(define-constant EQUIPMENT-TRANSPORT-VESSEL u1)
(define-constant EQUIPMENT-PROCESSING-UNIT u2)
(define-constant EQUIPMENT-COMMUNICATION-RELAY u3)

;; data vars
(define-data-var total-mining-sites uint u0)
(define-data-var total-operations uint u0)
(define-data-var total-equipment uint u0)
(define-data-var total-resources-extracted uint u0)
(define-data-var global-safety-status bool true)
(define-data-var emergency-protocols-active bool false)

;; data maps
(define-map mining-sites
  { site-id: uint }
  {
    asteroid-name: (string-ascii 50),
    coordinates: (string-ascii 100),
    claim-owner: principal,
    estimated-resources: (list 10 { resource-type: uint, quantity: uint }),
    mining-difficulty: uint,
    distance-from-earth: uint,
    orbital-period: uint,
    surface-composition: (string-ascii 100),
    registration-block: uint,
    status: uint
  }
)

(define-map mining-operations
  { operation-id: uint }
  {
    site-id: uint,
    operator: principal,
    mission-name: (string-ascii 50),
    start-block: uint,
    planned-duration: uint,
    status: uint,
    equipment-deployed: (list 5 uint),
    fuel-consumed: uint,
    resources-extracted: (list 10 { resource-type: uint, quantity: uint }),
    efficiency-score: uint,
    safety-incidents: uint
  }
)

(define-map mining-equipment
  { equipment-id: uint }
  {
    equipment-type: uint,
    owner: principal,
    current-site: (optional uint),
    operational-status: uint,
    maintenance-due: uint,
    efficiency-rating: uint,
    fuel-capacity: uint,
    current-fuel: uint,
    deployment-cost: uint
  }
)

(define-map resource-yields
  { operation-id: uint, resource-type: uint }
  {
    quantity-extracted: uint,
    extraction-rate: uint,
    quality-grade: uint,
    processing-required: bool,
    estimated-value: uint,
    extraction-timestamp: uint
  }
)

(define-map space-logistics
  { logistics-id: uint }
  {
    operation-id: uint,
    trajectory-plan: (string-ascii 200),
    fuel-requirements: uint,
    cargo-capacity: uint,
    transport-duration: uint,
    launch-window: uint,
    arrival-time: uint,
    mission-status: uint
  }
)

(define-map safety-protocols
  { protocol-id: uint }
  {
    protocol-name: (string-ascii 50),
    applicable-operations: (list 5 uint),
    safety-requirements: (list 3 (string-ascii 100)),
    emergency-procedures: (list 3 (string-ascii 100)),
    compliance-score: uint,
    last-updated: uint
  }
)

(define-map operator-profiles
  { operator: principal }
  {
    company-name: (string-ascii 100),
    operations-conducted: uint,
    total-resources-extracted: uint,
    safety-rating: uint,
    efficiency-average: uint,
    equipment-owned: (list 10 uint),
    active-claims: (list 5 uint)
  }
)

;; public functions

;; Register a new mining site/asteroid claim
(define-public (register-mining-site 
    (asteroid-name (string-ascii 50))
    (coordinates (string-ascii 100))
    (estimated-resources (list 10 { resource-type: uint, quantity: uint }))
    (mining-difficulty uint)
    (distance-from-earth uint)
    (orbital-period uint)
    (surface-composition (string-ascii 100)))
  (let (
    (site-id (+ (var-get total-mining-sites) u1))
  )
    (asserts! (< mining-difficulty u10) ERR-INVALID-PARAMETERS)
    (asserts! (< distance-from-earth u1000000000) ERR-INVALID-PARAMETERS)
    
    (map-set mining-sites
      { site-id: site-id }
      {
        asteroid-name: asteroid-name,
        coordinates: coordinates,
        claim-owner: tx-sender,
        estimated-resources: estimated-resources,
        mining-difficulty: mining-difficulty,
        distance-from-earth: distance-from-earth,
        orbital-period: orbital-period,
        surface-composition: surface-composition,
        registration-block: stacks-block-height,
        status: STATUS-PLANNING
      }
    )
    
    ;; Update operator profile
    (update-operator-claims tx-sender site-id)
    (var-set total-mining-sites site-id)
    (ok site-id)
  )
)

;; Deploy mining equipment to a site
(define-public (deploy-equipment (equipment-id uint) (site-id uint) (fuel-allocation uint))
  (let (
    (equipment (unwrap! (map-get? mining-equipment { equipment-id: equipment-id }) ERR-EQUIPMENT-NOT-FOUND))
    (site (unwrap! (map-get? mining-sites { site-id: site-id }) ERR-MINING-SITE-NOT-FOUND))
  )
    (asserts! (is-eq (get owner equipment) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get claim-owner site) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (>= (get current-fuel equipment) fuel-allocation) ERR-INSUFFICIENT-FUEL)
    
    (map-set mining-equipment
      { equipment-id: equipment-id }
      (merge equipment {
        current-site: (some site-id),
        current-fuel: (- (get current-fuel equipment) fuel-allocation),
        operational-status: STATUS-DEPLOYING
      })
    )
    (ok true)
  )
)

;; Start mining operation
(define-public (start-mining-operation 
    (site-id uint)
    (mission-name (string-ascii 50))
    (planned-duration uint)
    (equipment-list (list 5 uint)))
  (let (
    (site (unwrap! (map-get? mining-sites { site-id: site-id }) ERR-MINING-SITE-NOT-FOUND))
    (operation-id (+ (var-get total-operations) u1))
  )
    (asserts! (is-eq (get claim-owner site) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (var-get global-safety-status) ERR-SAFETY-VIOLATION)
    (asserts! (not (var-get emergency-protocols-active)) ERR-SAFETY-VIOLATION)
    
    ;; Verify all equipment is owned by operator and deployed
    (asserts! (verify-equipment-ownership equipment-list tx-sender) ERR-UNAUTHORIZED)
    
    (map-set mining-operations
      { operation-id: operation-id }
      {
        site-id: site-id,
        operator: tx-sender,
        mission-name: mission-name,
        start-block: stacks-block-height,
        planned-duration: planned-duration,
        status: STATUS-ACTIVE,
        equipment-deployed: equipment-list,
        fuel-consumed: u0,
        resources-extracted: (list),
        efficiency-score: u0,
        safety-incidents: u0
      }
    )
    
    ;; Update site status
    (map-set mining-sites
      { site-id: site-id }
      (merge site { status: STATUS-ACTIVE })
    )
    
    (var-set total-operations operation-id)
    (ok operation-id)
  )
)

;; Record resource extraction
(define-public (record-resource-extraction 
    (operation-id uint)
    (resource-type uint)
    (quantity uint)
    (extraction-rate uint)
    (quality-grade uint))
  (let (
    (operation (unwrap! (map-get? mining-operations { operation-id: operation-id }) ERR-OPERATION-NOT-FOUND))
    (estimated-value (calculate-resource-value resource-type quantity quality-grade))
  )
    (asserts! (is-eq (get operator operation) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status operation) STATUS-ACTIVE) ERR-INVALID-PARAMETERS)
    (asserts! (<= resource-type RESOURCE-IRON) ERR-INVALID-PARAMETERS)
    
    (map-set resource-yields
      { operation-id: operation-id, resource-type: resource-type }
      {
        quantity-extracted: quantity,
        extraction-rate: extraction-rate,
        quality-grade: quality-grade,
        processing-required: (> quality-grade u7),
        estimated-value: estimated-value,
        extraction-timestamp: stacks-block-height
      }
    )
    
    ;; Update total resources extracted
    (var-set total-resources-extracted (+ (var-get total-resources-extracted) quantity))
    
    ;; Update operation efficiency
    (update-operation-efficiency operation-id extraction-rate)
    (ok true)
  )
)

;; Plan space logistics for operation
(define-public (plan-space-logistics 
    (operation-id uint)
    (trajectory-plan (string-ascii 200))
    (fuel-requirements uint)
    (cargo-capacity uint)
    (transport-duration uint))
  (let (
    (operation (unwrap! (map-get? mining-operations { operation-id: operation-id }) ERR-OPERATION-NOT-FOUND))
    (logistics-id (+ (var-get total-operations) u1))
  )
    (asserts! (is-eq (get operator operation) tx-sender) ERR-UNAUTHORIZED)
    
    (map-set space-logistics
      { logistics-id: logistics-id }
      {
        operation-id: operation-id,
        trajectory-plan: trajectory-plan,
        fuel-requirements: fuel-requirements,
        cargo-capacity: cargo-capacity,
        transport-duration: transport-duration,
        launch-window: (+ stacks-block-height u100), ;; 100 blocks from now
        arrival-time: (+ stacks-block-height transport-duration),
        mission-status: STATUS-PLANNING
      }
    )
    (ok logistics-id)
  )
)

;; Register mining equipment
(define-public (register-equipment 
    (equipment-type uint)
    (efficiency-rating uint)
    (fuel-capacity uint)
    (deployment-cost uint))
  (let (
    (equipment-id (+ (var-get total-equipment) u1))
  )
    (asserts! (<= equipment-type EQUIPMENT-COMMUNICATION-RELAY) ERR-INVALID-PARAMETERS)
    (asserts! (<= efficiency-rating u100) ERR-INVALID-PARAMETERS)
    
    (map-set mining-equipment
      { equipment-id: equipment-id }
      {
        equipment-type: equipment-type,
        owner: tx-sender,
        current-site: none,
        operational-status: STATUS-PLANNING,
        maintenance-due: (+ stacks-block-height u1000),
        efficiency-rating: efficiency-rating,
        fuel-capacity: fuel-capacity,
        current-fuel: fuel-capacity,
        deployment-cost: deployment-cost
      }
    )
    
    (var-set total-equipment equipment-id)
    (update-operator-equipment tx-sender equipment-id)
    (ok equipment-id)
  )
)

;; Emergency shutdown of operations
(define-public (emergency-shutdown (operation-id uint))
  (let (
    (operation (unwrap! (map-get? mining-operations { operation-id: operation-id }) ERR-OPERATION-NOT-FOUND))
  )
    (asserts! (is-eq (get operator operation) tx-sender) ERR-UNAUTHORIZED)
    
    (map-set mining-operations
      { operation-id: operation-id }
      (merge operation {
        status: STATUS-EMERGENCY,
        safety-incidents: (+ (get safety-incidents operation) u1)
      })
    )
    
    (var-set emergency-protocols-active true)
    (var-set global-safety-status false)
    (ok true)
  )
)

;; Complete mining operation
(define-public (complete-operation (operation-id uint))
  (let (
    (operation (unwrap! (map-get? mining-operations { operation-id: operation-id }) ERR-OPERATION-NOT-FOUND))
  )
    (asserts! (is-eq (get operator operation) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status operation) STATUS-ACTIVE) ERR-INVALID-PARAMETERS)
    
    (map-set mining-operations
      { operation-id: operation-id }
      (merge operation { status: STATUS-COMPLETED })
    )
    
    ;; Update operator profile
    (update-operator-stats tx-sender operation-id)
    (ok true)
  )
)

;; read only functions

;; Get mining site information
(define-read-only (get-mining-site (site-id uint))
  (map-get? mining-sites { site-id: site-id })
)

;; Get mining operation details
(define-read-only (get-mining-operation (operation-id uint))
  (map-get? mining-operations { operation-id: operation-id })
)

;; Get equipment details
(define-read-only (get-equipment-info (equipment-id uint))
  (map-get? mining-equipment { equipment-id: equipment-id })
)

;; Get resource yield data
(define-read-only (get-resource-yield (operation-id uint) (resource-type uint))
  (map-get? resource-yields { operation-id: operation-id, resource-type: resource-type })
)

;; Get operator profile
(define-read-only (get-operator-profile (operator principal))
  (map-get? operator-profiles { operator: operator })
)

;; Get space logistics plan
(define-read-only (get-logistics-plan (logistics-id uint))
  (map-get? space-logistics { logistics-id: logistics-id })
)

;; Get global mining statistics
(define-read-only (get-global-stats)
  (ok {
    total-mining-sites: (var-get total-mining-sites),
    total-operations: (var-get total-operations),
    total-equipment: (var-get total-equipment),
    total-resources-extracted: (var-get total-resources-extracted),
    global-safety-status: (var-get global-safety-status),
    emergency-protocols-active: (var-get emergency-protocols-active)
  })
)

;; Calculate mining efficiency for a site
(define-read-only (calculate-mining-efficiency (site-id uint) (operation-id uint))
  (match (map-get? mining-sites { site-id: site-id })
    site
      (match (map-get? mining-operations { operation-id: operation-id })
        operation
          (let (
            (difficulty (get mining-difficulty site))
            (distance (get distance-from-earth site))
            (efficiency-base (- u100 (* difficulty u5)))
            (distance-penalty (/ distance u10000000))
          )
            (ok (- efficiency-base distance-penalty))
          )
        ERR-OPERATION-NOT-FOUND
      )
    ERR-MINING-SITE-NOT-FOUND
  )
)

;; private functions

;; Calculate resource value based on type, quantity, and quality
(define-private (calculate-resource-value (resource-type uint) (quantity uint) (quality-grade uint))
  (let (
    (base-value (if (is-eq resource-type RESOURCE-PLATINUM)
      u1000000  ;; $1M per unit platinum
      (if (is-eq resource-type RESOURCE-GOLD)
        u500000   ;; $500k per unit gold
        (if (is-eq resource-type RESOURCE-HELIUM3)
          u2000000  ;; $2M per unit Helium-3
          u100000   ;; $100k per unit other resources
        )
      )
    ))
    (quality-multiplier (+ u50 (* quality-grade u10)))
  )
    (/ (* base-value quantity quality-multiplier) u100)
  )
)

;; Verify equipment ownership
(define-private (verify-equipment-ownership (equipment-list (list 5 uint)) (operator principal))
  (fold check-equipment-owner equipment-list true)
)

;; Helper function for equipment ownership check
(define-private (check-equipment-owner (equipment-id uint) (acc bool))
  (match (map-get? mining-equipment { equipment-id: equipment-id })
    equipment (and acc (is-eq (get owner equipment) tx-sender))
    false
  )
)

;; Update operation efficiency
(define-private (update-operation-efficiency (operation-id uint) (extraction-rate uint))
  (match (map-get? mining-operations { operation-id: operation-id })
    operation
      (map-set mining-operations
        { operation-id: operation-id }
        (merge operation { efficiency-score: extraction-rate })
      )
    false
  )
)

;; Update operator claims
(define-private (update-operator-claims (operator principal) (site-id uint))
  (match (map-get? operator-profiles { operator: operator })
    profile
      (map-set operator-profiles
        { operator: operator }
        (merge profile { 
          active-claims: (unwrap! (as-max-len? (append (get active-claims profile) site-id) u5) false)
        })
      )
    ;; Create new profile if doesn't exist
    (map-set operator-profiles
      { operator: operator }
      {
        company-name: "",
        operations-conducted: u0,
        total-resources-extracted: u0,
        safety-rating: u100,
        efficiency-average: u0,
        equipment-owned: (list),
        active-claims: (list site-id)
      }
    )
  )
)

;; Update operator equipment list
(define-private (update-operator-equipment (operator principal) (equipment-id uint))
  (match (map-get? operator-profiles { operator: operator })
    profile
      (map-set operator-profiles
        { operator: operator }
        (merge profile { 
          equipment-owned: (unwrap! (as-max-len? (append (get equipment-owned profile) equipment-id) u10) false)
        })
      )
    ;; Create new profile if doesn't exist
    (map-set operator-profiles
      { operator: operator }
      {
        company-name: "",
        operations-conducted: u0,
        total-resources-extracted: u0,
        safety-rating: u100,
        efficiency-average: u0,
        equipment-owned: (list equipment-id),
        active-claims: (list)
      }
    )
  )
)

;; Update operator statistics after operation completion
(define-private (update-operator-stats (operator principal) (operation-id uint))
  (match (map-get? operator-profiles { operator: operator })
    profile
      (map-set operator-profiles
        { operator: operator }
        (merge profile { 
          operations-conducted: (+ (get operations-conducted profile) u1)
        })
      )
    false
  )
)

