;; Supplier Redundancy Coordinator Contract
;; Manages supply chain resilience through redundancy coordination

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-data (err u103))
(define-constant err-already-exists (err u104))
(define-constant err-insufficient-capacity (err u105))
(define-constant err-inactive (err u106))
(define-constant err-already-allocated (err u107))

;; Data Variables
(define-data-var supplier-counter uint u0)
(define-data-var component-counter uint u0)
(define-data-var redundancy-counter uint u0)
(define-data-var allocation-counter uint u0)
(define-data-var total-suppliers uint u0)
(define-data-var total-components uint u0)

;; Data Maps
(define-map suppliers
  { supplier-id: uint }
  {
    owner: principal,
    company-name: (string-ascii 100),
    certifications: (string-ascii 200),
    total-capacity: uint,
    available-capacity: uint,
    is-active: bool,
    reliability-score: uint,
    registered-at: uint
  }
)

(define-map components
  { component-id: uint }
  {
    manufacturer: principal,
    component-name: (string-ascii 100),
    specifications: (string-ascii 200),
    required-quantity: uint,
    primary-supplier: uint,
    is-critical: bool,
    created-at: uint
  }
)

(define-map supplier-capabilities
  { supplier-id: uint, capability-index: uint }
  {
    component-type: (string-ascii 100),
    production-capacity: uint,
    lead-time-days: uint,
    unit-cost: uint
  }
)

(define-map supplier-capability-count
  { supplier-id: uint }
  { count: uint }
)

(define-map redundancy-mappings
  { redundancy-id: uint }
  {
    component-id: uint,
    primary-supplier: uint,
    alternate-supplier: uint,
    backup-capacity: uint,
    activation-threshold: uint,
    is-active: bool,
    created-at: uint
  }
)

(define-map component-alternates
  { component-id: uint, alternate-index: uint }
  { redundancy-id: uint }
)

(define-map component-alternate-count
  { component-id: uint }
  { count: uint }
)

(define-map capacity-allocations
  { allocation-id: uint }
  {
    supplier-id: uint,
    component-id: uint,
    allocated-capacity: uint,
    allocated-to: principal,
    allocation-type: (string-ascii 20),
    allocated-at: uint,
    expires-at: uint,
    is-active: bool
  }
)

(define-map supplier-performance
  { supplier-id: uint }
  {
    total-deliveries: uint,
    on-time-deliveries: uint,
    total-disruptions: uint,
    average-quality-score: uint,
    last-updated: uint
  }
)

(define-map network-dependencies
  { manufacturer: principal, component-id: uint }
  {
    total-suppliers: uint,
    single-source-risk: bool,
    redundancy-score: uint
  }
)

;; Private Functions
(define-private (calculate-redundancy-score (supplier-count uint) (alternates uint))
  (if (is-eq supplier-count u0)
    u0
    (/ (* alternates u100) supplier-count)
  )
)

(define-private (is-single-source (alternates uint))
  (is-eq alternates u0)
)

;; Read-Only Functions
(define-read-only (get-supplier (supplier-id uint))
  (map-get? suppliers { supplier-id: supplier-id })
)

(define-read-only (get-component (component-id uint))
  (map-get? components { component-id: component-id })
)

(define-read-only (get-redundancy-mapping (redundancy-id uint))
  (map-get? redundancy-mappings { redundancy-id: redundancy-id })
)

(define-read-only (get-supplier-capability (supplier-id uint) (capability-index uint))
  (map-get? supplier-capabilities { supplier-id: supplier-id, capability-index: capability-index })
)

(define-read-only (get-supplier-capability-count (supplier-id uint))
  (default-to { count: u0 } (map-get? supplier-capability-count { supplier-id: supplier-id }))
)

(define-read-only (get-component-alternate-count (component-id uint))
  (default-to { count: u0 } (map-get? component-alternate-count { component-id: component-id }))
)

(define-read-only (get-allocation (allocation-id uint))
  (map-get? capacity-allocations { allocation-id: allocation-id })
)

(define-read-only (get-supplier-performance (supplier-id uint))
  (map-get? supplier-performance { supplier-id: supplier-id })
)

(define-read-only (get-network-dependency (manufacturer principal) (component-id uint))
  (map-get? network-dependencies { manufacturer: manufacturer, component-id: component-id })
)

(define-read-only (get-contract-stats)
  {
    total-suppliers: (var-get total-suppliers),
    total-components: (var-get total-components),
    redundancy-mappings: (var-get redundancy-counter),
    total-allocations: (var-get allocation-counter)
  }
)

;; Public Functions

;; Register as a supplier
(define-public (register-supplier
    (company-name (string-ascii 100))
    (certifications (string-ascii 200))
    (total-capacity uint))
  (let
    (
      (supplier-id (+ (var-get supplier-counter) u1))
      (owner tx-sender)
    )
    (asserts! (> total-capacity u0) err-invalid-data)
    
    (map-set suppliers
      { supplier-id: supplier-id }
      {
        owner: owner,
        company-name: company-name,
        certifications: certifications,
        total-capacity: total-capacity,
        available-capacity: total-capacity,
        is-active: true,
        reliability-score: u100,
        registered-at: block-height
      }
    )
    
    (map-set supplier-performance
      { supplier-id: supplier-id }
      {
        total-deliveries: u0,
        on-time-deliveries: u0,
        total-disruptions: u0,
        average-quality-score: u100,
        last-updated: block-height
      }
    )
    
    (var-set supplier-counter supplier-id)
    (var-set total-suppliers (+ (var-get total-suppliers) u1))
    (ok supplier-id)
  )
)

;; Add supplier capability
(define-public (add-capability
    (supplier-id uint)
    (component-type (string-ascii 100))
    (production-capacity uint)
    (lead-time-days uint)
    (unit-cost uint))
  (let
    (
      (supplier (unwrap! (get-supplier supplier-id) err-not-found))
      (capability-index (get count (get-supplier-capability-count supplier-id)))
    )
    (asserts! (is-eq tx-sender (get owner supplier)) err-unauthorized)
    (asserts! (get is-active supplier) err-inactive)
    
    (map-set supplier-capabilities
      { supplier-id: supplier-id, capability-index: capability-index }
      {
        component-type: component-type,
        production-capacity: production-capacity,
        lead-time-days: lead-time-days,
        unit-cost: unit-cost
      }
    )
    
    (map-set supplier-capability-count
      { supplier-id: supplier-id }
      { count: (+ capability-index u1) }
    )
    
    (ok capability-index)
  )
)

;; Register a component
(define-public (register-component
    (component-name (string-ascii 100))
    (specifications (string-ascii 200))
    (required-quantity uint)
    (primary-supplier uint)
    (is-critical bool))
  (let
    (
      (component-id (+ (var-get component-counter) u1))
      (manufacturer tx-sender)
    )
    (asserts! (> required-quantity u0) err-invalid-data)
    (asserts! (is-some (get-supplier primary-supplier)) err-not-found)
    
    (map-set components
      { component-id: component-id }
      {
        manufacturer: manufacturer,
        component-name: component-name,
        specifications: specifications,
        required-quantity: required-quantity,
        primary-supplier: primary-supplier,
        is-critical: is-critical,
        created-at: block-height
      }
    )
    
    (map-set network-dependencies
      { manufacturer: manufacturer, component-id: component-id }
      {
        total-suppliers: u1,
        single-source-risk: true,
        redundancy-score: u0
      }
    )
    
    (var-set component-counter component-id)
    (var-set total-components (+ (var-get total-components) u1))
    (ok component-id)
  )
)

;; Create redundancy mapping
(define-public (create-redundancy-mapping
    (component-id uint)
    (alternate-supplier uint)
    (backup-capacity uint)
    (activation-threshold uint))
  (let
    (
      (redundancy-id (+ (var-get redundancy-counter) u1))
      (component (unwrap! (get-component component-id) err-not-found))
      (manufacturer (get manufacturer component))
      (primary-supplier (get primary-supplier component))
      (alternate (unwrap! (get-supplier alternate-supplier) err-not-found))
      (alternate-index (get count (get-component-alternate-count component-id)))
      (dependencies (unwrap! (get-network-dependency manufacturer component-id) err-not-found))
    )
    (asserts! (is-eq tx-sender manufacturer) err-unauthorized)
    (asserts! (get is-active alternate) err-inactive)
    (asserts! (>= (get available-capacity alternate) backup-capacity) err-insufficient-capacity)
    
    (map-set redundancy-mappings
      { redundancy-id: redundancy-id }
      {
        component-id: component-id,
        primary-supplier: primary-supplier,
        alternate-supplier: alternate-supplier,
        backup-capacity: backup-capacity,
        activation-threshold: activation-threshold,
        is-active: true,
        created-at: block-height
      }
    )
    
    (map-set component-alternates
      { component-id: component-id, alternate-index: alternate-index }
      { redundancy-id: redundancy-id }
    )
    
    (map-set component-alternate-count
      { component-id: component-id }
      { count: (+ alternate-index u1) }
    )
    
    (let
      (
        (new-total-suppliers (+ (get total-suppliers dependencies) u1))
        (new-redundancy-score (calculate-redundancy-score new-total-suppliers (+ alternate-index u1)))
      )
      (map-set network-dependencies
        { manufacturer: manufacturer, component-id: component-id }
        {
          total-suppliers: new-total-suppliers,
          single-source-risk: false,
          redundancy-score: new-redundancy-score
        }
      )
    )
    
    (var-set redundancy-counter redundancy-id)
    (ok redundancy-id)
  )
)

;; Allocate surge capacity
(define-public (allocate-surge-capacity
    (supplier-id uint)
    (component-id uint)
    (capacity-amount uint)
    (duration-blocks uint))
  (let
    (
      (allocation-id (+ (var-get allocation-counter) u1))
      (supplier (unwrap! (get-supplier supplier-id) err-not-found))
      (component (unwrap! (get-component component-id) err-not-found))
      (requester tx-sender)
    )
    (asserts! (>= (get available-capacity supplier) capacity-amount) err-insufficient-capacity)
    (asserts! (get is-active supplier) err-inactive)
    
    (map-set capacity-allocations
      { allocation-id: allocation-id }
      {
        supplier-id: supplier-id,
        component-id: component-id,
        allocated-capacity: capacity-amount,
        allocated-to: requester,
        allocation-type: "surge",
        allocated-at: block-height,
        expires-at: (+ block-height duration-blocks),
        is-active: true
      }
    )
    
    (map-set suppliers
      { supplier-id: supplier-id }
      (merge supplier { available-capacity: (- (get available-capacity supplier) capacity-amount) })
    )
    
    (var-set allocation-counter allocation-id)
    (ok allocation-id)
  )
)

;; Update supplier performance
(define-public (update-performance
    (supplier-id uint)
    (delivered-on-time bool)
    (quality-score uint))
  (let
    (
      (supplier (unwrap! (get-supplier supplier-id) err-not-found))
      (performance (unwrap! (get-supplier-performance supplier-id) err-not-found))
      (total-deliveries (+ (get total-deliveries performance) u1))
      (on-time-deliveries (if delivered-on-time 
        (+ (get on-time-deliveries performance) u1)
        (get on-time-deliveries performance)))
      (new-avg-quality (/ (+ (* (get average-quality-score performance) (get total-deliveries performance)) quality-score) total-deliveries))
      (new-reliability (/ (* on-time-deliveries u100) total-deliveries))
    )
    (asserts! (is-eq tx-sender (get manufacturer (unwrap! (get-component u1) err-not-found))) err-unauthorized)
    
    (map-set supplier-performance
      { supplier-id: supplier-id }
      {
        total-deliveries: total-deliveries,
        on-time-deliveries: on-time-deliveries,
        total-disruptions: (get total-disruptions performance),
        average-quality-score: new-avg-quality,
        last-updated: block-height
      }
    )
    
    (map-set suppliers
      { supplier-id: supplier-id }
      (merge supplier { reliability-score: new-reliability })
    )
    
    (ok true)
  )
)

;; Deactivate supplier
(define-public (deactivate-supplier (supplier-id uint))
  (let
    (
      (supplier (unwrap! (get-supplier supplier-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get owner supplier)) err-unauthorized)
    
    (map-set suppliers
      { supplier-id: supplier-id }
      (merge supplier { is-active: false })
    )
    (ok true)
  )
)


;; title: supplier-redundancy-coordinator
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

