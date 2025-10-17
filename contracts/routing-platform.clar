;; Transportation Optimization Software Smart Contract
;; Manages routing platform with load planning, carrier selection, route optimization, and cost analysis

;; Data structures
(define-map loads
  { load-id: uint }
  {
    shipper: principal,
    origin: (string-ascii 100),
    destination: (string-ascii 100),
    weight: uint,
    volume: uint,
    commodity: (string-ascii 100),
    pickup-date: uint,
    delivery-date: uint,
    status: (string-ascii 20),
    created-at: uint
  }
)

(define-map carriers
  { carrier-id: uint }
  {
    carrier-name: (string-ascii 100),
    contact-info: (string-ascii 200),
    equipment-types: (string-ascii 200),
    service-areas: (string-ascii 300),
    rating: uint,
    capacity: uint,
    registered-at: uint,
    status: (string-ascii 20)
  }
)

(define-map routes
  { route-id: uint }
  {
    load-id: uint,
    carrier-id: uint,
    origin: (string-ascii 100),
    destination: (string-ascii 100),
    distance: uint,
    estimated-duration: uint,
    stops: (optional (string-ascii 500)),
    optimized: bool,
    created-at: uint
  }
)

(define-map cost-analyses
  { analysis-id: uint }
  {
    load-id: uint,
    carrier-id: uint,
    base-rate: uint,
    fuel-surcharge: uint,
    accessorial-charges: uint,
    total-cost: uint,
    cost-per-mile: uint,
    analysis-date: uint,
    analyst: principal
  }
)

(define-map assignments
  { assignment-id: uint }
  {
    load-id: uint,
    carrier-id: uint,
    route-id: uint,
    agreed-rate: uint,
    assignment-date: uint,
    expected-pickup: uint,
    expected-delivery: uint,
    status: (string-ascii 20)
  }
)

;; Data variables
(define-data-var next-load-id uint u1)
(define-data-var next-carrier-id uint u1)
(define-data-var next-route-id uint u1)
(define-data-var next-analysis-id uint u1)
(define-data-var next-assignment-id uint u1)
(define-data-var contract-owner principal tx-sender)

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-LOAD-NOT-FOUND (err u101))
(define-constant ERR-CARRIER-NOT-FOUND (err u102))
(define-constant ERR-ROUTE-NOT-FOUND (err u103))
(define-constant ERR-INVALID-PARAMETERS (err u104))
(define-constant ERR-ASSIGNMENT-NOT-FOUND (err u105))
(define-constant ERR-LOAD-ALREADY-ASSIGNED (err u106))

;; Read-only functions
(define-read-only (get-load (load-id uint))
  (map-get? loads { load-id: load-id })
)

(define-read-only (get-carrier (carrier-id uint))
  (map-get? carriers { carrier-id: carrier-id })
)

(define-read-only (get-route (route-id uint))
  (map-get? routes { route-id: route-id })
)

(define-read-only (get-cost-analysis (analysis-id uint))
  (map-get? cost-analyses { analysis-id: analysis-id })
)

(define-read-only (get-assignment (assignment-id uint))
  (map-get? assignments { assignment-id: assignment-id })
)

(define-read-only (get-contract-owner)
  (var-get contract-owner)
)

;; Public functions
(define-public (create-load (shipper principal) (origin (string-ascii 100)) (destination (string-ascii 100)) (weight uint) (volume uint) (commodity (string-ascii 100)) (pickup-date uint) (delivery-date uint))
  (let
    (
      (load-id (var-get next-load-id))
    )
    (asserts! (and (> weight u0) (> volume u0)) ERR-INVALID-PARAMETERS)
    (map-set loads
      { load-id: load-id }
      {
        shipper: shipper,
        origin: origin,
        destination: destination,
        weight: weight,
        volume: volume,
        commodity: commodity,
        pickup-date: pickup-date,
        delivery-date: delivery-date,
        status: "posted",
        created-at: stacks-block-height
      }
    )
    (var-set next-load-id (+ load-id u1))
    (ok load-id)
  )
)

(define-public (register-carrier (carrier-name (string-ascii 100)) (contact-info (string-ascii 200)) (equipment-types (string-ascii 200)) (service-areas (string-ascii 300)) (capacity uint))
  (let
    (
      (carrier-id (var-get next-carrier-id))
    )
    (asserts! (> capacity u0) ERR-INVALID-PARAMETERS)
    (map-set carriers
      { carrier-id: carrier-id }
      {
        carrier-name: carrier-name,
        contact-info: contact-info,
        equipment-types: equipment-types,
        service-areas: service-areas,
        rating: u0,
        capacity: capacity,
        registered-at: stacks-block-height,
        status: "active"
      }
    )
    (var-set next-carrier-id (+ carrier-id u1))
    (ok carrier-id)
  )
)

(define-public (optimize-route (load-id uint) (carrier-id uint) (distance uint) (estimated-duration uint) (stops (optional (string-ascii 500))))
  (let
    (
      (load-data (unwrap! (map-get? loads { load-id: load-id }) ERR-LOAD-NOT-FOUND))
      (carrier-data (unwrap! (map-get? carriers { carrier-id: carrier-id }) ERR-CARRIER-NOT-FOUND))
      (route-id (var-get next-route-id))
    )
    (asserts! (and (> distance u0) (> estimated-duration u0)) ERR-INVALID-PARAMETERS)
    (map-set routes
      { route-id: route-id }
      {
        load-id: load-id,
        carrier-id: carrier-id,
        origin: (get origin load-data),
        destination: (get destination load-data),
        distance: distance,
        estimated-duration: estimated-duration,
        stops: stops,
        optimized: true,
        created-at: stacks-block-height
      }
    )
    (var-set next-route-id (+ route-id u1))
    (ok route-id)
  )
)

(define-public (perform-cost-analysis (load-id uint) (carrier-id uint) (base-rate uint) (fuel-surcharge uint) (accessorial-charges uint))
  (let
    (
      (load-data (unwrap! (map-get? loads { load-id: load-id }) ERR-LOAD-NOT-FOUND))
      (carrier-data (unwrap! (map-get? carriers { carrier-id: carrier-id }) ERR-CARRIER-NOT-FOUND))
      (analysis-id (var-get next-analysis-id))
      (total-cost (+ (+ base-rate fuel-surcharge) accessorial-charges))
    )
    (asserts! (> base-rate u0) ERR-INVALID-PARAMETERS)
    (map-set cost-analyses
      { analysis-id: analysis-id }
      {
        load-id: load-id,
        carrier-id: carrier-id,
        base-rate: base-rate,
        fuel-surcharge: fuel-surcharge,
        accessorial-charges: accessorial-charges,
        total-cost: total-cost,
        cost-per-mile: (/ total-cost u100),
        analysis-date: stacks-block-height,
        analyst: tx-sender
      }
    )
    (var-set next-analysis-id (+ analysis-id u1))
    (ok analysis-id)
  )
)

(define-public (assign-load (load-id uint) (carrier-id uint) (route-id uint) (agreed-rate uint) (expected-pickup uint) (expected-delivery uint))
  (let
    (
      (load-data (unwrap! (map-get? loads { load-id: load-id }) ERR-LOAD-NOT-FOUND))
      (carrier-data (unwrap! (map-get? carriers { carrier-id: carrier-id }) ERR-CARRIER-NOT-FOUND))
      (route-data (unwrap! (map-get? routes { route-id: route-id }) ERR-ROUTE-NOT-FOUND))
      (assignment-id (var-get next-assignment-id))
    )
    (asserts! (is-eq (get status load-data) "posted") ERR-LOAD-ALREADY-ASSIGNED)
    (asserts! (> agreed-rate u0) ERR-INVALID-PARAMETERS)
    (map-set assignments
      { assignment-id: assignment-id }
      {
        load-id: load-id,
        carrier-id: carrier-id,
        route-id: route-id,
        agreed-rate: agreed-rate,
        assignment-date: stacks-block-height,
        expected-pickup: expected-pickup,
        expected-delivery: expected-delivery,
        status: "assigned"
      }
    )
    (map-set loads
      { load-id: load-id }
      (merge load-data { status: "assigned" })
    )
    (var-set next-assignment-id (+ assignment-id u1))
    (ok assignment-id)
  )
)

(define-public (update-assignment-status (assignment-id uint) (new-status (string-ascii 20)))
  (let
    (
      (assignment-data (unwrap! (map-get? assignments { assignment-id: assignment-id }) ERR-ASSIGNMENT-NOT-FOUND))
      (load-data (unwrap! (map-get? loads { load-id: (get load-id assignment-data) }) ERR-LOAD-NOT-FOUND))
    )
    (asserts! (or (is-eq tx-sender (get shipper load-data)) (is-eq tx-sender (var-get contract-owner))) ERR-NOT-AUTHORIZED)
    (map-set assignments
      { assignment-id: assignment-id }
      (merge assignment-data { status: new-status })
    )
    (map-set loads
      { load-id: (get load-id assignment-data) }
      (merge load-data { status: new-status })
    )
    (ok true)
  )
)

(define-public (rate-carrier (carrier-id uint) (rating uint))
  (let
    (
      (carrier-data (unwrap! (map-get? carriers { carrier-id: carrier-id }) ERR-CARRIER-NOT-FOUND))
    )
    (asserts! (<= rating u100) ERR-INVALID-PARAMETERS)
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (map-set carriers
      { carrier-id: carrier-id }
      (merge carrier-data { rating: rating })
    )
    (ok true)
  )
)

(define-public (update-carrier-status (carrier-id uint) (new-status (string-ascii 20)))
  (let
    (
      (carrier-data (unwrap! (map-get? carriers { carrier-id: carrier-id }) ERR-CARRIER-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (map-set carriers
      { carrier-id: carrier-id }
      (merge carrier-data { status: new-status })
    )
    (ok true)
  )
)


;; title: routing-platform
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

