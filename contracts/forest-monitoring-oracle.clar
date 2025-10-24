;; Forest Monitoring Oracle Contract
;; Verifies carbon sequestration in forests with satellite and sensor data

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-unauthorized (err u104))
(define-constant err-project-inactive (err u105))
(define-constant err-insufficient-credits (err u106))
(define-constant err-already-retired (err u107))
(define-constant err-invalid-data (err u108))
(define-constant err-verification-pending (err u109))

;; Data Variables
(define-data-var project-counter uint u0)
(define-data-var credit-counter uint u0)
(define-data-var oracle-address principal tx-sender)
(define-data-var verifier-address principal tx-sender)
(define-data-var total-carbon-sequestered uint u0)
(define-data-var total-credits-issued uint u0)
(define-data-var total-credits-retired uint u0)

;; Data Maps
(define-map forest-projects
  { project-id: uint }
  {
    owner: principal,
    project-name: (string-ascii 100),
    location: (string-ascii 100),
    forest-area-hectares: uint,
    is-active: bool,
    created-at: uint,
    last-verified: uint
  }
)

(define-map monitoring-data
  { project-id: uint, measurement-index: uint }
  {
    forest-coverage-hectares: uint,
    biomass-density-tons-per-hectare: uint,
    carbon-sequestered-tons: uint,
    measurement-date: uint,
    satellite-verified: bool,
    sensor-verified: bool,
    verified-by: principal
  }
)

(define-map measurement-count
  { project-id: uint }
  { count: uint }
)

(define-map carbon-credits
  { credit-id: uint }
  {
    project-id: uint,
    owner: principal,
    carbon-tons: uint,
    issued-at: uint,
    vintage-year: uint,
    is-retired: bool,
    retired-at: uint,
    retired-by: principal
  }
)

(define-map project-credits
  { project-id: uint, credit-index: uint }
  { credit-id: uint }
)

(define-map project-credit-count
  { project-id: uint }
  { count: uint }
)

(define-map owner-credits
  { owner: principal, index: uint }
  { credit-id: uint }
)

(define-map owner-credit-count
  { owner: principal }
  { count: uint }
)

(define-map project-totals
  { project-id: uint }
  {
    total-carbon-sequestered: uint,
    total-credits-issued: uint,
    total-credits-retired: uint,
    last-measurement-date: uint
  }
)

(define-map verification-requests
  { project-id: uint, request-id: uint }
  {
    requested-by: principal,
    requested-at: uint,
    status: (string-ascii 20),
    verified-at: uint
  }
)

(define-map verification-request-count
  { project-id: uint }
  { count: uint }
)

;; Private Functions
(define-private (calculate-carbon-sequestration (coverage uint) (biomass-density uint))
  ;; Carbon is approximately 47% of biomass
  (/ (* (* coverage biomass-density) u47) u100)
)

;; Read-Only Functions
(define-read-only (get-project (project-id uint))
  (map-get? forest-projects { project-id: project-id })
)

(define-read-only (get-monitoring-data (project-id uint) (measurement-index uint))
  (map-get? monitoring-data { project-id: project-id, measurement-index: measurement-index })
)

(define-read-only (get-measurement-count (project-id uint))
  (default-to { count: u0 } (map-get? measurement-count { project-id: project-id }))
)

(define-read-only (get-credit (credit-id uint))
  (map-get? carbon-credits { credit-id: credit-id })
)

(define-read-only (get-project-totals (project-id uint))
  (map-get? project-totals { project-id: project-id })
)

(define-read-only (get-project-credit-count (project-id uint))
  (default-to { count: u0 } (map-get? project-credit-count { project-id: project-id }))
)

(define-read-only (get-owner-credit-count (owner principal))
  (default-to { count: u0 } (map-get? owner-credit-count { owner: owner }))
)

(define-read-only (get-owner-credit-at-index (owner principal) (index uint))
  (map-get? owner-credits { owner: owner, index: index })
)

(define-read-only (get-verification-request (project-id uint) (request-id uint))
  (map-get? verification-requests { project-id: project-id, request-id: request-id })
)

(define-read-only (get-contract-stats)
  {
    total-projects: (var-get project-counter),
    total-carbon-sequestered: (var-get total-carbon-sequestered),
    total-credits-issued: (var-get total-credits-issued),
    total-credits-retired: (var-get total-credits-retired)
  }
)

;; Public Functions

;; Register a new forest project
(define-public (register-project 
    (project-name (string-ascii 100))
    (location (string-ascii 100))
    (forest-area-hectares uint))
  (let
    (
      (project-id (+ (var-get project-counter) u1))
      (owner tx-sender)
    )
    (asserts! (> forest-area-hectares u0) err-invalid-amount)
    
    (map-set forest-projects
      { project-id: project-id }
      {
        owner: owner,
        project-name: project-name,
        location: location,
        forest-area-hectares: forest-area-hectares,
        is-active: true,
        created-at: block-height,
        last-verified: u0
      }
    )
    
    (map-set project-totals
      { project-id: project-id }
      {
        total-carbon-sequestered: u0,
        total-credits-issued: u0,
        total-credits-retired: u0,
        last-measurement-date: u0
      }
    )
    
    (var-set project-counter project-id)
    (ok project-id)
  )
)

;; Submit monitoring data (Oracle only)
(define-public (submit-monitoring-data
    (project-id uint)
    (forest-coverage-hectares uint)
    (biomass-density-tons-per-hectare uint)
    (satellite-verified bool)
    (sensor-verified bool))
  (let
    (
      (caller tx-sender)
      (project (unwrap! (get-project project-id) err-not-found))
      (measurement-index (get count (get-measurement-count project-id)))
      (carbon-sequestered (calculate-carbon-sequestration forest-coverage-hectares biomass-density-tons-per-hectare))
      (totals (unwrap! (get-project-totals project-id) err-not-found))
    )
    (asserts! (is-eq caller (var-get oracle-address)) err-unauthorized)
    (asserts! (get is-active project) err-project-inactive)
    (asserts! (> forest-coverage-hectares u0) err-invalid-data)
    (asserts! (> biomass-density-tons-per-hectare u0) err-invalid-data)
    
    (map-set monitoring-data
      { project-id: project-id, measurement-index: measurement-index }
      {
        forest-coverage-hectares: forest-coverage-hectares,
        biomass-density-tons-per-hectare: biomass-density-tons-per-hectare,
        carbon-sequestered-tons: carbon-sequestered,
        measurement-date: block-height,
        satellite-verified: satellite-verified,
        sensor-verified: sensor-verified,
        verified-by: caller
      }
    )
    
    (map-set measurement-count
      { project-id: project-id }
      { count: (+ measurement-index u1) }
    )
    
    (map-set forest-projects
      { project-id: project-id }
      (merge project { last-verified: block-height })
    )
    
    (map-set project-totals
      { project-id: project-id }
      {
        total-carbon-sequestered: (+ (get total-carbon-sequestered totals) carbon-sequestered),
        total-credits-issued: (get total-credits-issued totals),
        total-credits-retired: (get total-credits-retired totals),
        last-measurement-date: block-height
      }
    )
    
    (var-set total-carbon-sequestered (+ (var-get total-carbon-sequestered) carbon-sequestered))
    (ok carbon-sequestered)
  )
)

;; Issue carbon credits based on verified data
(define-public (issue-carbon-credits
    (project-id uint)
    (carbon-tons uint)
    (vintage-year uint))
  (let
    (
      (caller tx-sender)
      (project (unwrap! (get-project project-id) err-not-found))
      (credit-id (+ (var-get credit-counter) u1))
      (project-owner (get owner project))
      (owner-count (get count (get-owner-credit-count project-owner)))
      (project-credit-index (get count (get-project-credit-count project-id)))
      (totals (unwrap! (get-project-totals project-id) err-not-found))
    )
    (asserts! (is-eq caller (var-get verifier-address)) err-unauthorized)
    (asserts! (get is-active project) err-project-inactive)
    (asserts! (> carbon-tons u0) err-invalid-amount)
    
    (map-set carbon-credits
      { credit-id: credit-id }
      {
        project-id: project-id,
        owner: project-owner,
        carbon-tons: carbon-tons,
        issued-at: block-height,
        vintage-year: vintage-year,
        is-retired: false,
        retired-at: u0,
        retired-by: contract-owner
      }
    )
    
    (map-set owner-credits
      { owner: project-owner, index: owner-count }
      { credit-id: credit-id }
    )
    (map-set owner-credit-count
      { owner: project-owner }
      { count: (+ owner-count u1) }
    )
    
    (map-set project-credits
      { project-id: project-id, credit-index: project-credit-index }
      { credit-id: credit-id }
    )
    (map-set project-credit-count
      { project-id: project-id }
      { count: (+ project-credit-index u1) }
    )
    
    (map-set project-totals
      { project-id: project-id }
      (merge totals { total-credits-issued: (+ (get total-credits-issued totals) carbon-tons) })
    )
    
    (var-set credit-counter credit-id)
    (var-set total-credits-issued (+ (var-get total-credits-issued) carbon-tons))
    (ok credit-id)
  )
)

;; Transfer carbon credit to another owner
(define-public (transfer-credit (credit-id uint) (new-owner principal))
  (let
    (
      (credit (unwrap! (get-credit credit-id) err-not-found))
      (current-owner (get owner credit))
      (new-owner-count (get count (get-owner-credit-count new-owner)))
    )
    (asserts! (is-eq tx-sender current-owner) err-unauthorized)
    (asserts! (not (get is-retired credit)) err-already-retired)
    
    (map-set carbon-credits
      { credit-id: credit-id }
      (merge credit { owner: new-owner })
    )
    
    (map-set owner-credits
      { owner: new-owner, index: new-owner-count }
      { credit-id: credit-id }
    )
    (map-set owner-credit-count
      { owner: new-owner }
      { count: (+ new-owner-count u1) }
    )
    
    (ok true)
  )
)

;; Retire carbon credit (permanent)
(define-public (retire-credit (credit-id uint))
  (let
    (
      (credit (unwrap! (get-credit credit-id) err-not-found))
      (owner (get owner credit))
      (project-id (get project-id credit))
      (carbon-tons (get carbon-tons credit))
      (totals (unwrap! (get-project-totals project-id) err-not-found))
    )
    (asserts! (is-eq tx-sender owner) err-unauthorized)
    (asserts! (not (get is-retired credit)) err-already-retired)
    
    (map-set carbon-credits
      { credit-id: credit-id }
      (merge credit { 
        is-retired: true, 
        retired-at: block-height,
        retired-by: owner
      })
    )
    
    (map-set project-totals
      { project-id: project-id }
      (merge totals { total-credits-retired: (+ (get total-credits-retired totals) carbon-tons) })
    )
    
    (var-set total-credits-retired (+ (var-get total-credits-retired) carbon-tons))
    (ok true)
  )
)

;; Request verification
(define-public (request-verification (project-id uint))
  (let
    (
      (project (unwrap! (get-project project-id) err-not-found))
      (requester tx-sender)
      (request-id (get count (default-to { count: u0 } (map-get? verification-request-count { project-id: project-id }))))
    )
    (asserts! (is-eq requester (get owner project)) err-unauthorized)
    (asserts! (get is-active project) err-project-inactive)
    
    (map-set verification-requests
      { project-id: project-id, request-id: request-id }
      {
        requested-by: requester,
        requested-at: block-height,
        status: "pending",
        verified-at: u0
      }
    )
    
    (map-set verification-request-count
      { project-id: project-id }
      { count: (+ request-id u1) }
    )
    
    (ok request-id)
  )
)

;; Admin Functions

(define-public (set-oracle-address (new-oracle principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set oracle-address new-oracle)
    (ok true)
  )
)

(define-public (set-verifier-address (new-verifier principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set verifier-address new-verifier)
    (ok true)
  )
)

(define-public (deactivate-project (project-id uint))
  (let
    (
      (project (unwrap! (get-project project-id) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set forest-projects
      { project-id: project-id }
      (merge project { is-active: false })
    )
    (ok true)
  )
)


;; title: forest-monitoring-oracle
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

