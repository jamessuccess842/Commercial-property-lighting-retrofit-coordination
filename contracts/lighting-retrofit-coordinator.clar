;; Lighting Retrofit Coordination System
;; Manages LED upgrades, tracks energy savings, processes utility rebates

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-status (err u103))
(define-constant err-invalid-input (err u104))
(define-constant err-already-exists (err u105))

;; Project status codes
(define-constant status-proposed u1)
(define-constant status-approved u2)
(define-constant status-in-progress u3)
(define-constant status-completed u4)
(define-constant status-verified u5)

;; Rebate status codes
(define-constant rebate-pending u1)
(define-constant rebate-submitted u2)
(define-constant rebate-approved u3)
(define-constant rebate-paid u4)
(define-constant rebate-denied u5)

;; Data Variables
(define-data-var property-nonce uint u0)
(define-data-var project-nonce uint u0)
(define-data-var rebate-nonce uint u0)
(define-data-var administrator principal contract-owner)

;; Data Maps

;; Commercial property registry
(define-map properties
  { property-id: uint }
  {
    property-name: (string-utf8 200),
    property-address: (string-utf8 300),
    square-footage: uint,
    owner: principal,
    baseline-kwh-annual: uint,
    baseline-watts-per-sqft: uint,
    current-kwh-annual: uint,
    current-watts-per-sqft: uint,
    total-projects: uint,
    total-savings-kwh: uint,
    total-rebates-received: uint,
    registered-at: uint
  }
)

;; Retrofit project records
(define-map projects
  { project-id: uint }
  {
    property-id: uint,
    project-name: (string-utf8 200),
    contractor: principal,
    estimated-cost: uint,
    actual-cost: uint,
    fixtures-replaced: uint,
    estimated-kwh-savings: uint,
    actual-kwh-savings: uint,
    estimated-cost-savings-annual: uint,
    actual-cost-savings-annual: uint,
    start-date: uint,
    completion-date: (optional uint),
    status: uint,
    created-by: principal,
    created-at: uint
  }
)

;; Utility rebate applications
(define-map rebates
  { rebate-id: uint }
  {
    project-id: uint,
    property-id: uint,
    utility-program: (string-ascii 100),
    rebate-amount-requested: uint,
    rebate-amount-approved: uint,
    rebate-amount-paid: uint,
    application-date: uint,
    approval-date: (optional uint),
    payment-date: (optional uint),
    status: uint,
    submitted-by: principal,
    notes: (string-utf8 500)
  }
)

;; Energy assessments
(define-map assessments
  { property-id: uint, assessment-date: uint }
  {
    assessor: principal,
    total-fixtures: uint,
    existing-wattage-total: uint,
    recommended-wattage-total: uint,
    estimated-annual-savings-kwh: uint,
    estimated-annual-savings-dollars: uint,
    estimated-installation-cost: uint,
    simple-payback-months: uint,
    recommendations: (string-utf8 1000),
    created-at: uint
  }
)

;; Authorized stakeholders (contractors, assessors, etc.)
(define-map authorized-parties
  { party: principal }
  {
    party-name: (string-utf8 100),
    party-type: (string-ascii 50),
    authorized-by: principal,
    authorized-at: uint,
    active: bool
  }
)

;; Read-only functions

(define-read-only (get-property (property-id uint))
  (map-get? properties { property-id: property-id })
)

(define-read-only (get-project (project-id uint))
  (map-get? projects { project-id: project-id })
)

(define-read-only (get-rebate (rebate-id uint))
  (map-get? rebates { rebate-id: rebate-id })
)

(define-read-only (get-assessment (property-id uint) (assessment-date uint))
  (map-get? assessments { property-id: property-id, assessment-date: assessment-date })
)

(define-read-only (get-authorized-party (party principal))
  (map-get? authorized-parties { party: party })
)

(define-read-only (is-authorized (party principal))
  (match (map-get? authorized-parties { party: party })
    auth (get active auth)
    false
  )
)

(define-read-only (get-property-savings (property-id uint))
  (match (map-get? properties { property-id: property-id })
    prop
      (let (
        (baseline (get baseline-kwh-annual prop))
        (current (get current-kwh-annual prop))
      )
        (if (> baseline current)
          (ok (- baseline current))
          (ok u0)
        )
      )
    err-not-found
  )
)

(define-read-only (get-project-roi (project-id uint))
  (match (map-get? projects { project-id: project-id })
    proj
      (let (
        (cost (get actual-cost proj))
        (annual-savings (get actual-cost-savings-annual proj))
      )
        (if (and (> cost u0) (> annual-savings u0))
          (ok (/ (* cost u12) annual-savings))  ;; Returns payback in months
          (ok u0)
        )
      )
    err-not-found
  )
)

;; Private functions

(define-private (is-contract-owner)
  (is-eq tx-sender (var-get administrator))
)

;; Public functions

(define-public (set-administrator (new-admin principal))
  (begin
    (asserts! (is-contract-owner) err-owner-only)
    (ok (var-set administrator new-admin))
  )
)

(define-public (authorize-party (party principal) (party-name (string-utf8 100)) (party-type (string-ascii 50)))
  (begin
    (asserts! (is-contract-owner) err-owner-only)
    (ok (map-set authorized-parties
      { party: party }
      {
        party-name: party-name,
        party-type: party-type,
        authorized-by: tx-sender,
        authorized-at: block-height,
        active: true
      }
    ))
  )
)

(define-public (revoke-party (party principal))
  (begin
    (asserts! (is-contract-owner) err-owner-only)
    (match (map-get? authorized-parties { party: party })
      auth
        (ok (map-set authorized-parties
          { party: party }
          (merge auth { active: false })
        ))
      err-not-found
    )
  )
)

(define-public (register-property
  (property-name (string-utf8 200))
  (property-address (string-utf8 300))
  (square-footage uint)
  (baseline-kwh-annual uint)
  (baseline-watts-per-sqft uint)
)
  (let
    (
      (property-id (+ (var-get property-nonce) u1))
    )
    (asserts! (> (len property-name) u0) err-invalid-input)
    (asserts! (> square-footage u0) err-invalid-input)
    
    (map-set properties
      { property-id: property-id }
      {
        property-name: property-name,
        property-address: property-address,
        square-footage: square-footage,
        owner: tx-sender,
        baseline-kwh-annual: baseline-kwh-annual,
        baseline-watts-per-sqft: baseline-watts-per-sqft,
        current-kwh-annual: baseline-kwh-annual,
        current-watts-per-sqft: baseline-watts-per-sqft,
        total-projects: u0,
        total-savings-kwh: u0,
        total-rebates-received: u0,
        registered-at: block-height
      }
    )
    (var-set property-nonce property-id)
    (ok property-id)
  )
)

(define-public (create-assessment
  (property-id uint)
  (total-fixtures uint)
  (existing-wattage-total uint)
  (recommended-wattage-total uint)
  (estimated-annual-savings-kwh uint)
  (estimated-annual-savings-dollars uint)
  (estimated-installation-cost uint)
  (recommendations (string-utf8 1000))
)
  (begin
    (asserts! (is-authorized tx-sender) err-unauthorized)
    (asserts! (is-some (map-get? properties { property-id: property-id })) err-not-found)
    
    (let
      (
        (simple-payback (if (> estimated-annual-savings-dollars u0)
          (/ (* estimated-installation-cost u12) estimated-annual-savings-dollars)
          u0
        ))
      )
      (ok (map-set assessments
        { property-id: property-id, assessment-date: block-height }
        {
          assessor: tx-sender,
          total-fixtures: total-fixtures,
          existing-wattage-total: existing-wattage-total,
          recommended-wattage-total: recommended-wattage-total,
          estimated-annual-savings-kwh: estimated-annual-savings-kwh,
          estimated-annual-savings-dollars: estimated-annual-savings-dollars,
          estimated-installation-cost: estimated-installation-cost,
          simple-payback-months: simple-payback,
          recommendations: recommendations,
          created-at: block-height
        }
      ))
    )
  )
)

(define-public (create-project
  (property-id uint)
  (project-name (string-utf8 200))
  (contractor principal)
  (estimated-cost uint)
  (fixtures-replaced uint)
  (estimated-kwh-savings uint)
  (estimated-cost-savings-annual uint)
  (start-date uint)
)
  (let
    (
      (project-id (+ (var-get project-nonce) u1))
    )
    (asserts! (is-authorized tx-sender) err-unauthorized)
    (asserts! (is-some (map-get? properties { property-id: property-id })) err-not-found)
    
    (map-set projects
      { project-id: project-id }
      {
        property-id: property-id,
        project-name: project-name,
        contractor: contractor,
        estimated-cost: estimated-cost,
        actual-cost: u0,
        fixtures-replaced: fixtures-replaced,
        estimated-kwh-savings: estimated-kwh-savings,
        actual-kwh-savings: u0,
        estimated-cost-savings-annual: estimated-cost-savings-annual,
        actual-cost-savings-annual: u0,
        start-date: start-date,
        completion-date: none,
        status: status-proposed,
        created-by: tx-sender,
        created-at: block-height
      }
    )
    (var-set project-nonce project-id)
    (ok project-id)
  )
)

(define-public (update-project-status (project-id uint) (new-status uint))
  (begin
    (asserts! (is-authorized tx-sender) err-unauthorized)
    (asserts! (or (is-eq new-status status-proposed)
                  (is-eq new-status status-approved)
                  (is-eq new-status status-in-progress)
                  (is-eq new-status status-completed)
                  (is-eq new-status status-verified)) err-invalid-status)
    
    (match (map-get? projects { project-id: project-id })
      proj
        (ok (map-set projects
          { project-id: project-id }
          (merge proj { status: new-status })
        ))
      err-not-found
    )
  )
)

(define-public (complete-project
  (project-id uint)
  (actual-cost uint)
  (actual-kwh-savings uint)
  (actual-cost-savings-annual uint)
)
  (begin
    (asserts! (is-authorized tx-sender) err-unauthorized)
    
    (match (map-get? projects { project-id: project-id })
      proj
        (begin
          (map-set projects
            { project-id: project-id }
            (merge proj {
              actual-cost: actual-cost,
              actual-kwh-savings: actual-kwh-savings,
              actual-cost-savings-annual: actual-cost-savings-annual,
              completion-date: (some block-height),
              status: status-completed
            })
          )
          
          ;; Update property totals
          (match (map-get? properties { property-id: (get property-id proj) })
            prop
              (map-set properties
                { property-id: (get property-id proj) }
                (merge prop {
                  total-projects: (+ (get total-projects prop) u1),
                  total-savings-kwh: (+ (get total-savings-kwh prop) actual-kwh-savings),
                  current-kwh-annual: (if (> (get current-kwh-annual prop) actual-kwh-savings)
                    (- (get current-kwh-annual prop) actual-kwh-savings)
                    u0
                  )
                })
              )
            false
          )
          
          (ok true)
        )
      err-not-found
    )
  )
)

(define-public (submit-rebate-application
  (project-id uint)
  (utility-program (string-ascii 100))
  (rebate-amount-requested uint)
  (notes (string-utf8 500))
)
  (let
    (
      (rebate-id (+ (var-get rebate-nonce) u1))
    )
    (asserts! (is-authorized tx-sender) err-unauthorized)
    
    (match (map-get? projects { project-id: project-id })
      proj
        (begin
          (map-set rebates
            { rebate-id: rebate-id }
            {
              project-id: project-id,
              property-id: (get property-id proj),
              utility-program: utility-program,
              rebate-amount-requested: rebate-amount-requested,
              rebate-amount-approved: u0,
              rebate-amount-paid: u0,
              application-date: block-height,
              approval-date: none,
              payment-date: none,
              status: rebate-submitted,
              submitted-by: tx-sender,
              notes: notes
            }
          )
          (var-set rebate-nonce rebate-id)
          (ok rebate-id)
        )
      err-not-found
    )
  )
)

(define-public (update-rebate-status
  (rebate-id uint)
  (new-status uint)
  (approved-amount uint)
)
  (begin
    (asserts! (is-authorized tx-sender) err-unauthorized)
    (asserts! (or (is-eq new-status rebate-pending)
                  (is-eq new-status rebate-submitted)
                  (is-eq new-status rebate-approved)
                  (is-eq new-status rebate-paid)
                  (is-eq new-status rebate-denied)) err-invalid-status)
    
    (match (map-get? rebates { rebate-id: rebate-id })
      reb
        (begin
          (map-set rebates
            { rebate-id: rebate-id }
            (merge reb {
              status: new-status,
              rebate-amount-approved: approved-amount,
              approval-date: (if (is-eq new-status rebate-approved)
                (some block-height)
                (get approval-date reb)
              )
            })
          )
          
          ;; Update property rebates if paid
          (if (is-eq new-status rebate-paid)
            (match (map-get? properties { property-id: (get property-id reb) })
              prop
                (map-set properties
                  { property-id: (get property-id reb) }
                  (merge prop {
                    total-rebates-received: (+ (get total-rebates-received prop) approved-amount)
                  })
                )
              false
            )
            true
          )
          
          (ok true)
        )
      err-not-found
    )
  )
)

(define-public (record-rebate-payment (rebate-id uint) (payment-amount uint))
  (begin
    (asserts! (is-authorized tx-sender) err-unauthorized)
    
    (match (map-get? rebates { rebate-id: rebate-id })
      reb
        (ok (map-set rebates
          { rebate-id: rebate-id }
          (merge reb {
            rebate-amount-paid: payment-amount,
            payment-date: (some block-height),
            status: rebate-paid
          })
        ))
      err-not-found
    )
  )
)


;; title: lighting-retrofit-coordinator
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

