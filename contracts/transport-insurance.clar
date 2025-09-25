;; Transportation Insurance Services Platform
;; Smart contract for commercial auto insurance with risk assessment, policy management, claim processing, and safety programs

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-already-exists (err u104))
(define-constant err-invalid-status (err u105))
(define-constant err-policy-expired (err u106))
(define-constant err-insufficient-coverage (err u107))

;; Data Variables
(define-data-var next-policy-id uint u1)
(define-data-var next-claim-id uint u1)
(define-data-var next-safety-program-id uint u1)

;; Data Maps
(define-map policies
  uint
  {
    policyholder: principal,
    vehicle-info: (string-ascii 100),
    coverage-amount: uint,
    premium: uint,
    deductible: uint,
    start-date: uint,
    end-date: uint,
    risk-score: uint,
    status: (string-ascii 15)
  })

(define-map claims
  uint
  {
    policy-id: uint,
    claimant: principal,
    claim-amount: uint,
    incident-date: uint,
    claim-date: uint,
    description: (string-ascii 200),
    status: (string-ascii 15),
    adjuster: (optional principal),
    settlement-amount: uint
  })

(define-map safety-programs
  uint
  {
    program-name: (string-ascii 50),
    description: (string-ascii 200),
    premium-discount: uint,
    requirements: (string-ascii 150),
    active: bool
  })

(define-map policy-safety-programs
  { policy-id: uint, program-id: uint }
  { enrolled: bool, enrollment-date: uint, compliance-status: (string-ascii 15) })

(define-map authorized-underwriters principal bool)
(define-map authorized-adjusters principal bool)

;; Authorization Functions
(define-public (add-authorized-underwriter (underwriter principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set authorized-underwriters underwriter true))))

(define-public (add-authorized-adjuster (adjuster principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (ok (map-set authorized-adjusters adjuster true))))

(define-read-only (is-authorized-underwriter (underwriter principal))
  (or (is-eq underwriter contract-owner) (default-to false (map-get? authorized-underwriters underwriter))))

(define-read-only (is-authorized-adjuster (adjuster principal))
  (or (is-eq adjuster contract-owner) (default-to false (map-get? authorized-adjusters adjuster))))

;; Risk Assessment Functions
(define-private (calculate-risk-score
  (vehicle-info (string-ascii 100))
  (driver-history uint)
  (business-type (string-ascii 30)))
  (let (
    (base-score u50)
    (history-adjustment (if (> driver-history u5) u20 u0))
    (business-adjustment u10)
  )
    (+ base-score history-adjustment business-adjustment)))

(define-private (calculate-premium (coverage-amount uint) (risk-score uint))
  (let (
    (base-rate (/ coverage-amount u1000))
    (risk-multiplier (/ risk-score u50))
  )
    (* base-rate risk-multiplier)))

;; Policy Management Functions
(define-public (create-policy
  (policyholder principal)
  (vehicle-info (string-ascii 100))
  (coverage-amount uint)
  (deductible uint)
  (policy-term uint)
  (driver-history uint)
  (business-type (string-ascii 30)))
  (let (
    (policy-id (var-get next-policy-id))
    (risk-score (calculate-risk-score vehicle-info driver-history business-type))
    (premium (calculate-premium coverage-amount risk-score))
    (start-date stacks-block-height)
    (end-date (+ start-date policy-term))
  )
    (asserts! (is-authorized-underwriter tx-sender) err-unauthorized)
    (asserts! (> coverage-amount u0) err-invalid-amount)
    (asserts! (> policy-term u0) err-invalid-amount)
    (map-set policies policy-id {
      policyholder: policyholder,
      vehicle-info: vehicle-info,
      coverage-amount: coverage-amount,
      premium: premium,
      deductible: deductible,
      start-date: start-date,
      end-date: end-date,
      risk-score: risk-score,
      status: "active"
    })
    (var-set next-policy-id (+ policy-id u1))
    (ok policy-id)))

(define-public (renew-policy (policy-id uint) (new-term uint))
  (let (
    (policy (unwrap! (map-get? policies policy-id) err-not-found))
    (new-end-date (+ stacks-block-height new-term))
  )
    (asserts! (is-authorized-underwriter tx-sender) err-unauthorized)
    (asserts! (> new-term u0) err-invalid-amount)
    (map-set policies policy-id (merge policy {
      start-date: stacks-block-height,
      end-date: new-end-date,
      status: "active"
    }))
    (ok true)))

(define-public (cancel-policy (policy-id uint))
  (let (
    (policy (unwrap! (map-get? policies policy-id) err-not-found))
  )
    (asserts! (is-authorized-underwriter tx-sender) err-unauthorized)
    (asserts! (is-eq (get status policy) "active") err-invalid-status)
    (map-set policies policy-id (merge policy { status: "cancelled" }))
    (ok true)))

;; Claims Processing Functions
(define-public (file-claim
  (policy-id uint)
  (claim-amount uint)
  (incident-date uint)
  (description (string-ascii 200)))
  (let (
    (claim-id (var-get next-claim-id))
    (policy (unwrap! (map-get? policies policy-id) err-not-found))
  )
    (asserts! (is-eq tx-sender (get policyholder policy)) err-unauthorized)
    (asserts! (is-eq (get status policy) "active") err-invalid-status)
    (asserts! (<= stacks-block-height (get end-date policy)) err-policy-expired)
    (asserts! (> claim-amount u0) err-invalid-amount)
    (asserts! (<= claim-amount (get coverage-amount policy)) err-insufficient-coverage)
    (map-set claims claim-id {
      policy-id: policy-id,
      claimant: tx-sender,
      claim-amount: claim-amount,
      incident-date: incident-date,
      claim-date: stacks-block-height,
      description: description,
      status: "pending",
      adjuster: none,
      settlement-amount: u0
    })
    (var-set next-claim-id (+ claim-id u1))
    (ok claim-id)))

(define-public (assign-adjuster (claim-id uint) (adjuster principal))
  (let (
    (claim (unwrap! (map-get? claims claim-id) err-not-found))
  )
    (asserts! (is-authorized-underwriter tx-sender) err-unauthorized)
    (asserts! (is-authorized-adjuster adjuster) err-unauthorized)
    (asserts! (is-eq (get status claim) "pending") err-invalid-status)
    (map-set claims claim-id (merge claim {
      adjuster: (some adjuster),
      status: "under-review"
    }))
    (ok true)))

(define-public (settle-claim (claim-id uint) (settlement-amount uint))
  (let (
    (claim (unwrap! (map-get? claims claim-id) err-not-found))
    (adjuster (unwrap! (get adjuster claim) err-unauthorized))
  )
    (asserts! (is-eq tx-sender adjuster) err-unauthorized)
    (asserts! (is-eq (get status claim) "under-review") err-invalid-status)
    (asserts! (<= settlement-amount (get claim-amount claim)) err-invalid-amount)
    (map-set claims claim-id (merge claim {
      settlement-amount: settlement-amount,
      status: "settled"
    }))
    (ok true)))

(define-public (deny-claim (claim-id uint))
  (let (
    (claim (unwrap! (map-get? claims claim-id) err-not-found))
    (adjuster (unwrap! (get adjuster claim) err-unauthorized))
  )
    (asserts! (is-eq tx-sender adjuster) err-unauthorized)
    (asserts! (is-eq (get status claim) "under-review") err-invalid-status)
    (map-set claims claim-id (merge claim { status: "denied" }))
    (ok true)))

;; Safety Program Functions
(define-public (create-safety-program
  (program-name (string-ascii 50))
  (description (string-ascii 200))
  (premium-discount uint)
  (requirements (string-ascii 150)))
  (let (
    (program-id (var-get next-safety-program-id))
  )
    (asserts! (is-authorized-underwriter tx-sender) err-unauthorized)
    (asserts! (<= premium-discount u50) err-invalid-amount)
    (map-set safety-programs program-id {
      program-name: program-name,
      description: description,
      premium-discount: premium-discount,
      requirements: requirements,
      active: true
    })
    (var-set next-safety-program-id (+ program-id u1))
    (ok program-id)))

(define-public (enroll-in-safety-program (policy-id uint) (program-id uint))
  (let (
    (policy (unwrap! (map-get? policies policy-id) err-not-found))
    (program (unwrap! (map-get? safety-programs program-id) err-not-found))
  )
    (asserts! (is-eq tx-sender (get policyholder policy)) err-unauthorized)
    (asserts! (get active program) err-invalid-status)
    (map-set policy-safety-programs { policy-id: policy-id, program-id: program-id }
      { enrolled: true, enrollment-date: stacks-block-height, compliance-status: "enrolled" })
    (ok true)))

(define-public (verify-safety-compliance (policy-id uint) (program-id uint))
  (let (
    (enrollment (unwrap! (map-get? policy-safety-programs { policy-id: policy-id, program-id: program-id }) err-not-found))
  )
    (asserts! (is-authorized-underwriter tx-sender) err-unauthorized)
    (asserts! (get enrolled enrollment) err-invalid-status)
    (map-set policy-safety-programs { policy-id: policy-id, program-id: program-id }
      (merge enrollment { compliance-status: "verified" }))
    (ok true)))

;; Read-only Functions
(define-read-only (get-policy (policy-id uint))
  (map-get? policies policy-id))

(define-read-only (get-claim (claim-id uint))
  (map-get? claims claim-id))

(define-read-only (get-safety-program (program-id uint))
  (map-get? safety-programs program-id))

(define-read-only (get-policy-safety-enrollment (policy-id uint) (program-id uint))
  (map-get? policy-safety-programs { policy-id: policy-id, program-id: program-id }))

(define-read-only (is-policy-active (policy-id uint))
  (match (map-get? policies policy-id)
    policy (and (is-eq (get status policy) "active") (> (get end-date policy) stacks-block-height))
    false))

(define-read-only (get-next-policy-id)
  (var-get next-policy-id))

(define-read-only (get-next-claim-id)
  (var-get next-claim-id))

(define-read-only (get-next-safety-program-id)
  (var-get next-safety-program-id))


;; title: transport-insurance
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

