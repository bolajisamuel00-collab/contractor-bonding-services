;; Contractor Bonding Services - Construction Surety System
;; A comprehensive smart contract for managing construction bonding, contractor qualification,
;; project verification, performance monitoring, and claim processing.

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_NOT_FOUND (err u101))
(define-constant ERR_ALREADY_EXISTS (err u102))
(define-constant ERR_INVALID_AMOUNT (err u103))
(define-constant ERR_INSUFFICIENT_FUNDS (err u104))
(define-constant ERR_PROJECT_NOT_ACTIVE (err u105))
(define-constant ERR_BOND_NOT_ACTIVE (err u106))
(define-constant ERR_CLAIM_ALREADY_PROCESSED (err u107))
(define-constant ERR_INVALID_STATUS (err u108))

;; Data Variables
(define-data-var next-contractor-id uint u1)
(define-data-var next-project-id uint u1)
(define-data-var next-bond-id uint u1)
(define-data-var next-claim-id uint u1)

;; Data Maps

;; Contractor qualification and profile management
(define-map contractors
  uint
  {
    owner: principal,
    company-name: (string-ascii 100),
    license-number: (string-ascii 50),
    qualification-score: uint,
    bonding-capacity: uint,
    active-bonds: uint,
    total-projects: uint,
    is-qualified: bool,
    registration-block: uint
  }
)

;; Project information and requirements
(define-map projects
  uint
  {
    contractor-id: uint,
    owner: principal,
    project-name: (string-ascii 200),
    project-value: uint,
    required-bond-amount: uint,
    start-block: uint,
    expected-duration: uint,
    status: (string-ascii 20),
    verification-status: (string-ascii 20)
  }
)

;; Bond contracts and coverage
(define-map bonds
  uint
  {
    contractor-id: uint,
    project-id: uint,
    bond-amount: uint,
    premium-paid: uint,
    coverage-start: uint,
    coverage-end: uint,
    bond-type: (string-ascii 30),
    status: (string-ascii 20),
    collateral-held: uint
  }
)

;; Performance monitoring and milestones
(define-map project-milestones
  { project-id: uint, milestone-id: uint }
  {
    description: (string-ascii 200),
    target-completion: uint,
    actual-completion: (optional uint),
    completion-status: (string-ascii 20),
    performance-score: uint
  }
)

;; Claims processing and resolution
(define-map claims
  uint
  {
    bond-id: uint,
    claimant: principal,
    claim-amount: uint,
    claim-reason: (string-ascii 300),
    submitted-at: uint,
    status: (string-ascii 20),
    resolution-amount: (optional uint),
    resolved-at: (optional uint)
  }
)

;; Risk assessment and pricing
(define-map contractor-risk-profile
  uint
  {
    default-history: uint,
    claim-frequency: uint,
    project-success-rate: uint,
    financial-stability: uint,
    risk-score: uint,
    premium-multiplier: uint
  }
)

;; Lookup maps for efficient queries
(define-map contractor-by-principal principal uint)
(define-map project-bonds uint (list 100 uint))
(define-map contractor-projects uint (list 100 uint))

;; Public Functions

;; Contractor Registration and Qualification
(define-public (register-contractor (company-name (string-ascii 100)) (license-number (string-ascii 50)) (bonding-capacity uint))
  (let
    (
      (contractor-id (var-get next-contractor-id))
    )
    (asserts! (is-none (map-get? contractor-by-principal tx-sender)) ERR_ALREADY_EXISTS)
    (asserts! (> bonding-capacity u0) ERR_INVALID_AMOUNT)
    
    (map-set contractors contractor-id
      {
        owner: tx-sender,
        company-name: company-name,
        license-number: license-number,
        qualification-score: u75,
        bonding-capacity: bonding-capacity,
        active-bonds: u0,
        total-projects: u0,
        is-qualified: true,
        registration-block: stacks-block-height
      }
    )
    
    (map-set contractor-by-principal tx-sender contractor-id)
    
    ;; Initialize risk profile
    (map-set contractor-risk-profile contractor-id
      {
        default-history: u0,
        claim-frequency: u0,
        project-success-rate: u100,
        financial-stability: u80,
        risk-score: u50,
        premium-multiplier: u100
      }
    )
    
    (var-set next-contractor-id (+ contractor-id u1))
    (ok contractor-id)
  )
)

;; Project Registration and Verification
(define-public (create-project (contractor-id uint) (project-name (string-ascii 200)) 
                              (project-value uint) (required-bond-amount uint) (expected-duration uint))
  (let
    (
      (project-id (var-get next-project-id))
      (contractor-info (unwrap! (map-get? contractors contractor-id) ERR_NOT_FOUND))
    )
    (asserts! (get is-qualified contractor-info) ERR_UNAUTHORIZED)
    (asserts! (> project-value u0) ERR_INVALID_AMOUNT)
    (asserts! (>= required-bond-amount (/ (* project-value u10) u100)) ERR_INVALID_AMOUNT) ;; Min 10% bond
    
    (map-set projects project-id
      {
        contractor-id: contractor-id,
        owner: tx-sender,
        project-name: project-name,
        project-value: project-value,
        required-bond-amount: required-bond-amount,
        start-block: stacks-block-height,
        expected-duration: expected-duration,
        status: "pending",
        verification-status: "pending"
      }
    )
    
    ;; Update contractor project list
    (map-set contractor-projects contractor-id 
      (unwrap-panic (as-max-len? (append (default-to (list) (map-get? contractor-projects contractor-id)) project-id) u100))
    )
    
    (var-set next-project-id (+ project-id u1))
    (ok project-id)
  )
)

;; Bond Issuance and Management
(define-public (issue-bond (contractor-id uint) (project-id uint) (bond-type (string-ascii 30)) (coverage-duration uint))
  (let
    (
      (bond-id (var-get next-bond-id))
      (contractor-info (unwrap! (map-get? contractors contractor-id) ERR_NOT_FOUND))
      (project-info (unwrap! (map-get? projects project-id) ERR_NOT_FOUND))
      (risk-profile (unwrap! (map-get? contractor-risk-profile contractor-id) ERR_NOT_FOUND))
      (bond-amount (get required-bond-amount project-info))
      (base-premium (/ (* bond-amount u3) u100)) ;; Base 3% premium
      (premium-amount (/ (* base-premium (get premium-multiplier risk-profile)) u100))
      (collateral-required (/ (* bond-amount u20) u100)) ;; 20% collateral
    )
    
    (asserts! (is-eq (get contractor-id project-info) contractor-id) ERR_UNAUTHORIZED)
    (asserts! (get is-qualified contractor-info) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status project-info) "pending") ERR_PROJECT_NOT_ACTIVE)
    (asserts! (>= (get bonding-capacity contractor-info) bond-amount) ERR_INSUFFICIENT_FUNDS)
    
    ;; Transfer premium and collateral (simplified - would integrate with STX transfers)
    ;; (try! (stx-transfer? (+ premium-amount collateral-required) tx-sender (as-contract tx-sender)))
    
    (map-set bonds bond-id
      {
        contractor-id: contractor-id,
        project-id: project-id,
        bond-amount: bond-amount,
        premium-paid: premium-amount,
        coverage-start: stacks-block-height,
        coverage-end: (+ stacks-block-height coverage-duration),
        bond-type: bond-type,
        status: "active",
        collateral-held: collateral-required
      }
    )
    
    ;; Update project status
    (map-set projects project-id (merge project-info { status: "bonded" }))
    
    ;; Update contractor active bonds
    (map-set contractors contractor-id 
      (merge contractor-info { active-bonds: (+ (get active-bonds contractor-info) u1) })
    )
    
    ;; Update project bonds list
    (map-set project-bonds project-id 
      (unwrap-panic (as-max-len? (append (default-to (list) (map-get? project-bonds project-id)) bond-id) u100))
    )
    
    (var-set next-bond-id (+ bond-id u1))
    (ok bond-id)
  )
)

;; Performance Monitoring
(define-public (add-milestone (project-id uint) (milestone-id uint) (description (string-ascii 200)) (target-completion uint))
  (let
    (
      (project-info (unwrap! (map-get? projects project-id) ERR_NOT_FOUND))
    )
    (asserts! (is-eq (get owner project-info) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status project-info) "bonded") ERR_PROJECT_NOT_ACTIVE)
    
    (map-set project-milestones { project-id: project-id, milestone-id: milestone-id }
      {
        description: description,
        target-completion: target-completion,
        actual-completion: none,
        completion-status: "pending",
        performance-score: u0
      }
    )
    (ok true)
  )
)

(define-public (complete-milestone (project-id uint) (milestone-id uint))
  (let
    (
      (project-info (unwrap! (map-get? projects project-id) ERR_NOT_FOUND))
      (contractor-info (unwrap! (map-get? contractors (get contractor-id project-info)) ERR_NOT_FOUND))
      (milestone-info (unwrap! (map-get? project-milestones { project-id: project-id, milestone-id: milestone-id }) ERR_NOT_FOUND))
      (performance-score (if (<= stacks-block-height (get target-completion milestone-info)) u100 u50))
    )
    (asserts! (is-eq (get owner contractor-info) tx-sender) ERR_UNAUTHORIZED)
    
    (map-set project-milestones { project-id: project-id, milestone-id: milestone-id }
      (merge milestone-info {
        actual-completion: (some stacks-block-height),
        completion-status: "completed",
        performance-score: performance-score
      })
    )
    (ok performance-score)
  )
)

;; Claims Processing
(define-public (submit-claim (bond-id uint) (claim-amount uint) (claim-reason (string-ascii 300)))
  (let
    (
      (claim-id (var-get next-claim-id))
      (bond-info (unwrap! (map-get? bonds bond-id) ERR_NOT_FOUND))
    )
    (asserts! (is-eq (get status bond-info) "active") ERR_BOND_NOT_ACTIVE)
    (asserts! (<= stacks-block-height (get coverage-end bond-info)) ERR_BOND_NOT_ACTIVE)
    (asserts! (<= claim-amount (get bond-amount bond-info)) ERR_INVALID_AMOUNT)
    
    (map-set claims claim-id
      {
        bond-id: bond-id,
        claimant: tx-sender,
        claim-amount: claim-amount,
        claim-reason: claim-reason,
        submitted-at: stacks-block-height,
        status: "pending",
        resolution-amount: none,
        resolved-at: none
      }
    )
    
    (var-set next-claim-id (+ claim-id u1))
    (ok claim-id)
  )
)

(define-public (process-claim (claim-id uint) (approved-amount uint))
  (let
    (
      (claim-info (unwrap! (map-get? claims claim-id) ERR_NOT_FOUND))
      (bond-info (unwrap! (map-get? bonds (get bond-id claim-info)) ERR_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status claim-info) "pending") ERR_CLAIM_ALREADY_PROCESSED)
    (asserts! (<= approved-amount (get claim-amount claim-info)) ERR_INVALID_AMOUNT)
    
    (map-set claims claim-id
      (merge claim-info {
        status: (if (> approved-amount u0) "approved" "denied"),
        resolution-amount: (some approved-amount),
        resolved-at: (some stacks-block-height)
      })
    )
    
    ;; Update risk profile for contractor
    (let
      (
        (contractor-id (get contractor-id bond-info))
        (risk-profile (unwrap! (map-get? contractor-risk-profile contractor-id) ERR_NOT_FOUND))
      )
      (if (> approved-amount u0)
        (map-set contractor-risk-profile contractor-id
          (merge risk-profile {
            claim-frequency: (+ (get claim-frequency risk-profile) u1),
            risk-score: (if (<= (+ (get risk-score risk-profile) u10) u100) (+ (get risk-score risk-profile) u10) u100)
          })
        )
        true
      )
    )
    
    (ok approved-amount)
  )
)

;; Bond Release and Completion
(define-public (release-bond (bond-id uint))
  (let
    (
      (bond-info (unwrap! (map-get? bonds bond-id) ERR_NOT_FOUND))
      (project-info (unwrap! (map-get? projects (get project-id bond-info)) ERR_NOT_FOUND))
      (contractor-info (unwrap! (map-get? contractors (get contractor-id bond-info)) ERR_NOT_FOUND))
    )
    (asserts! (is-eq (get owner project-info) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status bond-info) "active") ERR_BOND_NOT_ACTIVE)
    (asserts! (is-eq (get status project-info) "bonded") ERR_PROJECT_NOT_ACTIVE)
    
    ;; Update bond status
    (map-set bonds bond-id (merge bond-info { status: "released" }))
    
    ;; Update project status
    (map-set projects (get project-id bond-info) (merge project-info { status: "completed" }))
    
    ;; Update contractor stats
    (map-set contractors (get contractor-id bond-info)
      (merge contractor-info {
        active-bonds: (- (get active-bonds contractor-info) u1),
        total-projects: (+ (get total-projects contractor-info) u1)
      })
    )
    
    ;; Release collateral (simplified - would integrate with STX transfers)
    ;; (try! (as-contract (stx-transfer? (get collateral-held bond-info) tx-sender (get owner contractor-info))))
    
    (ok true)
  )
)

;; Read-only Functions

(define-read-only (get-contractor (contractor-id uint))
  (map-get? contractors contractor-id)
)

(define-read-only (get-project (project-id uint))
  (map-get? projects project-id)
)

(define-read-only (get-bond (bond-id uint))
  (map-get? bonds bond-id)
)

(define-read-only (get-claim (claim-id uint))
  (map-get? claims claim-id)
)

(define-read-only (get-contractor-risk-profile (contractor-id uint))
  (map-get? contractor-risk-profile contractor-id)
)

(define-read-only (get-milestone (project-id uint) (milestone-id uint))
  (map-get? project-milestones { project-id: project-id, milestone-id: milestone-id })
)

(define-read-only (get-contractor-by-principal (contractor-principal principal))
  (map-get? contractor-by-principal contractor-principal)
)

(define-read-only (get-project-bonds (project-id uint))
  (default-to (list) (map-get? project-bonds project-id))
)

(define-read-only (get-contractor-projects (contractor-id uint))
  (default-to (list) (map-get? contractor-projects contractor-id))
)

;; Qualification and risk assessment
(define-read-only (calculate-bond-premium (contractor-id uint) (bond-amount uint))
  (match (map-get? contractor-risk-profile contractor-id)
    risk-profile
      (let
        (
          (base-premium (/ (* bond-amount u3) u100))
          (adjusted-premium (/ (* base-premium (get premium-multiplier risk-profile)) u100))
        )
        (ok adjusted-premium)
      )
    ERR_NOT_FOUND
  )
)

(define-read-only (get-contractor-qualification-status (contractor-id uint))
  (match (map-get? contractors contractor-id)
    contractor-info
      (ok {
        is-qualified: (get is-qualified contractor-info),
        qualification-score: (get qualification-score contractor-info),
        bonding-capacity: (get bonding-capacity contractor-info),
        active-bonds: (get active-bonds contractor-info)
      })
    ERR_NOT_FOUND
  )
)


;; title: bonding-system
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

