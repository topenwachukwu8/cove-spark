;; Cove Spark - Decentralized Disaster Relief Coordination Platform
;; Clarity Version 2 | Epoch 2.1

;; ============================================================
;; CONSTANTS
;; ============================================================

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-ALREADY-EXISTS (err u102))
(define-constant ERR-INVALID-AMOUNT (err u103))
(define-constant ERR-INVALID-STATE (err u104))
(define-constant ERR-THRESHOLD-NOT-MET (err u105))
(define-constant ERR-ALREADY-VOTED (err u106))
(define-constant ERR-MILESTONE-LOCKED (err u107))

;; Disaster severity levels (1=low, 2=medium, 3=high, 4=critical)
(define-constant SEVERITY-LOW u1)
(define-constant SEVERITY-MEDIUM u2)
(define-constant SEVERITY-HIGH u3)
(define-constant SEVERITY-CRITICAL u4)

;; Verification threshold: requires 2 of 3 tiers to approve
(define-constant VERIFICATION-THRESHOLD u2)

;; Role constants
(define-constant ROLE-COMMUNITY-VALIDATOR u1)
(define-constant ROLE-REGIONAL-COORDINATOR u2)
(define-constant ROLE-INTERNATIONAL-OBSERVER u3)

;; Governance token allocation per validation action
(define-constant TOKENS-PER-VALIDATION u10)
(define-constant TOKENS-PER-COORDINATION u25)

;; ============================================================
;; DATA MAPS AND VARS
;; ============================================================

;; Global counters
(define-data-var next-disaster-id uint u1)
(define-data-var next-milestone-id uint u1)
(define-data-var next-action-id uint u1)
(define-data-var total-governance-supply uint u0)

;; Registered validators/coordinators/observers
(define-map participants
  { address: principal }
  {
    role: uint,
    is-active: bool,
    tokens-earned: uint,
    validations-completed: uint
  }
)

;; Disaster registry
(define-map disasters
  { disaster-id: uint }
  {
    name: (string-ascii 100),
    location: (string-ascii 100),
    severity: uint,
    is-active: bool,
    total-funds: uint,
    funds-released: uint,
    created-at: uint,
    creator: principal,
    validator-approvals: uint,
    coordinator-approvals: uint,
    observer-approvals: uint,
    is-verified: bool
  }
)

;; Milestones for each disaster
(define-map milestones
  { milestone-id: uint }
  {
    disaster-id: uint,
    description: (string-ascii 200),
    required-amount: uint,
    is-completed: bool,
    is-released: bool,
    validator-votes: uint,
    coordinator-votes: uint,
    observer-votes: uint,
    completed-at: uint
  }
)

;; Track who voted on which milestone to prevent double voting
(define-map milestone-votes
  { milestone-id: uint, voter: principal }
  { voted: bool }
)

;; Track who approved which disaster
(define-map disaster-approvals
  { disaster-id: uint, approver: principal }
  { approved: bool, role: uint }
)

;; Relief actions (micro-actions with cryptographic proof)
(define-map relief-actions
  { action-id: uint }
  {
    disaster-id: uint,
    description: (string-ascii 200),
    action-type: (string-ascii 50),
    submitter: principal,
    proof-hash: (buff 32),
    gps-lat: int,
    gps-lon: int,
    is-validated: bool,
    validations: uint,
    created-at: uint
  }
)

;; Track action validators
(define-map action-validations
  { action-id: uint, validator: principal }
  { validated: bool }
)

;; Donor contributions
(define-map donations
  { donor: principal, disaster-id: uint }
  { amount: uint, timestamp: uint }
)

;; Resource matching: surplus supply registry
(define-map resource-supply
  { provider: principal, resource-type: (string-ascii 50) }
  { quantity: uint, unit: (string-ascii 20), is-available: bool }
)

;; Resource demand from disaster zones
(define-map resource-demand
  { disaster-id: uint, resource-type: (string-ascii 50) }
  { quantity-needed: uint, unit: (string-ascii 20), is-fulfilled: bool }
)

;; Insurance/emergency fund auto-payout thresholds
(define-map insurance-pools
  { pool-id: uint }
  {
    disaster-id: uint,
    total-pool: uint,
    trigger-severity: uint,
    is-triggered: bool,
    beneficiary: principal
  }
)

;; Governance token balances (community impact mining)
(define-map governance-tokens
  { holder: principal }
  { balance: uint }
)

;; ============================================================
;; PRIVATE HELPERS
;; ============================================================

(define-private (get-participant-role (addr principal))
  (match (map-get? participants { address: addr })
    participant (get role participant)
    u0
  )
)

(define-private (is-active-participant (addr principal))
  (match (map-get? participants { address: addr })
    participant (get is-active participant)
    false
  )
)

(define-private (mint-governance-tokens (recipient principal) (amount uint))
  (let (
    (current-balance (default-to u0 (get balance (map-get? governance-tokens { holder: recipient }))))
  )
    (map-set governance-tokens { holder: recipient } { balance: (+ current-balance amount) })
    (var-set total-governance-supply (+ (var-get total-governance-supply) amount))
    (ok true)
  )
)

(define-private (increment-participant-tokens (addr principal) (amount uint))
  (match (map-get? participants { address: addr })
    p (begin
        (map-set participants { address: addr }
          (merge p { tokens-earned: (+ (get tokens-earned p) amount),
                     validations-completed: (+ (get validations-completed p) u1) }))
        (unwrap-panic (mint-governance-tokens addr amount))
      )
    false
  )
)

(define-private (compute-release-amount (severity uint) (total uint) (released uint))
  (let (
    (available (- total released))
    ;; Higher severity => larger release ratio (25%/50%/75%/100% of available)
    (ratio (if (is-eq severity SEVERITY-CRITICAL) u100
            (if (is-eq severity SEVERITY-HIGH) u75
            (if (is-eq severity SEVERITY-MEDIUM) u50
            u25))))
  )
    (/ (* available ratio) u100)
  )
)

;; ============================================================
;; ADMIN FUNCTIONS
;; ============================================================

;; Register a participant with a given role
(define-public (register-participant (addr principal) (role uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (and (>= role u1) (<= role u3)) ERR-INVALID-AMOUNT)
    (asserts! (is-none (map-get? participants { address: addr })) ERR-ALREADY-EXISTS)
    (map-set participants { address: addr }
      { role: role, is-active: true, tokens-earned: u0, validations-completed: u0 })
    (ok true)
  )
)

;; Deactivate a participant
(define-public (deactivate-participant (addr principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (match (map-get? participants { address: addr })
      p (begin
          (map-set participants { address: addr } (merge p { is-active: false }))
          (ok true))
      ERR-NOT-FOUND
    )
  )
)

;; ============================================================
;; DISASTER MANAGEMENT
;; ============================================================

;; Create a new disaster relief record
(define-public (create-disaster
    (name (string-ascii 100))
    (location (string-ascii 100))
    (severity uint))
  (let (
    (disaster-id (var-get next-disaster-id))
  )
    (asserts! (and (>= severity u1) (<= severity u4)) ERR-INVALID-AMOUNT)
    (asserts! (is-active-participant tx-sender) ERR-NOT-AUTHORIZED)
    (map-set disasters { disaster-id: disaster-id }
      {
        name: name,
        location: location,
        severity: severity,
        is-active: true,
        total-funds: u0,
        funds-released: u0,
        created-at: block-height,
        creator: tx-sender,
        validator-approvals: u0,
        coordinator-approvals: u0,
        observer-approvals: u0,
        is-verified: false
      })
    (var-set next-disaster-id (+ disaster-id u1))
    (ok disaster-id)
  )
)

;; Three-tier verification: community validator, regional coordinator, or international observer approves a disaster
(define-public (approve-disaster (disaster-id uint))
  (let (
    (role (get-participant-role tx-sender))
    (disaster (unwrap! (map-get? disasters { disaster-id: disaster-id }) ERR-NOT-FOUND))
  )
    (asserts! (is-active-participant tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (>= role u1) ERR-NOT-AUTHORIZED)
    (asserts! (get is-active disaster) ERR-INVALID-STATE)
    (asserts! (is-none (map-get? disaster-approvals { disaster-id: disaster-id, approver: tx-sender })) ERR-ALREADY-VOTED)

    (map-set disaster-approvals { disaster-id: disaster-id, approver: tx-sender } { approved: true, role: role })

    ;; Update tier-specific approval count
    (let (
      (new-validator-approvals (if (is-eq role ROLE-COMMUNITY-VALIDATOR)
                                  (+ (get validator-approvals disaster) u1)
                                  (get validator-approvals disaster)))
      (new-coordinator-approvals (if (is-eq role ROLE-REGIONAL-COORDINATOR)
                                     (+ (get coordinator-approvals disaster) u1)
                                     (get coordinator-approvals disaster)))
      (new-observer-approvals (if (is-eq role ROLE-INTERNATIONAL-OBSERVER)
                                  (+ (get observer-approvals disaster) u1)
                                  (get observer-approvals disaster)))
      ;; Count how many tiers have at least 1 approval
      (tiers-approved (+ (if (>= (get validator-approvals disaster) u1) u1 u0)
                         (if (>= (get coordinator-approvals disaster) u1) u1 u0)
                         (if (>= (get observer-approvals disaster) u1) u1 u0)))
      (is-now-verified (>= tiers-approved VERIFICATION-THRESHOLD))
    )
      (map-set disasters { disaster-id: disaster-id }
        (merge disaster {
          validator-approvals: new-validator-approvals,
          coordinator-approvals: new-coordinator-approvals,
          observer-approvals: new-observer-approvals,
          is-verified: is-now-verified
        }))
      ;; Reward approver with governance tokens
      (increment-participant-tokens tx-sender TOKENS-PER-VALIDATION)
      (ok is-now-verified)
    )
  )
)

;; Update disaster severity (triggers adaptive funding)
(define-public (update-severity (disaster-id uint) (new-severity uint))
  (let (
    (role (get-participant-role tx-sender))
    (disaster (unwrap! (map-get? disasters { disaster-id: disaster-id }) ERR-NOT-FOUND))
  )
    (asserts! (>= role ROLE-REGIONAL-COORDINATOR) ERR-NOT-AUTHORIZED)
    (asserts! (is-active-participant tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (and (>= new-severity u1) (<= new-severity u4)) ERR-INVALID-AMOUNT)
    (map-set disasters { disaster-id: disaster-id } (merge disaster { severity: new-severity }))
    (ok true)
  )
)

;; ============================================================
;; DONATIONS
;; ============================================================

;; Donate STX to a verified disaster relief fund
(define-public (donate (disaster-id uint) (amount uint))
  (let (
    (disaster (unwrap! (map-get? disasters { disaster-id: disaster-id }) ERR-NOT-FOUND))
    (existing-donation (default-to { amount: u0, timestamp: u0 }
                          (map-get? donations { donor: tx-sender, disaster-id: disaster-id })))
  )
    (asserts! (get is-verified disaster) ERR-INVALID-STATE)
    (asserts! (get is-active disaster) ERR-INVALID-STATE)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (map-set donations { donor: tx-sender, disaster-id: disaster-id }
      { amount: (+ (get amount existing-donation) amount), timestamp: block-height })
    (map-set disasters { disaster-id: disaster-id }
      (merge disaster { total-funds: (+ (get total-funds disaster) amount) }))
    (ok true)
  )
)

;; ============================================================
;; MILESTONE-BASED FUND RELEASE
;; ============================================================

;; Create a milestone for a disaster
(define-public (create-milestone
    (disaster-id uint)
    (description (string-ascii 200))
    (required-amount uint))
  (let (
    (milestone-id (var-get next-milestone-id))
    (disaster (unwrap! (map-get? disasters { disaster-id: disaster-id }) ERR-NOT-FOUND))
    (role (get-participant-role tx-sender))
  )
    (asserts! (>= role ROLE-REGIONAL-COORDINATOR) ERR-NOT-AUTHORIZED)
    (asserts! (is-active-participant tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (get is-verified disaster) ERR-INVALID-STATE)
    (map-set milestones { milestone-id: milestone-id }
      {
        disaster-id: disaster-id,
        description: description,
        required-amount: required-amount,
        is-completed: false,
        is-released: false,
        validator-votes: u0,
        coordinator-votes: u0,
        observer-votes: u0,
        completed-at: u0
      })
    (var-set next-milestone-id (+ milestone-id u1))
    (ok milestone-id)
  )
)

;; Vote to mark a milestone as completed
(define-public (vote-milestone-complete (milestone-id uint))
  (let (
    (role (get-participant-role tx-sender))
    (milestone (unwrap! (map-get? milestones { milestone-id: milestone-id }) ERR-NOT-FOUND))
  )
    (asserts! (is-active-participant tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (>= role u1) ERR-NOT-AUTHORIZED)
    (asserts! (not (get is-completed milestone)) ERR-INVALID-STATE)
    (asserts! (is-none (map-get? milestone-votes { milestone-id: milestone-id, voter: tx-sender })) ERR-ALREADY-VOTED)

    (map-set milestone-votes { milestone-id: milestone-id, voter: tx-sender } { voted: true })

    (let (
      (new-val-votes (if (is-eq role ROLE-COMMUNITY-VALIDATOR)
                        (+ (get validator-votes milestone) u1)
                        (get validator-votes milestone)))
      (new-coord-votes (if (is-eq role ROLE-REGIONAL-COORDINATOR)
                          (+ (get coordinator-votes milestone) u1)
                          (get coordinator-votes milestone)))
      (new-obs-votes (if (is-eq role ROLE-INTERNATIONAL-OBSERVER)
                        (+ (get observer-votes milestone) u1)
                        (get observer-votes milestone)))
      (tiers-voted (+ (if (>= (get validator-votes milestone) u1) u1 u0)
                      (if (>= (get coordinator-votes milestone) u1) u1 u0)
                      (if (>= (get observer-votes milestone) u1) u1 u0)))
      (is-now-complete (>= tiers-voted VERIFICATION-THRESHOLD))
    )
      (map-set milestones { milestone-id: milestone-id }
        (merge milestone {
          validator-votes: new-val-votes,
          coordinator-votes: new-coord-votes,
          observer-votes: new-obs-votes,
          is-completed: is-now-complete,
          completed-at: (if is-now-complete block-height (get completed-at milestone))
        }))
      (increment-participant-tokens tx-sender TOKENS-PER-VALIDATION)
      (ok is-now-complete)
    )
  )
)

;; Release funds for a completed milestone (adaptive: amount based on severity)
(define-public (release-milestone-funds (milestone-id uint) (recipient principal))
  (let (
    (milestone (unwrap! (map-get? milestones { milestone-id: milestone-id }) ERR-NOT-FOUND))
    (disaster (unwrap! (map-get? disasters { disaster-id: (get disaster-id milestone) }) ERR-NOT-FOUND))
    (role (get-participant-role tx-sender))
  )
    (asserts! (>= role ROLE-REGIONAL-COORDINATOR) ERR-NOT-AUTHORIZED)
    (asserts! (is-active-participant tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (get is-completed milestone) ERR-MILESTONE-LOCKED)
    (asserts! (not (get is-released milestone)) ERR-INVALID-STATE)

    (let (
      (release-amount (compute-release-amount
                        (get severity disaster)
                        (get required-amount milestone)
                        u0))
      (available-funds (- (get total-funds disaster) (get funds-released disaster)))
    )
      (asserts! (>= available-funds release-amount) ERR-THRESHOLD-NOT-MET)
      (try! (as-contract (stx-transfer? release-amount tx-sender recipient)))
      (map-set milestones { milestone-id: milestone-id } (merge milestone { is-released: true }))
      (map-set disasters { disaster-id: (get disaster-id milestone) }
        (merge disaster { funds-released: (+ (get funds-released disaster) release-amount) }))
      (ok release-amount)
    )
  )
)

;; ============================================================
;; RELIEF ACTIONS (COMMUNITY IMPACT MINING)
;; ============================================================

;; Submit a relief micro-action with cryptographic proof (hash of IoT/GPS data)
(define-public (submit-relief-action
    (disaster-id uint)
    (description (string-ascii 200))
    (action-type (string-ascii 50))
    (proof-hash (buff 32))
    (gps-lat int)
    (gps-lon int))
  (let (
    (action-id (var-get next-action-id))
    (disaster (unwrap! (map-get? disasters { disaster-id: disaster-id }) ERR-NOT-FOUND))
  )
    (asserts! (is-active-participant tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (get is-active disaster) ERR-INVALID-STATE)
    (map-set relief-actions { action-id: action-id }
      {
        disaster-id: disaster-id,
        description: description,
        action-type: action-type,
        submitter: tx-sender,
        proof-hash: proof-hash,
        gps-lat: gps-lat,
        gps-lon: gps-lon,
        is-validated: false,
        validations: u0,
        created-at: block-height
      })
    (var-set next-action-id (+ action-id u1))
    (ok action-id)
  )
)

;; Validate a relief action (community attestation)
(define-public (validate-relief-action (action-id uint))
  (let (
    (role (get-participant-role tx-sender))
    (action (unwrap! (map-get? relief-actions { action-id: action-id }) ERR-NOT-FOUND))
  )
    (asserts! (is-active-participant tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (>= role u1) ERR-NOT-AUTHORIZED)
    (asserts! (not (is-eq tx-sender (get submitter action))) ERR-NOT-AUTHORIZED)
    (asserts! (is-none (map-get? action-validations { action-id: action-id, validator: tx-sender })) ERR-ALREADY-VOTED)
    (asserts! (not (get is-validated action)) ERR-INVALID-STATE)

    (map-set action-validations { action-id: action-id, validator: tx-sender } { validated: true })

    (let (
      (new-validations (+ (get validations action) u1))
      (is-now-validated (>= new-validations VERIFICATION-THRESHOLD))
    )
      (map-set relief-actions { action-id: action-id }
        (merge action { validations: new-validations, is-validated: is-now-validated }))
      ;; Reward validator with governance tokens (Community Impact Mining)
      (increment-participant-tokens tx-sender TOKENS-PER-VALIDATION)
      ;; If newly validated, also reward submitter
      (if is-now-validated
        (increment-participant-tokens (get submitter action) TOKENS-PER-COORDINATION)
        false
      )
      (ok is-now-validated)
    )
  )
)

;; ============================================================
;; RESOURCE MATCHING
;; ============================================================

;; Register available surplus resources
(define-public (register-resource-supply
    (resource-type (string-ascii 50))
    (quantity uint)
    (unit (string-ascii 20)))
  (begin
    (asserts! (> quantity u0) ERR-INVALID-AMOUNT)
    (map-set resource-supply { provider: tx-sender, resource-type: resource-type }
      { quantity: quantity, unit: unit, is-available: true })
    (ok true)
  )
)

;; Register resource demand from a disaster zone
(define-public (register-resource-demand
    (disaster-id uint)
    (resource-type (string-ascii 50))
    (quantity-needed uint)
    (unit (string-ascii 20)))
  (let (
    (role (get-participant-role tx-sender))
    (disaster (unwrap! (map-get? disasters { disaster-id: disaster-id }) ERR-NOT-FOUND))
  )
    (asserts! (is-active-participant tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (>= role ROLE-COMMUNITY-VALIDATOR) ERR-NOT-AUTHORIZED)
    (asserts! (get is-verified disaster) ERR-INVALID-STATE)
    (map-set resource-demand { disaster-id: disaster-id, resource-type: resource-type }
      { quantity-needed: quantity-needed, unit: unit, is-fulfilled: false })
    (ok true)
  )
)

;; Mark a resource demand as fulfilled after matching
(define-public (fulfill-resource-demand
    (disaster-id uint)
    (resource-type (string-ascii 50)))
  (let (
    (role (get-participant-role tx-sender))
    (demand (unwrap! (map-get? resource-demand { disaster-id: disaster-id, resource-type: resource-type }) ERR-NOT-FOUND))
  )
    (asserts! (>= role ROLE-REGIONAL-COORDINATOR) ERR-NOT-AUTHORIZED)
    (asserts! (is-active-participant tx-sender) ERR-NOT-AUTHORIZED)
    (map-set resource-demand { disaster-id: disaster-id, resource-type: resource-type }
      (merge demand { is-fulfilled: true }))
    (ok true)
  )
)

;; ============================================================
;; INSURANCE / EMERGENCY AUTO-PAYOUT
;; ============================================================

;; Create an insurance pool for a disaster
(define-public (create-insurance-pool
    (pool-id uint)
    (disaster-id uint)
    (trigger-severity uint)
    (beneficiary principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (and (>= trigger-severity u1) (<= trigger-severity u4)) ERR-INVALID-AMOUNT)
    (asserts! (is-none (map-get? insurance-pools { pool-id: pool-id })) ERR-ALREADY-EXISTS)
    (map-set insurance-pools { pool-id: pool-id }
      {
        disaster-id: disaster-id,
        total-pool: u0,
        trigger-severity: trigger-severity,
        is-triggered: false,
        beneficiary: beneficiary
      })
    (ok true)
  )
)

;; Fund an insurance pool
(define-public (fund-insurance-pool (pool-id uint) (amount uint))
  (let (
    (pool (unwrap! (map-get? insurance-pools { pool-id: pool-id }) ERR-NOT-FOUND))
  )
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (asserts! (not (get is-triggered pool)) ERR-INVALID-STATE)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (map-set insurance-pools { pool-id: pool-id }
      (merge pool { total-pool: (+ (get total-pool pool) amount) }))
    (ok true)
  )
)

;; Auto-trigger insurance payout when disaster severity meets threshold
(define-public (trigger-insurance-payout (pool-id uint))
  (let (
    (pool (unwrap! (map-get? insurance-pools { pool-id: pool-id }) ERR-NOT-FOUND))
    (disaster (unwrap! (map-get? disasters { disaster-id: (get disaster-id pool) }) ERR-NOT-FOUND))
  )
    (asserts! (not (get is-triggered pool)) ERR-INVALID-STATE)
    (asserts! (>= (get severity disaster) (get trigger-severity pool)) ERR-THRESHOLD-NOT-MET)
    (asserts! (get is-verified disaster) ERR-INVALID-STATE)
    (let (
      (payout (get total-pool pool))
    )
      (asserts! (> payout u0) ERR-INVALID-AMOUNT)
      (try! (as-contract (stx-transfer? payout tx-sender (get beneficiary pool))))
      (map-set insurance-pools { pool-id: pool-id }
        (merge pool { is-triggered: true, total-pool: u0 }))
      (ok payout)
    )
  )
)

;; ============================================================
;; READ-ONLY FUNCTIONS
;; ============================================================

(define-read-only (get-disaster (disaster-id uint))
  (map-get? disasters { disaster-id: disaster-id })
)

(define-read-only (get-milestone (milestone-id uint))
  (map-get? milestones { milestone-id: milestone-id })
)

(define-read-only (get-relief-action (action-id uint))
  (map-get? relief-actions { action-id: action-id })
)

(define-read-only (get-participant (addr principal))
  (map-get? participants { address: addr })
)

(define-read-only (get-governance-balance (holder principal))
  (default-to u0 (get balance (map-get? governance-tokens { holder: holder })))
)

(define-read-only (get-donation (donor principal) (disaster-id uint))
  (map-get? donations { donor: donor, disaster-id: disaster-id })
)

(define-read-only (get-resource-supply (provider principal) (resource-type (string-ascii 50)))
  (map-get? resource-supply { provider: provider, resource-type: resource-type })
)

(define-read-only (get-resource-demand (disaster-id uint) (resource-type (string-ascii 50)))
  (map-get? resource-demand { disaster-id: disaster-id, resource-type: resource-type })
)

(define-read-only (get-insurance-pool (pool-id uint))
  (map-get? insurance-pools { pool-id: pool-id })
)

(define-read-only (get-disaster-count)
  (- (var-get next-disaster-id) u1)
)

(define-read-only (get-total-governance-supply)
  (var-get total-governance-supply)
)
