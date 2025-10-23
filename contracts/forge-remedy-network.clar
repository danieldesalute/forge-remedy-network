;; Forge Remedy Network - Decentralized Patient Care RegistryediChain Registry - Blockchain-Based Clinical Documentation System

;; Error code definitions for operation validation
(define-constant ERR_OVERSEER_ACCESS_DENIED (err u400))
(define-constant ERR_ENTRY_NOT_FOUND (err u401))
(define-constant ERR_DATA_ALREADY_EXISTS (err u402))
(define-constant ERR_STRING_SIZE_INVALID (err u403))
(define-constant ERR_NUMBER_OUT_OF_RANGE (err u404))
(define-constant ERR_AUTHORIZATION_FAILED (err u405))
(define-constant ERR_PROVIDER_UNVERIFIED (err u406))
(define-constant ERR_CATEGORY_FORMAT_ERROR (err u407))
(define-constant ERR_PERMISSION_DENIED (err u408))
(define-constant ERR_OPERATION_REJECTED (err u409))


;; System authority designation
(define-constant SYSTEM_OVERSEER contract-caller)
(define-constant PRIMARY_EXECUTOR tx-sender)

;; State variables for system tracking
(define-data-var registry-sequence-number uint u0)
(define-data-var network-operational-flag bool true)
(define-data-var maintenance-lock-status bool false)

;; Permission tracking structure
(define-map authorization-matrix
  { entry-sequence-id: uint, accessor-identity: principal }
  { 
    access-enabled: bool,
    clearance-tier: uint,
    validity-end-block: uint
  }
)

;; Provider credentials registry
(define-map provider-credential-store
  { provider-identity: principal }
  {
    credential-active: bool,
    specialty-identifiers: (list 5 (string-ascii 16)),
    certifying-body: principal,
    credential-valid-until: uint
  }
)

;; Audit logging structure
(define-map operation-history-log
  { transaction-sequence: uint }
  {
    target-entry-id: uint,
    action-descriptor: (string-ascii 32),
    actor-principal: principal,
    action-block-height: uint,
    completion-status: bool
  }
)

;; Primary data storage structure
(define-map clinical-documentation-store
  { entry-sequence-id: uint }
  {
    subject-identifier: (string-ascii 64),
    authorizing-provider: principal,
    content-byte-size: uint,
    recorded-at-block: uint,
    clinical-notation: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32)),
    urgency-indicator: uint,
    validation-hash: uint
  }
)


;; Provider authority validation function
(define-private (validate-provider-authority (entry-sequence-id uint) (provider-identity principal))
  (let
    (
      (entry-info (map-get? clinical-documentation-store { entry-sequence-id: entry-sequence-id }))
    )
    (match entry-info
      record-data 
        (and 
          (is-eq (get authorizing-provider record-data) provider-identity)
          (is-some (map-get? provider-credential-store { provider-identity: provider-identity }))
        )
      false
    )
  )
)

;; Entry existence verification
(define-private (confirm-entry-exists (entry-sequence-id uint))
  (begin
    (asserts! (> entry-sequence-id u0) false)
    (is-some (map-get? clinical-documentation-store { entry-sequence-id: entry-sequence-id }))
  )
)

;; Category tag validator helper
(define-private (verify-tag-format (tag-element (string-ascii 32)))
  (and 
    (>= (len tag-element) u1)
    (<= (len tag-element) u32)
    (not (is-eq tag-element ""))
  )
)


;; Validation helper for urgency levels
(define-private (check-urgency-bounds (urgency-value uint))
  (and (>= urgency-value u1) (<= urgency-value u5))
)

;; Hash computation for data verification
(define-private (compute-verification-value (identifier-string (string-ascii 64)) (byte-count uint))
  (+ (len identifier-string) byte-count)
)

;; Time-sensitive permission checker
(define-private (check-active-authorization (entry-sequence-id uint) (accessor-identity principal))
  (let
    (
      (auth-record (map-get? authorization-matrix 
        { entry-sequence-id: entry-sequence-id, accessor-identity: accessor-identity }))
    )
    (match auth-record
      permission-info
        (and 
          (get access-enabled permission-info)
          (> (get validity-end-block permission-info) block-height)
        )
      false
    )
  )
)

;; Fold accumulator for tag validation
(define-private (tag-validation-folder (current-tag (string-ascii 32)) (valid-state bool))
  (and valid-state (verify-tag-format current-tag))
)

;; Data size calculator
(define-private (compute-entry-metrics (entry-sequence-id uint))
  (let
    (
      (entry-record (map-get? clinical-documentation-store { entry-sequence-id: entry-sequence-id }))
    )
    (match entry-record
      data-object (get content-byte-size data-object)
      u0
    )
  )
)

;; Public function for record creation
(define-public (register-clinical-documentation 
  (subject-identifier (string-ascii 64))
  (clinical-notation (string-ascii 128))
  (classification-tags (list 10 (string-ascii 32)))
  (urgency-indicator uint))
  (let
    (
      (next-sequence-id (+ (var-get registry-sequence-number) u1))
      (timestamp-block block-height)
      (total-byte-size (+ (len subject-identifier) (len clinical-notation)))
      (provider-record (map-get? provider-credential-store { provider-identity: tx-sender }))
    )
    ;; System state validation
    (asserts! (var-get network-operational-flag) ERR_OPERATION_REJECTED)
    (asserts! (not (var-get maintenance-lock-status)) ERR_OVERSEER_ACCESS_DENIED)
    (asserts! (is-some provider-record) ERR_PROVIDER_UNVERIFIED)

    ;; Subject identifier validation
    (asserts! (and (>= (len subject-identifier) u3) (<= (len subject-identifier) u64)) ERR_STRING_SIZE_INVALID)
    (asserts! (not (is-eq subject-identifier "")) ERR_STRING_SIZE_INVALID)

    ;; Clinical notation validation
    (asserts! (and (>= (len clinical-notation) u5) (<= (len clinical-notation) u128)) ERR_STRING_SIZE_INVALID)
    (asserts! (not (is-eq clinical-notation "")) ERR_STRING_SIZE_INVALID)

    ;; Classification validation
    (asserts! (> (len classification-tags) u0) ERR_CATEGORY_FORMAT_ERROR)
    (asserts! (fold tag-validation-folder classification-tags true) ERR_CATEGORY_FORMAT_ERROR)

    ;; Urgency validation
    (asserts! (check-urgency-bounds urgency-indicator) ERR_NUMBER_OUT_OF_RANGE)

    ;; Size limit enforcement
    (asserts! (<= total-byte-size u1000) ERR_NUMBER_OUT_OF_RANGE)

    ;; Log creation event
    (map-insert operation-history-log
      { transaction-sequence: next-sequence-id }
      {
        target-entry-id: next-sequence-id,
        action-descriptor: "RECORD_CREATION",
        actor-principal: tx-sender,
        action-block-height: timestamp-block,
        completion-status: true
      }
    )

    ;; Update sequence counter
    (var-set registry-sequence-number next-sequence-id)

    ;; Return operation result
    (ok next-sequence-id)
  )
)

;; Public function for emergency override
(define-public (activate-emergency-override 
  (entry-sequence-id uint) 
  (emergency-provider-identity principal)
  (emergency-reason (string-ascii 64))
  (access-duration-blocks uint))
  (let
    (
      (target-entry (unwrap! (map-get? clinical-documentation-store { entry-sequence-id: entry-sequence-id }) ERR_ENTRY_NOT_FOUND))
      (provider-credentials (unwrap! (map-get? provider-credential-store { provider-identity: emergency-provider-identity }) ERR_PROVIDER_UNVERIFIED))
      (current-block block-height)
      (expiry-block (+ block-height access-duration-blocks))
      (override-log-id (+ entry-sequence-id u3000000))
      (original-provider (get authorizing-provider target-entry))
    )
    ;; System availability checks
    (asserts! (var-get network-operational-flag) ERR_OPERATION_REJECTED)
    (asserts! (not (var-get maintenance-lock-status)) ERR_OVERSEER_ACCESS_DENIED)

    ;; Entry validation
    (asserts! (confirm-entry-exists entry-sequence-id) ERR_ENTRY_NOT_FOUND)

    ;; Provider credential validation
    (asserts! (get credential-active provider-credentials) ERR_PROVIDER_UNVERIFIED)
    (asserts! (> (get credential-valid-until provider-credentials) block-height) ERR_PROVIDER_UNVERIFIED)

    ;; Reason validation
    (asserts! (and (>= (len emergency-reason) u10) (<= (len emergency-reason) u64)) ERR_STRING_SIZE_INVALID)
    (asserts! (not (is-eq emergency-reason "")) ERR_STRING_SIZE_INVALID)

    ;; Duration validation
    (asserts! (and (>= access-duration-blocks u144) (<= access-duration-blocks u1440)) ERR_NUMBER_OUT_OF_RANGE)

    ;; Self-override prevention
    (asserts! (not (is-eq tx-sender original-provider)) ERR_AUTHORIZATION_FAILED)

    ;; Log override event
    (map-insert operation-history-log
      { transaction-sequence: override-log-id }
      {
        target-entry-id: entry-sequence-id,
        action-descriptor: "EMERGENCY_OVERRIDE",
        actor-principal: tx-sender,
        action-block-height: current-block,
        completion-status: true
      }
    )

    ;; Return override confirmation
    (ok {
      emergency-access-granted: true,
      authorized-medical-authority: emergency-provider-identity,
      access-expiration-block: expiry-block,
      original-responsible-authority: original-provider,
      emergency-timestamp: current-block,
      override-operation-id: override-log-id
    })
  )
)

;; Public function for authority transfer
(define-public (reassign-entry-authority (entry-sequence-id uint) (new-provider-identity principal))
  (let
    (
      (existing-entry (unwrap! (map-get? clinical-documentation-store { entry-sequence-id: entry-sequence-id }) ERR_ENTRY_NOT_FOUND))
      (transfer-block block-height)
    )
    ;; Validation checks
    (asserts! (confirm-entry-exists entry-sequence-id) ERR_ENTRY_NOT_FOUND)
    (asserts! (is-eq (get authorizing-provider existing-entry) tx-sender) ERR_AUTHORIZATION_FAILED)
    (asserts! (var-get network-operational-flag) ERR_OPERATION_REJECTED)

    ;; Update entry with new provider
    (map-set clinical-documentation-store
      { entry-sequence-id: entry-sequence-id }
      (merge existing-entry { authorizing-provider: new-provider-identity })
    )

    ;; Log transfer event
    (map-insert operation-history-log
      { transaction-sequence: (+ entry-sequence-id u1000000) }
      {
        target-entry-id: entry-sequence-id,
        action-descriptor: "CUSTODIANSHIP_TRANSFER",
        actor-principal: tx-sender,
        action-block-height: transfer-block,
        completion-status: true
      }
    )

    (ok true)
  )
)

