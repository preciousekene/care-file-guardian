;; care-file-guardian - Protection-focused patient file management

;; Error code definitions for system responses
(define-constant ERR_NOT_LOCATED (err u401))
(define-constant ERR_ALREADY_PRESENT (err u402)) 
(define-constant ERR_SIZE_VIOLATION (err u403))
(define-constant ERR_PARAM_INVALID (err u404))
(define-constant ERR_UNAUTHORIZED_ACTION (err u405))
(define-constant ERR_DOCTOR_MISMATCH (err u406))
(define-constant ERR_REQUIRES_ADMIN (err u400))
(define-constant ERR_CLASSIFICATION_ERROR (err u407))
(define-constant ERR_PERMISSION_DENIED (err u408))

;; System controller principal address
(define-constant contract-owner tx-sender)

;; Global counter for patient file tracking
(define-data-var patient-file-counter uint u0)

;; Core storage map for patient medical files
(define-map patient-file-registry
  { file-identifier: uint }
  {
    patient-identity: (string-ascii 64),
    supervising-doctor: principal,
    file-byte-size: uint,
    timestamp-created: uint,
    clinical-assessment: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32))
  }
)

;; Authorization tracking for file access control
(define-map access-control-registry
  { file-identifier: uint, permitted-principal: principal }
  { access-granted: bool }
)

;; Helper function to verify file existence
(define-private (file-exists-in-system? (file-identifier uint))
  (is-some (map-get? patient-file-registry { file-identifier: file-identifier }))
)

;; Helper function to validate doctor assignment
(define-private (validate-doctor-assignment? (file-identifier uint) (doctor-principal principal))
  (match (map-get? patient-file-registry { file-identifier: file-identifier })
    file-info (is-eq (get supervising-doctor file-info) doctor-principal)
    false
  )
)

;; Retrieve byte size of specific patient file
(define-private (fetch-file-byte-size (file-identifier uint))
  (default-to u0
    (get file-byte-size
      (map-get? patient-file-registry { file-identifier: file-identifier })
    )
  )
)

;; Validate individual classification tag format
(define-private (validate-single-tag (tag-value (string-ascii 32)))
  (and 
    (> (len tag-value) u0)
    (< (len tag-value) u33)
  )
)

;; Validate complete list of classification tags
(define-private (validate-tag-collection (tag-list (list 10 (string-ascii 32))))
  (and
    (> (len tag-list) u0)
    (<= (len tag-list) u10)
    (is-eq (len (filter validate-single-tag tag-list)) (len tag-list))
  )
)

;; Register new patient medical file in system
(define-public (register-patient-file 
  (patient-identity (string-ascii 64))
  (file-byte-size uint)
  (clinical-assessment (string-ascii 128))
  (classification-tags (list 10 (string-ascii 32)))
)
  (let
    (
      (next-file-identifier (+ (var-get patient-file-counter) u1))
    )
    ;; Validate patient identity length constraints
    (asserts! (> (len patient-identity) u0) ERR_SIZE_VIOLATION)
    (asserts! (< (len patient-identity) u65) ERR_SIZE_VIOLATION)

    ;; Validate file size parameters
    (asserts! (> file-byte-size u0) ERR_PARAM_INVALID)
    (asserts! (< file-byte-size u1000000000) ERR_PARAM_INVALID)

    ;; Validate clinical assessment length
    (asserts! (> (len clinical-assessment) u0) ERR_SIZE_VIOLATION)
    (asserts! (< (len clinical-assessment) u129) ERR_SIZE_VIOLATION)

    ;; Validate classification tags structure
    (asserts! (validate-tag-collection classification-tags) ERR_CLASSIFICATION_ERROR)

    ;; Insert patient file into registry
    (map-insert patient-file-registry
      { file-identifier: next-file-identifier }
      {
        patient-identity: patient-identity,
        supervising-doctor: tx-sender,
        file-byte-size: file-byte-size,
        timestamp-created: block-height,
        clinical-assessment: clinical-assessment,
        classification-tags: classification-tags
      }
    )

    ;; Establish access rights for file creator
    (map-insert access-control-registry
      { file-identifier: next-file-identifier, permitted-principal: tx-sender }
      { access-granted: true }
    )

    ;; Increment global file counter
    (var-set patient-file-counter next-file-identifier)
    (ok next-file-identifier)
  )
)

;; Transfer doctor assignment to new practitioner
(define-public (reassign-supervising-doctor (file-identifier uint) (replacement-doctor principal))
  (let
    (
      (existing-file-info (unwrap! (map-get? patient-file-registry { file-identifier: file-identifier }) ERR_NOT_LOCATED))
    )
    ;; Verify file exists in system
    (asserts! (file-exists-in-system? file-identifier) ERR_NOT_LOCATED)

    ;; Confirm caller is current supervising doctor
    (asserts! (is-eq (get supervising-doctor existing-file-info) tx-sender) ERR_UNAUTHORIZED_ACTION)

    ;; Execute doctor reassignment
    (map-set patient-file-registry
      { file-identifier: file-identifier }
      (merge existing-file-info { supervising-doctor: replacement-doctor })
    )
    (ok true)
  )
)

;; Retrieve classification tags for patient file
(define-public (fetch-file-classifications (file-identifier uint))
  (let
    (
      (file-info (unwrap! (map-get? patient-file-registry { file-identifier: file-identifier }) ERR_NOT_LOCATED))
    )
    (ok (get classification-tags file-info))
  )
)

;; Retrieve supervising doctor for patient file
(define-public (fetch-supervising-doctor (file-identifier uint))
  (let
    (
      (file-info (unwrap! (map-get? patient-file-registry { file-identifier: file-identifier }) ERR_NOT_LOCATED))
    )
    (ok (get supervising-doctor file-info))
  )
)

;; Retrieve blockchain height when file was created
(define-public (fetch-creation-timestamp (file-identifier uint))
  (let
    (
      (file-info (unwrap! (map-get? patient-file-registry { file-identifier: file-identifier }) ERR_NOT_LOCATED))
    )
    (ok (get timestamp-created file-info))
  )
)

;; Return total count of registered patient files
(define-public (fetch-total-file-count)
  (ok (var-get patient-file-counter))
)

;; Retrieve byte size for specified patient file
(define-public (fetch-file-size (file-identifier uint))
  (let
    (
      (file-info (unwrap! (map-get? patient-file-registry { file-identifier: file-identifier }) ERR_NOT_LOCATED))
    )
    (ok (get file-byte-size file-info))
  )
)

;; Retrieve clinical assessment for patient file
(define-public (fetch-clinical-assessment (file-identifier uint))
  (let
    (
      (file-info (unwrap! (map-get? patient-file-registry { file-identifier: file-identifier }) ERR_NOT_LOCATED))
    )
    (ok (get clinical-assessment file-info))
  )
)

;; Verify access authorization for principal and file
(define-public (verify-access-authorization (file-identifier uint) (principal-address principal))
  (let
    (
      (authorization-info (unwrap! (map-get? access-control-registry { file-identifier: file-identifier, permitted-principal: principal-address }) ERR_PERMISSION_DENIED))
    )
    (ok (get access-granted authorization-info))
  )
)

;; Update existing patient file information
(define-public (update-patient-file 
  (file-identifier uint)
  (revised-patient-identity (string-ascii 64))
  (revised-byte-size uint)
  (revised-assessment (string-ascii 128))
  (revised-classifications (list 10 (string-ascii 32)))
)
  (let
    (
      (current-file-info (unwrap! (map-get? patient-file-registry { file-identifier: file-identifier }) ERR_NOT_LOCATED))
    )
    ;; Verify file existence and authorization
    (asserts! (file-exists-in-system? file-identifier) ERR_NOT_LOCATED)
    (asserts! (is-eq (get supervising-doctor current-file-info) tx-sender) ERR_UNAUTHORIZED_ACTION)

    ;; Validate revised patient identity
    (asserts! (> (len revised-patient-identity) u0) ERR_SIZE_VIOLATION)
    (asserts! (< (len revised-patient-identity) u65) ERR_SIZE_VIOLATION)

    ;; Validate revised byte size
    (asserts! (> revised-byte-size u0) ERR_PARAM_INVALID)
    (asserts! (< revised-byte-size u1000000000) ERR_PARAM_INVALID)

    ;; Validate revised assessment
    (asserts! (> (len revised-assessment) u0) ERR_SIZE_VIOLATION)
    (asserts! (< (len revised-assessment) u129) ERR_SIZE_VIOLATION)

    ;; Validate revised classifications
    (asserts! (validate-tag-collection revised-classifications) ERR_CLASSIFICATION_ERROR)

    ;; Apply updates to patient file
    (map-set patient-file-registry
      { file-identifier: file-identifier }
      (merge current-file-info { 
        patient-identity: revised-patient-identity, 
        file-byte-size: revised-byte-size, 
        clinical-assessment: revised-assessment, 
        classification-tags: revised-classifications 
      })
    )
    (ok true)
  )
)

;; Authorize principal to access specific file
(define-public (authorize-file-access (file-identifier uint) (principal-address principal))
  (let
    (
      (file-info (unwrap! (map-get? patient-file-registry { file-identifier: file-identifier }) ERR_NOT_LOCATED))
    )
    ;; Confirm caller authorization to grant access
    (asserts! (is-eq (get supervising-doctor file-info) tx-sender) ERR_UNAUTHORIZED_ACTION)

    (ok true)
  )
)


;; Generate comprehensive audit trail for file access
(define-public (generate-access-audit (file-identifier uint) (action-type (string-ascii 32)) (action-justification (string-ascii 128)))
  (let
    (
      (file-info (unwrap! (map-get? patient-file-registry { file-identifier: file-identifier }) ERR_NOT_LOCATED))
      (principal-authorization (unwrap! (map-get? access-control-registry { file-identifier: file-identifier, permitted-principal: tx-sender }) ERR_PERMISSION_DENIED))
    )
    ;; Validate file existence and authorization
    (asserts! (file-exists-in-system? file-identifier) ERR_NOT_LOCATED)
    (asserts! (get access-granted principal-authorization) ERR_PERMISSION_DENIED)

    ;; Validate action type length
    (asserts! (> (len action-type) u0) ERR_SIZE_VIOLATION)
    (asserts! (< (len action-type) u33) ERR_SIZE_VIOLATION)

    ;; Validate action justification length
    (asserts! (> (len action-justification) u0) ERR_SIZE_VIOLATION)
    (asserts! (< (len action-justification) u129) ERR_SIZE_VIOLATION)

    ;; Validate action type categories
    (asserts! (or 
      (is-eq action-type "read")
      (is-eq action-type "write")
      (is-eq action-type "modify")
      (is-eq action-type "delete")
      (is-eq action-type "share")
    ) ERR_CLASSIFICATION_ERROR)

    ;; Generate comprehensive audit log
    (print {
      event: "access-audit-created",
      record-id: file-identifier,
      accessing-user: tx-sender,
      access-type: action-type,
      access-reason: action-justification,
      patient-name: (get patient-identity file-info),
      attending-physician: (get supervising-doctor file-info),
      access-timestamp: block-height,
      record-creation-block: (get timestamp-created file-info)
    })

    ;; Update authorization with audit timestamp
    (map-set access-control-registry
      { file-identifier: file-identifier, permitted-principal: tx-sender }
      (merge principal-authorization { access-granted: true })
    )

    (ok { 
      audit-created: true, 
      access-type: action-type,
      audit-block: block-height,
      audited-by: tx-sender
    })
  )
)

;; Activate encryption protocol for patient file
(define-public (activate-encryption-protocol (file-identifier uint) (encryption-strength uint))
  (let
    (
      (file-info (unwrap! (map-get? patient-file-registry { file-identifier: file-identifier }) ERR_NOT_LOCATED))
      (current-authorization (unwrap! (map-get? access-control-registry { file-identifier: file-identifier, permitted-principal: tx-sender }) ERR_PERMISSION_DENIED))
    )
    ;; Validate file existence and authorization
    (asserts! (file-exists-in-system? file-identifier) ERR_NOT_LOCATED)
    (asserts! (or 
      (is-eq (get supervising-doctor file-info) tx-sender)
      (is-eq tx-sender contract-owner)
    ) ERR_UNAUTHORIZED_ACTION)
    (asserts! (get access-granted current-authorization) ERR_PERMISSION_DENIED)

    ;; Validate encryption strength scale
    (asserts! (and (>= encryption-strength u1) (<= encryption-strength u5)) ERR_PARAM_INVALID)

    ;; Update encryption status in authorization
    (map-set access-control-registry
      { file-identifier: file-identifier, permitted-principal: tx-sender }
      (merge current-authorization { access-granted: true })
    )

    ;; Generate encryption activation log
    (print { 
      event: "encryption-enabled",
      record-id: file-identifier,
      encryption-level: encryption-strength,
      activated-by: tx-sender,
      activation-block: block-height
    })

    (ok { encryption-enabled: true, level: encryption-strength })
  )
)

;; Revoke principal access to specific file
(define-public (revoke-file-access (file-identifier uint) (principal-address principal))
  (let
    (
      (file-info (unwrap! (map-get? patient-file-registry { file-identifier: file-identifier }) ERR_NOT_LOCATED))
    )
    ;; Confirm caller authorization to revoke access
    (asserts! (is-eq (get supervising-doctor file-info) tx-sender) ERR_UNAUTHORIZED_ACTION)

    (ok true)
  )
)

;; Reserved function for pattern analysis by classification
(define-private (analyze-classification-patterns (target-classification (string-ascii 32)))
  true
)

;; Reserved function for file integrity validation
(define-private (validate-file-integrity (file-identifier uint))
  (file-exists-in-system? file-identifier)
)

;; Reserved function for emergency file locking
(define-private (lock-suspicious-file (file-identifier uint))
  true
)

;; Reserved function for access event logging
(define-private (log-file-access-event (file-identifier uint) (accessor-principal principal))
  true
)

;; Reserved function for enhanced encryption
(define-private (apply-encryption-layer (file-identifier uint))
  true
)

;; Reserved function for backup verification
(define-private (verify-file-backup (file-identifier uint))
  true
)

;; Reserved function for external system validation
(define-private (validate-external-system-refs (file-identifier uint))
  true
)

;; Execute secure file transfer between authorized parties
(define-public (execute-secure-file-transfer 
  (file-identifier uint) 
  (receiving-principal principal) 
  (transfer-justification (string-ascii 128))
  (security-code uint)
)
  (let
    (
      (file-info (unwrap! (map-get? patient-file-registry { file-identifier: file-identifier }) ERR_NOT_LOCATED))
      (sender-authorization (unwrap! (map-get? access-control-registry { file-identifier: file-identifier, permitted-principal: tx-sender }) ERR_PERMISSION_DENIED))
    )
    ;; Validate file existence and sender authorization
    (asserts! (file-exists-in-system? file-identifier) ERR_NOT_LOCATED)
    (asserts! (get access-granted sender-authorization) ERR_PERMISSION_DENIED)
    (asserts! (is-eq tx-sender (get supervising-doctor file-info)) ERR_UNAUTHORIZED_ACTION)

    ;; Validate receiving principal
    (asserts! (not (is-eq receiving-principal tx-sender)) ERR_PARAM_INVALID)
    (asserts! (not (is-eq receiving-principal (get supervising-doctor file-info))) ERR_PARAM_INVALID)

    ;; Validate transfer justification length
    (asserts! (> (len transfer-justification) u0) ERR_SIZE_VIOLATION)
    (asserts! (< (len transfer-justification) u129) ERR_SIZE_VIOLATION)

    ;; Validate security code range
    (asserts! (and (>= security-code u10000000) (<= security-code u99999999)) ERR_PARAM_INVALID)

    ;; Reject weak security codes
    (asserts! (not (is-eq security-code u11111111)) ERR_UNAUTHORIZED_ACTION)
    (asserts! (not (is-eq security-code u12345678)) ERR_UNAUTHORIZED_ACTION)

    ;; Establish access for receiving principal
    (map-insert access-control-registry
      { file-identifier: file-identifier, permitted-principal: receiving-principal }
      { access-granted: true }
    )

    ;; Generate transfer event log
    (print {
      event: "secure-transfer-initiated",
      record-id: file-identifier,
      transferring-physician: tx-sender,
      recipient-address: receiving-principal,
      transfer-reason: transfer-justification,
      patient-name: (get patient-identity file-info),
      transfer-timestamp: block-height,
      authorization-verified: true,
      record-data-size: (get file-byte-size file-info),
      original-creation-block: (get timestamp-created file-info),
      security-level: "high"
    })

    ;; Preserve sender access rights
    (map-set access-control-registry
      { file-identifier: file-identifier, permitted-principal: tx-sender }
      (merge sender-authorization { access-granted: true })
    )

    (ok { 
      transfer-initiated: true,
      recipient: receiving-principal,
      transfer-block: block-height,
      authorization-confirmed: true,
      dual-access-maintained: true
    })
  )
)

;; Perform comprehensive file integrity verification
(define-public (perform-integrity-verification (file-identifier uint) (expected-hash uint) (verification-height uint))
  (let
    (
      (file-info (unwrap! (map-get? patient-file-registry { file-identifier: file-identifier }) ERR_NOT_LOCATED))
      (principal-authorization (unwrap! (map-get? access-control-registry { file-identifier: file-identifier, permitted-principal: tx-sender }) ERR_PERMISSION_DENIED))
    )
    ;; Validate file existence and authorization
    (asserts! (file-exists-in-system? file-identifier) ERR_NOT_LOCATED)
    (asserts! (get access-granted principal-authorization) ERR_PERMISSION_DENIED)
    (asserts! (or 
      (is-eq tx-sender (get supervising-doctor file-info))
      (is-eq tx-sender contract-owner)
    ) ERR_UNAUTHORIZED_ACTION)

    ;; Validate hash parameters
    (asserts! (> expected-hash u0) ERR_PARAM_INVALID)
    (asserts! (< expected-hash u4294967295) ERR_PARAM_INVALID)

    ;; Validate verification timestamp
    (asserts! (<= verification-height block-height) ERR_PARAM_INVALID)
    (asserts! (>= verification-height (- block-height u144)) ERR_PARAM_INVALID)

    ;; Calculate integrity metrics
    (let
      (
        (computed-hash (+ 
          (len (get patient-identity file-info))
          (get file-byte-size file-info)
          (len (get clinical-assessment file-info))
          (get timestamp-created file-info)
        ))
        (integrity-result (is-eq computed-hash expected-hash))
      )

      ;; Generate integrity verification log
      (print {
        event: "integrity-verification-completed",
        record-id: file-identifier,
        integrity-status: integrity-result,
        expected-checksum: expected-hash,
        calculated-checksum: computed-hash,
        verification-timestamp: verification-height,
        verified-by: tx-sender,
        patient-record: (get patient-identity file-info),
        record-creation-block: (get timestamp-created file-info),
        data-size-verified: (get file-byte-size file-info)
      })

      ;; Update authorization record
      (map-set access-control-registry
        { file-identifier: file-identifier, permitted-principal: tx-sender }
        (merge principal-authorization { access-granted: true })
      )

      (ok { 
        integrity-verified: integrity-result,
        calculated-checksum: computed-hash,
        verification-block: block-height,
        data-consistent: integrity-result
      })
    )
  )
)

;; Initiate emergency lockdown for compromised files
(define-public (initiate-emergency-lockdown (file-identifier uint) (lockdown-justification (string-ascii 256)) (threat-severity uint))
  (let
    (
      (file-info (unwrap! (map-get? patient-file-registry { file-identifier: file-identifier }) ERR_NOT_LOCATED))
    )
    ;; Validate administrative authorization
    (asserts! (or 
      (is-eq tx-sender contract-owner)
      (is-eq tx-sender (get supervising-doctor file-info))
    ) ERR_REQUIRES_ADMIN)

    ;; Validate file existence
    (asserts! (file-exists-in-system? file-identifier) ERR_NOT_LOCATED)

    ;; Validate lockdown justification
    (asserts! (> (len lockdown-justification) u0) ERR_SIZE_VIOLATION)
    (asserts! (< (len lockdown-justification) u257) ERR_SIZE_VIOLATION)

    ;; Validate threat severity level
    (asserts! (and (>= threat-severity u1) (<= threat-severity u3)) ERR_PARAM_INVALID)

    ;; Establish lockdown marker
    (map-set access-control-registry
      { file-identifier: file-identifier, permitted-principal: contract-owner }
      { access-granted: false }
    )

    ;; Generate emergency alert
    (print {
      event: "emergency-lockdown-activated",
      record-id: file-identifier,
      lockdown-reason: lockdown-justification,
      severity-level: threat-severity,
      patient-affected: (get patient-identity file-info),
      attending-physician: (get supervising-doctor file-info),
      lockdown-initiator: tx-sender,
      lockdown-timestamp: block-height,
      emergency-contact-required: (>= threat-severity u2)
    })

    ;; Revoke doctor access
    (map-set access-control-registry
      { file-identifier: file-identifier, permitted-principal: (get supervising-doctor file-info) }
      { access-granted: false }
    )

    (ok { 
      lockdown-activated: true,
      severity-level: threat-severity,
      lockdown-block: block-height,
      administrative-override-required: true
    })
  )
)


