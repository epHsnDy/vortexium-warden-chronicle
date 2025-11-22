;; Vortexium-Warden-Chronicle
;; Provides ownership tracking, access delegation, and observation list functionality

;; Deployment authority stored as immutable reference
(define-constant VAULT_OPERATOR tx-sender)

;; Error definitions for transaction failure states
(define-constant ERR_ENTRY_NOT_FOUND (err u301))
(define-constant ERR_ENTRY_ALREADY_EXISTS (err u302))
(define-constant ERR_NAME_VALIDATION_FAILED (err u303))
(define-constant ERR_MAGNITUDE_OUT_OF_RANGE (err u304))
(define-constant ERR_CALLER_NOT_AUTHORIZED (err u305))
(define-constant ERR_SECTOR_VALIDATION_FAILED (err u306))
(define-constant ERR_OPERATION_NOT_ALLOWED (err u307))
(define-constant ERR_ACCESS_DENIED (err u308))
(define-constant ERR_TOKEN_MISMATCH (err u309))
(define-constant ERR_INVALID_RECIPIENT (err u310))
(define-constant ERR_ALREADY_OBSERVING (err u311))
(define-constant ERR_NOT_OBSERVING (err u312))

;; Counter for generating unique entry identifiers
(define-data-var entry-counter uint u0)

;; Storage structure for astronomical entity metadata
(define-map entity-vault
  { entry-key: uint }
  {
    designation: (string-ascii 64),
    holder-principal: principal,
    magnitude-index: uint,
    inscription-block: uint,
    sector-identifier: (string-ascii 32),
    summary-text: (string-ascii 128),
    attribute-tags: (list 10 (string-ascii 32))
  }
)

;; Access control mapping for entry visibility rights
(define-map visibility-rights
  { entry-key: uint, requester-principal: principal }
  { 
    access-granted: bool,
    issuer-principal: principal,
    issuance-block: uint
  }
)

;; Observation tracking for user interest lists
(define-map observation-registry
  { observer-principal: principal, observed-entry: uint }
  {
    observation-started: uint,
    observation-refreshed: uint
  }
)

;; Checks if an entry exists in the vault
(define-private (entry-exists-in-vault (key-value uint))
  (is-some (map-get? entity-vault { entry-key: key-value }))
)

;; Validates that caller is the entry holder
(define-private (caller-is-holder (key-value uint) (caller-addr principal))
  (match (map-get? entity-vault { entry-key: key-value })
    retrieved-entry (is-eq (get holder-principal retrieved-entry) caller-addr)
    false
  )
)

;; Checks if principal address is not the burn address
(define-private (principal-is-acceptable (target-addr principal))
  (not (is-eq target-addr 'ST000000000000000000002AMW42H))
)

;; Determines if requester has visibility access
(define-private (requester-has-access (key-value uint) (requester-addr principal))
  (match (map-get? visibility-rights { entry-key: key-value, requester-principal: requester-addr })
    retrieved-rights (get access-granted retrieved-rights)
    false
  )
)

;; Checks if user is observing an entry
(define-private (user-is-observing (key-value uint) (user-addr principal))
  (is-some (map-get? observation-registry { observer-principal: user-addr, observed-entry: key-value }))
)

;; Validates individual attribute tag format
(define-private (attribute-tag-is-valid (tag-content (string-ascii 32)))
  (and 
    (> (len tag-content) u0)
    (< (len tag-content) u33)
  )
)

;; Validates complete attribute tag collection
(define-private (attribute-collection-is-valid (tag-collection (list 10 (string-ascii 32))))
  (and
    (> (len tag-collection) u0)
    (<= (len tag-collection) u10)
    (is-eq (len (filter attribute-tag-is-valid tag-collection)) (len tag-collection))
  )
)

;; Registers a new astronomical entity in the vault
(define-public (inscribe-new-entity (designation-input (string-ascii 64)) (magnitude-input uint) (sector-input (string-ascii 32)) 
                                    (summary-input (string-ascii 128)) (attributes-input (list 10 (string-ascii 32))))
  (let
    (
      (upcoming-key (+ (var-get entry-counter) u1))
    )
    (asserts! (> (len designation-input) u0) ERR_NAME_VALIDATION_FAILED)
    (asserts! (< (len designation-input) u65) ERR_NAME_VALIDATION_FAILED)
    (asserts! (> magnitude-input u0) ERR_MAGNITUDE_OUT_OF_RANGE)
    (asserts! (< magnitude-input u1000000000) ERR_MAGNITUDE_OUT_OF_RANGE)
    (asserts! (> (len sector-input) u0) ERR_SECTOR_VALIDATION_FAILED)
    (asserts! (< (len sector-input) u33) ERR_SECTOR_VALIDATION_FAILED)
    (asserts! (> (len summary-input) u0) ERR_NAME_VALIDATION_FAILED)
    (asserts! (< (len summary-input) u129) ERR_NAME_VALIDATION_FAILED)
    (asserts! (attribute-collection-is-valid attributes-input) ERR_NAME_VALIDATION_FAILED)

    (map-insert entity-vault
      { entry-key: upcoming-key }
      {
        designation: designation-input,
        holder-principal: tx-sender,
        magnitude-index: magnitude-input,
        inscription-block: block-height,
        sector-identifier: sector-input,
        summary-text: summary-input,
        attribute-tags: attributes-input
      }
    )
    (map-insert visibility-rights
      { entry-key: upcoming-key, requester-principal: tx-sender }
      { 
        access-granted: true,
        issuer-principal: tx-sender,
        issuance-block: block-height
      }
    )
    (var-set entry-counter upcoming-key)
    (ok upcoming-key)
  )
)

;; Modifies existing entity metadata fields
(define-public (modify-entity-metadata (key-value uint) (updated-designation (string-ascii 64)) (updated-magnitude uint) 
                                       (updated-sector (string-ascii 32)) (updated-summary (string-ascii 128)) 
                                       (updated-attributes (list 10 (string-ascii 32))))
  (let
    (
      (retrieved-entry (unwrap! (map-get? entity-vault { entry-key: key-value }) ERR_ENTRY_NOT_FOUND))
    )
    (asserts! (entry-exists-in-vault key-value) ERR_ENTRY_NOT_FOUND)
    (asserts! (is-eq (get holder-principal retrieved-entry) tx-sender) ERR_CALLER_NOT_AUTHORIZED)
    (asserts! (> (len updated-designation) u0) ERR_NAME_VALIDATION_FAILED)
    (asserts! (< (len updated-designation) u65) ERR_NAME_VALIDATION_FAILED)
    (asserts! (> updated-magnitude u0) ERR_MAGNITUDE_OUT_OF_RANGE)
    (asserts! (< updated-magnitude u1000000000) ERR_MAGNITUDE_OUT_OF_RANGE)
    (asserts! (> (len updated-sector) u0) ERR_SECTOR_VALIDATION_FAILED)
    (asserts! (< (len updated-sector) u33) ERR_SECTOR_VALIDATION_FAILED)
    (asserts! (> (len updated-summary) u0) ERR_NAME_VALIDATION_FAILED)
    (asserts! (< (len updated-summary) u129) ERR_NAME_VALIDATION_FAILED)
    (asserts! (attribute-collection-is-valid updated-attributes) ERR_NAME_VALIDATION_FAILED)

    (map-set entity-vault
      { entry-key: key-value }
      (merge retrieved-entry { 
        designation: updated-designation, 
        magnitude-index: updated-magnitude, 
        sector-identifier: updated-sector, 
        summary-text: updated-summary, 
        attribute-tags: updated-attributes 
      })
    )
    (ok true)
  )
)

;; Transfers holder status to another principal
(define-public (reassign-holder-status (key-value uint) (incoming-holder principal))
  (let
    (
      (retrieved-entry (unwrap! (map-get? entity-vault { entry-key: key-value }) ERR_ENTRY_NOT_FOUND))
    )
    (asserts! (entry-exists-in-vault key-value) ERR_ENTRY_NOT_FOUND)
    (asserts! (caller-is-holder key-value tx-sender) ERR_CALLER_NOT_AUTHORIZED)
    (asserts! (not (is-eq incoming-holder tx-sender)) ERR_TOKEN_MISMATCH)
    (asserts! (principal-is-acceptable incoming-holder) ERR_INVALID_RECIPIENT)

    (map-set entity-vault
      { entry-key: key-value }
      (merge retrieved-entry { holder-principal: incoming-holder })
    )
    (map-set visibility-rights
      { entry-key: key-value, requester-principal: incoming-holder }
      {
        access-granted: true,
        issuer-principal: tx-sender,
        issuance-block: block-height
      }
    )
    (ok true)
  )
)

;; Issues visibility access to specified principal
(define-public (issue-visibility-access (key-value uint) (beneficiary-addr principal))
  (let
    (
      (retrieved-entry (unwrap! (map-get? entity-vault { entry-key: key-value }) ERR_ENTRY_NOT_FOUND))
    )
    (asserts! (entry-exists-in-vault key-value) ERR_ENTRY_NOT_FOUND)
    (asserts! (caller-is-holder key-value tx-sender) ERR_CALLER_NOT_AUTHORIZED)
    (asserts! (not (is-eq beneficiary-addr tx-sender)) ERR_TOKEN_MISMATCH)

    (map-set visibility-rights
      { entry-key: key-value, requester-principal: beneficiary-addr }
      { 
        access-granted: true,
        issuer-principal: tx-sender,
        issuance-block: block-height
      }
    )
    (ok true)
  )
)

;; Removes visibility access from specified principal
(define-public (withdraw-visibility-access (key-value uint) (target-addr principal))
  (let
    (
      (retrieved-entry (unwrap! (map-get? entity-vault { entry-key: key-value }) ERR_ENTRY_NOT_FOUND))
      (retrieved-rights (unwrap! (map-get? visibility-rights { entry-key: key-value, requester-principal: target-addr }) ERR_CALLER_NOT_AUTHORIZED))
    )
    (asserts! (entry-exists-in-vault key-value) ERR_ENTRY_NOT_FOUND)
    (asserts! (caller-is-holder key-value tx-sender) ERR_CALLER_NOT_AUTHORIZED)
    (asserts! (not (is-eq target-addr tx-sender)) ERR_TOKEN_MISMATCH)

    (map-delete visibility-rights { entry-key: key-value, requester-principal: target-addr })
    (if (user-is-observing key-value target-addr)
      (map-delete observation-registry { observer-principal: target-addr, observed-entry: key-value })
      true
    )
    (ok true)
  )
)

;; Adds entry to personal observation list
(define-public (begin-observation (key-value uint))
  (let
    (
      (retrieved-entry (unwrap! (map-get? entity-vault { entry-key: key-value }) ERR_ENTRY_NOT_FOUND))
    )
    (asserts! (entry-exists-in-vault key-value) ERR_ENTRY_NOT_FOUND)
    (asserts! (requester-has-access key-value tx-sender) ERR_ACCESS_DENIED)
    (asserts! (not (user-is-observing key-value tx-sender)) ERR_ALREADY_OBSERVING)

    (map-insert observation-registry
      { observer-principal: tx-sender, observed-entry: key-value }
      {
        observation-started: block-height,
        observation-refreshed: block-height
      }
    )
    (ok true)
  )
)

;; Validates entry data consistency and format
(define-public (confirm-entry-consistency (key-value uint))
  (let
    (
      (retrieved-entry (unwrap! (map-get? entity-vault { entry-key: key-value }) ERR_ENTRY_NOT_FOUND))
      (holder-rights (map-get? visibility-rights { entry-key: key-value, requester-principal: (get holder-principal retrieved-entry) }))
    )
    (asserts! (entry-exists-in-vault key-value) ERR_ENTRY_NOT_FOUND)
    (asserts! (caller-is-holder key-value tx-sender) ERR_CALLER_NOT_AUTHORIZED)
    (asserts! (is-some holder-rights) ERR_ACCESS_DENIED)
    (asserts! (and (> (len (get designation retrieved-entry)) u0) (< (len (get designation retrieved-entry)) u65)) ERR_NAME_VALIDATION_FAILED)
    (asserts! (and (> (get magnitude-index retrieved-entry) u0) (< (get magnitude-index retrieved-entry) u1000000000)) ERR_MAGNITUDE_OUT_OF_RANGE)
    (asserts! (and (> (len (get sector-identifier retrieved-entry)) u0) (< (len (get sector-identifier retrieved-entry)) u33)) ERR_SECTOR_VALIDATION_FAILED)
    (asserts! (and (> (len (get summary-text retrieved-entry)) u0) (< (len (get summary-text retrieved-entry)) u129)) ERR_NAME_VALIDATION_FAILED)
    (asserts! (attribute-collection-is-valid (get attribute-tags retrieved-entry)) ERR_NAME_VALIDATION_FAILED)
    (ok true)
  )
)

;; Processes multi-factor verification for secure operations
(define-public (process-verification-challenge (key-value uint) (challenge-code uint) (operation-type (string-ascii 32)))
  (let
    (
      (retrieved-entry (unwrap! (map-get? entity-vault { entry-key: key-value }) ERR_ENTRY_NOT_FOUND))
      (retrieved-rights (unwrap! (map-get? visibility-rights { entry-key: key-value, requester-principal: tx-sender }) ERR_ACCESS_DENIED))
      (computed-hash (+ key-value block-height (get magnitude-index retrieved-entry)))
    )
    (asserts! (entry-exists-in-vault key-value) ERR_ENTRY_NOT_FOUND)
    (asserts! (requester-has-access key-value tx-sender) ERR_ACCESS_DENIED)
    (asserts! (> (len operation-type) u0) ERR_NAME_VALIDATION_FAILED)
    (asserts! (< (len operation-type) u33) ERR_NAME_VALIDATION_FAILED)
    (asserts! (> challenge-code u0) ERR_TOKEN_MISMATCH)
    (asserts! (is-eq (mod computed-hash u1000) (mod challenge-code u1000)) ERR_TOKEN_MISMATCH)

    (map-set visibility-rights
      { entry-key: key-value, requester-principal: tx-sender }
      (merge retrieved-rights { issuance-block: block-height })
    )
    (ok computed-hash)
  )
)

;; Records activity log entries for tracking purposes
(define-public (record-activity-log (key-value uint) (activity-category (string-ascii 32)) (activity-details (string-ascii 96)))
  (let
    (
      (retrieved-entry (unwrap! (map-get? entity-vault { entry-key: key-value }) ERR_ENTRY_NOT_FOUND))
    )
    (asserts! (entry-exists-in-vault key-value) ERR_ENTRY_NOT_FOUND)
    (asserts! (requester-has-access key-value tx-sender) ERR_ACCESS_DENIED)
    (asserts! (> (len activity-category) u0) ERR_NAME_VALIDATION_FAILED)
    (asserts! (< (len activity-category) u33) ERR_NAME_VALIDATION_FAILED)
    (asserts! (> (len activity-details) u0) ERR_NAME_VALIDATION_FAILED)
    (asserts! (< (len activity-details) u97) ERR_NAME_VALIDATION_FAILED)

    (map-set visibility-rights
      { entry-key: key-value, requester-principal: tx-sender }
      { 
        access-granted: true,
        issuer-principal: tx-sender,
        issuance-block: block-height
      }
    )
    (ok block-height)
  )
)

;; Administrative override for holder reassignment in critical situations
(define-public (operator-override-holder (key-value uint) (replacement-holder principal) (justification-text (string-ascii 64)))
  (let
    (
      (retrieved-entry (unwrap! (map-get? entity-vault { entry-key: key-value }) ERR_ENTRY_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender VAULT_OPERATOR) ERR_CALLER_NOT_AUTHORIZED)
    (asserts! (entry-exists-in-vault key-value) ERR_ENTRY_NOT_FOUND)
    (asserts! (principal-is-acceptable replacement-holder) ERR_INVALID_RECIPIENT)
    (asserts! (> (len justification-text) u0) ERR_NAME_VALIDATION_FAILED)
    (asserts! (< (len justification-text) u65) ERR_NAME_VALIDATION_FAILED)
    (asserts! (not (is-eq replacement-holder (get holder-principal retrieved-entry))) ERR_TOKEN_MISMATCH)

    (map-set entity-vault
      { entry-key: key-value }
      (merge retrieved-entry { holder-principal: replacement-holder })
    )
    (map-set visibility-rights
      { entry-key: key-value, requester-principal: replacement-holder }
      {
        access-granted: true,
        issuer-principal: VAULT_OPERATOR,
        issuance-block: block-height
      }
    )
    (ok true)
  )
)

;; Retrieves current access status for specified principal
(define-read-only (retrieve-access-status (key-value uint) (query-addr principal))
  (ok (requester-has-access key-value query-addr))
)

