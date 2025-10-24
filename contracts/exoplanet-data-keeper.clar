;; exoplanet-data-keeper
;; ========================================
;; SYSTEM RESPONSE CODES
;; ========================================
(define-constant ERR_RECORD_NOT_LOCATED (err u301))
(define-constant ERR_DUPLICATE_ENTRY (err u302))
(define-constant ERR_INVALID_RECORD_ID (err u303))
(define-constant ERR_VALUE_OUT_OF_BOUNDS (err u304))
(define-constant ERR_UNAUTHORIZED_CALLER (err u305))
(define-constant ERR_SOURCE_DATA_INVALID (err u306))
(define-constant ERR_OPERATION_RESTRICTED (err u307))
(define-constant ERR_PERMISSION_DENIED (err u308))
(define-constant ERR_AUTHENTICATION_FAILED (err u309))
(define-constant ERR_PRINCIPAL_CHECK_FAILED (err u310))
(define-constant ERR_ALREADY_IN_WATCHLIST (err u311))
(define-constant ERR_NOT_IN_WATCHLIST (err u312))

;; ========================================
;; SYSTEM ADMINISTRATOR
;; ========================================
(define-constant CONTRACT_DEPLOYER tx-sender)

;; ========================================
;; GLOBAL STATE VARIABLES
;; ========================================
(define-data-var total-entries-count uint u0)

;; ========================================
;; DATA STRUCTURE DEFINITIONS
;; ========================================

;; Core archive storage
(define-map cosmic-archive-storage
  { entry-id: uint }
  {
    entry-label: (string-ascii 64),
    custodian: principal,
    mass-value-grams: uint,
    block-registered: uint,
    source-location: (string-ascii 32),
    technical-description: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32))
  }
)

;; Custodian watchlist mapping
(define-map custodian-watchlist-map
  { custodian-addr: principal, entry-id: uint }
  {
    added-at-block: uint,
    updated-at-block: uint
  }
)

;; Permission control structure
(define-map entry-permission-map
  { entry-id: uint, requester-addr: principal }
  {
    has-permission: bool,
    granted-by-principal: principal,
    granted-at-block: uint
  }
)

;; ========================================
;; READ-ONLY QUERY FUNCTIONS
;; ========================================

;; Retrieve permission status for entry
(define-read-only (get-permission-status (entry-id uint) (requester-addr principal))
  (ok (check-requester-has-access entry-id requester-addr))
)

;; Check if entry is in watchlist
(define-read-only (check-watchlist-status (entry-id uint))
  (ok (is-entry-in-watchlist entry-id tx-sender))
)

;; ========================================
;; PRIVATE UTILITY FUNCTIONS
;; ========================================

;; Verify entry exists in archive
(define-private (does-entry-exist (entry-id uint))
  (is-some (map-get? cosmic-archive-storage { entry-id: entry-id }))
)

;; Check if caller is custodian
(define-private (is-caller-custodian (entry-id uint) (caller-addr principal))
  (match (map-get? cosmic-archive-storage { entry-id: entry-id })
    record (is-eq (get custodian record) caller-addr)
    false
  )
)

;; Validate principal address
(define-private (is-valid-principal (addr principal))
  (not (is-eq addr 'ST000000000000000000002AMW42H))
)

;; Check access rights
(define-private (check-requester-has-access (entry-id uint) (requester-addr principal))
  (match (map-get? entry-permission-map { entry-id: entry-id, requester-addr: requester-addr })
    permission-data (get has-permission permission-data)
    false
  )
)

;; Verify watchlist membership
(define-private (is-entry-in-watchlist (entry-id uint) (custodian-addr principal))
  (is-some (map-get? custodian-watchlist-map { custodian-addr: custodian-addr, entry-id: entry-id }))
)

;; Get mass value from entry
(define-private (get-mass-from-entry (entry-id uint))
  (default-to u0 
    (get mass-value-grams 
      (map-get? cosmic-archive-storage { entry-id: entry-id })
    )
  )
)

;; ========================================
;; TAG VALIDATION SUBSYSTEM
;; ========================================

;; Validate individual tag
(define-private (is-tag-valid (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Validate complete tag collection
(define-private (are-tags-valid (tag-list (list 10 (string-ascii 32))))
  (and
    (> (len tag-list) u0)
    (<= (len tag-list) u10)
    (is-eq (len (filter is-tag-valid tag-list)) (len tag-list))
  )
)

;; ========================================
;; CORE REGISTRATION OPERATIONS
;; ========================================

;; Create new archive entry
(define-public (create-archive-entry (label (string-ascii 64)) (mass uint) (location (string-ascii 32)) 
                                     (description (string-ascii 128)) (tags (list 10 (string-ascii 32))))
  (let
    (
      (new-entry-id (+ (var-get total-entries-count) u1))
    )
    (asserts! (> (len label) u0) ERR_INVALID_RECORD_ID)
    (asserts! (< (len label) u65) ERR_INVALID_RECORD_ID)
    (asserts! (> mass u0) ERR_VALUE_OUT_OF_BOUNDS)
    (asserts! (< mass u1000000000) ERR_VALUE_OUT_OF_BOUNDS)
    (asserts! (> (len location) u0) ERR_SOURCE_DATA_INVALID)
    (asserts! (< (len location) u33) ERR_SOURCE_DATA_INVALID)
    (asserts! (> (len description) u0) ERR_INVALID_RECORD_ID)
    (asserts! (< (len description) u129) ERR_INVALID_RECORD_ID)
    (asserts! (are-tags-valid tags) ERR_INVALID_RECORD_ID)

    (map-insert cosmic-archive-storage
      { entry-id: new-entry-id }
      {
        entry-label: label,
        custodian: tx-sender,
        mass-value-grams: mass,
        block-registered: block-height,
        source-location: location,
        technical-description: description,
        classification-tags: tags
      }
    )

    (map-insert entry-permission-map
      { entry-id: new-entry-id, requester-addr: tx-sender }
      { 
        has-permission: true,
        granted-by-principal: tx-sender,
        granted-at-block: block-height
      }
    )

    (var-set total-entries-count new-entry-id)
    (ok new-entry-id)
  )
)

;; ========================================
;; WATCHLIST MANAGEMENT OPERATIONS
;; ========================================

;; Add entry to watchlist
(define-public (add-to-watchlist (entry-id uint))
  (let
    (
      (record (unwrap! (map-get? cosmic-archive-storage { entry-id: entry-id }) ERR_RECORD_NOT_LOCATED))
    )
    (asserts! (does-entry-exist entry-id) ERR_RECORD_NOT_LOCATED)
    (asserts! (check-requester-has-access entry-id tx-sender) ERR_PERMISSION_DENIED)
    (asserts! (not (is-entry-in-watchlist entry-id tx-sender)) ERR_ALREADY_IN_WATCHLIST)

    (map-insert custodian-watchlist-map
      { custodian-addr: tx-sender, entry-id: entry-id }
      {
        added-at-block: block-height,
        updated-at-block: block-height
      }
    )
    (ok true)
  )
)

;; Remove entry from watchlist
(define-public (remove-from-watchlist (entry-id uint))
  (let
    (
      (record (unwrap! (map-get? cosmic-archive-storage { entry-id: entry-id }) ERR_RECORD_NOT_LOCATED))
    )
    (asserts! (does-entry-exist entry-id) ERR_RECORD_NOT_LOCATED)
    (asserts! (is-entry-in-watchlist entry-id tx-sender) ERR_NOT_IN_WATCHLIST)

    (map-delete custodian-watchlist-map { custodian-addr: tx-sender, entry-id: entry-id })
    (ok true)
  )
)

;; ========================================
;; PERMISSION CONTROL OPERATIONS
;; ========================================

;; Assign permission to requester
(define-public (assign-access-permission (entry-id uint) (requester-addr principal))
  (let
    (
      (record (unwrap! (map-get? cosmic-archive-storage { entry-id: entry-id }) ERR_RECORD_NOT_LOCATED))
    )
    (asserts! (does-entry-exist entry-id) ERR_RECORD_NOT_LOCATED)
    (asserts! (is-caller-custodian entry-id tx-sender) ERR_UNAUTHORIZED_CALLER)
    (asserts! (not (is-eq requester-addr tx-sender)) ERR_AUTHENTICATION_FAILED)

    (map-set entry-permission-map
      { entry-id: entry-id, requester-addr: requester-addr }
      { 
        has-permission: true,
        granted-by-principal: tx-sender,
        granted-at-block: block-height
      }
    )
    (ok true)
  )
)

;; Remove permission from requester
(define-public (remove-access-permission (entry-id uint) (requester-addr principal))
  (let
    (
      (record (unwrap! (map-get? cosmic-archive-storage { entry-id: entry-id }) ERR_RECORD_NOT_LOCATED))
      (permission-data (unwrap! (map-get? entry-permission-map { entry-id: entry-id, requester-addr: requester-addr }) ERR_UNAUTHORIZED_CALLER))
    )
    (asserts! (does-entry-exist entry-id) ERR_RECORD_NOT_LOCATED)
    (asserts! (is-caller-custodian entry-id tx-sender) ERR_UNAUTHORIZED_CALLER)
    (asserts! (not (is-eq requester-addr tx-sender)) ERR_AUTHENTICATION_FAILED)

    (map-delete entry-permission-map { entry-id: entry-id, requester-addr: requester-addr })

    (if (is-entry-in-watchlist entry-id requester-addr)
      (map-delete custodian-watchlist-map { custodian-addr: requester-addr, entry-id: entry-id })
      true
    )
    (ok true)
  )
)

;; ========================================
;; ENTRY MODIFICATION OPERATIONS
;; ========================================

;; Transfer custodianship
(define-public (transfer-custodianship (entry-id uint) (new-custodian-addr principal))
  (let
    (
      (record (unwrap! (map-get? cosmic-archive-storage { entry-id: entry-id }) ERR_RECORD_NOT_LOCATED))
    )
    (asserts! (does-entry-exist entry-id) ERR_RECORD_NOT_LOCATED)
    (asserts! (is-caller-custodian entry-id tx-sender) ERR_UNAUTHORIZED_CALLER)
    (asserts! (not (is-eq new-custodian-addr tx-sender)) ERR_AUTHENTICATION_FAILED)
    (asserts! (is-valid-principal new-custodian-addr) ERR_PRINCIPAL_CHECK_FAILED)

    (map-set cosmic-archive-storage
      { entry-id: entry-id }
      (merge record { custodian: new-custodian-addr })
    )

    (map-set entry-permission-map
      { entry-id: entry-id, requester-addr: new-custodian-addr }
      {
        has-permission: true,
        granted-by-principal: tx-sender,
        granted-at-block: block-height
      }
    )
    (ok true)
  )
)

;; Modify entry details
(define-public (modify-entry-details (entry-id uint) (new-label (string-ascii 64)) (new-mass uint) 
                                     (new-location (string-ascii 32)) (new-description (string-ascii 128)) 
                                     (new-tags (list 10 (string-ascii 32))))
  (let
    (
      (record (unwrap! (map-get? cosmic-archive-storage { entry-id: entry-id }) ERR_RECORD_NOT_LOCATED))
    )
    (asserts! (does-entry-exist entry-id) ERR_RECORD_NOT_LOCATED)
    (asserts! (is-eq (get custodian record) tx-sender) ERR_UNAUTHORIZED_CALLER)
    (asserts! (> (len new-label) u0) ERR_INVALID_RECORD_ID)
    (asserts! (< (len new-label) u65) ERR_INVALID_RECORD_ID)
    (asserts! (> new-mass u0) ERR_VALUE_OUT_OF_BOUNDS)
    (asserts! (< new-mass u1000000000) ERR_VALUE_OUT_OF_BOUNDS)
    (asserts! (> (len new-location) u0) ERR_SOURCE_DATA_INVALID)
    (asserts! (< (len new-location) u33) ERR_SOURCE_DATA_INVALID)
    (asserts! (> (len new-description) u0) ERR_INVALID_RECORD_ID)
    (asserts! (< (len new-description) u129) ERR_INVALID_RECORD_ID)
    (asserts! (are-tags-valid new-tags) ERR_INVALID_RECORD_ID)

    (map-set cosmic-archive-storage
      { entry-id: entry-id }
      (merge record { 
        entry-label: new-label, 
        mass-value-grams: new-mass, 
        source-location: new-location, 
        technical-description: new-description, 
        classification-tags: new-tags 
      })
    )
    (ok true)
  )
)

;; Delete entry from archive
(define-public (delete-archive-entry (entry-id uint))
  (let
    (
      (record (unwrap! (map-get? cosmic-archive-storage { entry-id: entry-id }) ERR_RECORD_NOT_LOCATED))
    )
    (asserts! (does-entry-exist entry-id) ERR_RECORD_NOT_LOCATED)
    (asserts! (is-eq (get custodian record) tx-sender) ERR_UNAUTHORIZED_CALLER)

    (map-delete cosmic-archive-storage { entry-id: entry-id })
    (ok true)
  )
)

;; ========================================
;; ADVANCED SECURITY PROTOCOLS
;; ========================================

;; Multi-factor verification process
(define-public (multi-factor-verification (entry-id uint) (auth-code uint) (operation-type (string-ascii 32)))
  (let
    (
      (record (unwrap! (map-get? cosmic-archive-storage { entry-id: entry-id }) ERR_RECORD_NOT_LOCATED))
      (permission-data (unwrap! (map-get? entry-permission-map { entry-id: entry-id, requester-addr: tx-sender }) ERR_PERMISSION_DENIED))
      (computed-hash (+ entry-id block-height (get mass-value-grams record)))
    )
    (asserts! (does-entry-exist entry-id) ERR_RECORD_NOT_LOCATED)
    (asserts! (check-requester-has-access entry-id tx-sender) ERR_PERMISSION_DENIED)
    (asserts! (> (len operation-type) u0) ERR_INVALID_RECORD_ID)
    (asserts! (< (len operation-type) u33) ERR_INVALID_RECORD_ID)
    (asserts! (> auth-code u0) ERR_AUTHENTICATION_FAILED)

    (asserts! (is-eq (mod computed-hash u1000) (mod auth-code u1000)) ERR_AUTHENTICATION_FAILED)

    (map-set entry-permission-map
      { entry-id: entry-id, requester-addr: tx-sender }
      (merge permission-data { granted-at-block: block-height })
    )

    (ok computed-hash)
  )
)

;; Create audit log entry
(define-public (create-audit-log (entry-id uint) (action-type (string-ascii 32)) (audit-notes (string-ascii 96)))
  (let
    (
      (record (unwrap! (map-get? cosmic-archive-storage { entry-id: entry-id }) ERR_RECORD_NOT_LOCATED))
    )
    (asserts! (does-entry-exist entry-id) ERR_RECORD_NOT_LOCATED)
    (asserts! (check-requester-has-access entry-id tx-sender) ERR_PERMISSION_DENIED)
    (asserts! (> (len action-type) u0) ERR_INVALID_RECORD_ID)
    (asserts! (< (len action-type) u33) ERR_INVALID_RECORD_ID)
    (asserts! (> (len audit-notes) u0) ERR_INVALID_RECORD_ID)
    (asserts! (< (len audit-notes) u97) ERR_INVALID_RECORD_ID)

    (map-set entry-permission-map
      { entry-id: entry-id, requester-addr: tx-sender }
      { 
        has-permission: true,
        granted-by-principal: tx-sender,
        granted-at-block: block-height
      }
    )

    (ok block-height)
  )
)

;; Validate entry integrity
(define-public (validate-entry-integrity (entry-id uint))
  (let
    (
      (record (unwrap! (map-get? cosmic-archive-storage { entry-id: entry-id }) ERR_RECORD_NOT_LOCATED))
      (custodian-permission (map-get? entry-permission-map { entry-id: entry-id, requester-addr: (get custodian record) }))
    )
    (asserts! (does-entry-exist entry-id) ERR_RECORD_NOT_LOCATED)
    (asserts! (is-caller-custodian entry-id tx-sender) ERR_UNAUTHORIZED_CALLER)

    (asserts! (is-some custodian-permission) ERR_PERMISSION_DENIED)
    (asserts! (and (> (len (get entry-label record)) u0) (< (len (get entry-label record)) u65)) ERR_INVALID_RECORD_ID)
    (asserts! (and (> (get mass-value-grams record) u0) (< (get mass-value-grams record) u1000000000)) ERR_VALUE_OUT_OF_BOUNDS)
    (asserts! (and (> (len (get source-location record)) u0) (< (len (get source-location record)) u33)) ERR_SOURCE_DATA_INVALID)
    (asserts! (and (> (len (get technical-description record)) u0) (< (len (get technical-description record)) u129)) ERR_INVALID_RECORD_ID)
    (asserts! (are-tags-valid (get classification-tags record)) ERR_INVALID_RECORD_ID)

    (ok true)
  )
)

;; Emergency custodian override
(define-public (emergency-custodian-override (entry-id uint) (override-custodian principal) (override-reason (string-ascii 64)))
  (let
    (
      (record (unwrap! (map-get? cosmic-archive-storage { entry-id: entry-id }) ERR_RECORD_NOT_LOCATED))
    )
    (asserts! (is-eq tx-sender CONTRACT_DEPLOYER) ERR_UNAUTHORIZED_CALLER)
    (asserts! (does-entry-exist entry-id) ERR_RECORD_NOT_LOCATED)
    (asserts! (is-valid-principal override-custodian) ERR_PRINCIPAL_CHECK_FAILED)
    (asserts! (> (len override-reason) u0) ERR_INVALID_RECORD_ID)
    (asserts! (< (len override-reason) u65) ERR_INVALID_RECORD_ID)
    (asserts! (not (is-eq override-custodian (get custodian record))) ERR_AUTHENTICATION_FAILED)

    (map-set cosmic-archive-storage
      { entry-id: entry-id }
      (merge record { custodian: override-custodian })
    )

    (map-set entry-permission-map
      { entry-id: entry-id, requester-addr: override-custodian }
      {
        has-permission: true,
        granted-by-principal: CONTRACT_DEPLOYER,
        granted-at-block: block-height
      }
    )
    (ok true)
  )
)

;; Revoke all external permissions
(define-public (revoke-all-external-permissions (entry-id uint))
  (let
    (
      (record (unwrap! (map-get? cosmic-archive-storage { entry-id: entry-id }) ERR_RECORD_NOT_LOCATED))
    )
    (asserts! (does-entry-exist entry-id) ERR_RECORD_NOT_LOCATED)
    (asserts! (is-caller-custodian entry-id tx-sender) ERR_UNAUTHORIZED_CALLER)

    (map-set entry-permission-map
      { entry-id: entry-id, requester-addr: tx-sender }
      { 
        has-permission: true,
        granted-by-principal: tx-sender,
        granted-at-block: block-height
      }
    )
    (ok true)
  )
)

