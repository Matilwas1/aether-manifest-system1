;; aether-manifest-system

;; Tracking system for desired items per owner
(define-map wishlist-records
  { owner-principal: principal, item-id: uint }
  {
    created-at-block: uint,
    updated-at-block: uint
  }
)

;; Permission management for item viewing
(define-map access-permissions
  { item-id: uint, viewer: principal }
  {
    has-access: bool,
    granted-by: principal,
    granted-at-block: uint
  }
)

;; ========================================
;; ERROR CODES SECTION
;; ========================================
(define-constant ERR_ITEM_MISSING (err u301))
(define-constant ERR_ITEM_EXISTS (err u302))
(define-constant ERR_INVALID_NAME (err u303))
(define-constant ERR_PARAM_OUT_OF_BOUNDS (err u304))
(define-constant ERR_UNAUTHORIZED_ACTION (err u305))
(define-constant ERR_INVALID_LOCATION (err u306))
(define-constant ERR_OPERATION_FORBIDDEN (err u307))
(define-constant ERR_VIEW_DENIED (err u308))
(define-constant ERR_BAD_TOKEN (err u309))
(define-constant ERR_PRINCIPAL_INVALID (err u310))
(define-constant ERR_WISHLIST_EXISTS (err u311))
(define-constant ERR_WISHLIST_MISSING (err u312))

;; ========================================
;; ADMINISTRATOR CONFIGURATION
;; ========================================
(define-constant PROTOCOL_ADMIN tx-sender)

;; ========================================
;; GLOBAL STATE TRACKING
;; ========================================
(define-data-var total-items-registered uint u0)

;; ========================================
;; PRIMARY STORAGE STRUCTURES
;; ========================================

;; Core item archive with full metadata storage
(define-map archive-entries
  { item-id: uint }
  {
    item-name: (string-ascii 64),
    current-owner: principal,
    mass-value: uint,
    block-registered: uint,
    source-location: (string-ascii 32),
    metadata-info: (string-ascii 128),
    classification-list: (list 10 (string-ascii 32))
  }
)

;; ========================================
;; INTERNAL HELPER FUNCTIONS
;; ========================================

;; Validates individual classification tag structure
(define-private (is-valid-tag (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Validates entire classification list
(define-private (are-tags-valid (tags (list 10 (string-ascii 32))))
  (and
    (> (len tags) u0)
    (<= (len tags) u10)
    (is-eq (len (filter is-valid-tag tags)) (len tags))
  )
)

;; Confirms item presence in archive
(define-private (does-item-exist (item-id uint))
  (is-some (map-get? archive-entries { item-id: item-id }))
)

;; Verifies ownership of specific item
(define-private (is-item-owner (item-id uint) (principal-to-check principal))
  (match (map-get? archive-entries { item-id: item-id })
    entry (is-eq (get current-owner entry) principal-to-check)
    false
  )
)

;; Validates principal address structure
(define-private (is-principal-valid (target principal))
  (not (is-eq target 'ST000000000000000000002AMW42H))
)

;; Checks if viewer has access rights
(define-private (has-view-rights (item-id uint) (viewer principal))
  (match (map-get? access-permissions { item-id: item-id, viewer: viewer })
    permission (get has-access permission)
    false
  )
)

;; Verifies wishlist entry existence
(define-private (is-on-wishlist (item-id uint) (owner principal))
  (is-some (map-get? wishlist-records { owner-principal: owner, item-id: item-id }))
)

;; ========================================
;; PUBLIC WRITE OPERATIONS
;; ========================================

;; Creates new archive entry with comprehensive validation
(define-public (create-archive-entry (name (string-ascii 64)) (mass uint) (location (string-ascii 32)) 
                                     (metadata (string-ascii 128)) (classifications (list 10 (string-ascii 32))))
  (let
    (
      (new-item-id (+ (var-get total-items-registered) u1))
    )
    (asserts! (> (len name) u0) ERR_INVALID_NAME)
    (asserts! (< (len name) u65) ERR_INVALID_NAME)
    (asserts! (> mass u0) ERR_PARAM_OUT_OF_BOUNDS)
    (asserts! (< mass u1000000000) ERR_PARAM_OUT_OF_BOUNDS)
    (asserts! (> (len location) u0) ERR_INVALID_LOCATION)
    (asserts! (< (len location) u33) ERR_INVALID_LOCATION)
    (asserts! (> (len metadata) u0) ERR_INVALID_NAME)
    (asserts! (< (len metadata) u129) ERR_INVALID_NAME)
    (asserts! (are-tags-valid classifications) ERR_INVALID_NAME)

    (map-insert archive-entries
      { item-id: new-item-id }
      {
        item-name: name,
        current-owner: tx-sender,
        mass-value: mass,
        block-registered: block-height,
        source-location: location,
        metadata-info: metadata,
        classification-list: classifications
      }
    )

    (map-insert access-permissions
      { item-id: new-item-id, viewer: tx-sender }
      { 
        has-access: true,
        granted-by: tx-sender,
        granted-at-block: block-height
      }
    )
    (var-set total-items-registered new-item-id)
    (ok new-item-id)
  )
)

;; Modifies existing archive entry data
(define-public (update-archive-entry (item-id uint) (name (string-ascii 64)) (mass uint) 
                                     (location (string-ascii 32)) (metadata (string-ascii 128)) 
                                     (classifications (list 10 (string-ascii 32))))
  (let
    (
      (entry (unwrap! (map-get? archive-entries { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (does-item-exist item-id) ERR_ITEM_MISSING)
    (asserts! (is-eq (get current-owner entry) tx-sender) ERR_UNAUTHORIZED_ACTION)
    (asserts! (> (len name) u0) ERR_INVALID_NAME)
    (asserts! (< (len name) u65) ERR_INVALID_NAME)
    (asserts! (> mass u0) ERR_PARAM_OUT_OF_BOUNDS)
    (asserts! (< mass u1000000000) ERR_PARAM_OUT_OF_BOUNDS)
    (asserts! (> (len location) u0) ERR_INVALID_LOCATION)
    (asserts! (< (len location) u33) ERR_INVALID_LOCATION)
    (asserts! (> (len metadata) u0) ERR_INVALID_NAME)
    (asserts! (< (len metadata) u129) ERR_INVALID_NAME)
    (asserts! (are-tags-valid classifications) ERR_INVALID_NAME)

    (map-set archive-entries
      { item-id: item-id }
      (merge entry { 
        item-name: name, 
        mass-value: mass, 
        source-location: location, 
        metadata-info: metadata, 
        classification-list: classifications 
      })
    )
    (ok true)
  )
)

;; Transfers ownership to different principal
(define-public (change-item-owner (item-id uint) (recipient principal))
  (let
    (
      (entry (unwrap! (map-get? archive-entries { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (does-item-exist item-id) ERR_ITEM_MISSING)
    (asserts! (is-item-owner item-id tx-sender) ERR_UNAUTHORIZED_ACTION)
    (asserts! (not (is-eq recipient tx-sender)) ERR_BAD_TOKEN)
    (asserts! (is-principal-valid recipient) ERR_PRINCIPAL_INVALID)

    (map-set archive-entries
      { item-id: item-id }
      (merge entry { current-owner: recipient })
    )

    (map-set access-permissions
      { item-id: item-id, viewer: recipient }
      {
        has-access: true,
        granted-by: tx-sender,
        granted-at-block: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; ACCESS MANAGEMENT OPERATIONS
;; ========================================

;; Provides viewing access to another principal
(define-public (provide-access (item-id uint) (viewer principal))
  (let
    (
      (entry (unwrap! (map-get? archive-entries { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (does-item-exist item-id) ERR_ITEM_MISSING)
    (asserts! (is-item-owner item-id tx-sender) ERR_UNAUTHORIZED_ACTION)
    (asserts! (not (is-eq viewer tx-sender)) ERR_BAD_TOKEN)

    (map-set access-permissions
      { item-id: item-id, viewer: viewer }
      { 
        has-access: true,
        granted-by: tx-sender,
        granted-at-block: block-height
      }
    )
    (ok true)
  )
)

;; Removes viewing access from principal
(define-public (remove-access (item-id uint) (viewer principal))
  (let
    (
      (entry (unwrap! (map-get? archive-entries { item-id: item-id }) ERR_ITEM_MISSING))
      (permission (unwrap! (map-get? access-permissions { item-id: item-id, viewer: viewer }) ERR_UNAUTHORIZED_ACTION))
    )
    (asserts! (does-item-exist item-id) ERR_ITEM_MISSING)
    (asserts! (is-item-owner item-id tx-sender) ERR_UNAUTHORIZED_ACTION)
    (asserts! (not (is-eq viewer tx-sender)) ERR_BAD_TOKEN)

    (map-delete access-permissions { item-id: item-id, viewer: viewer })
    (if (is-on-wishlist item-id viewer)
      (map-delete wishlist-records { owner-principal: viewer, item-id: item-id })
      true
    )
    (ok true)
  )
)

;; ========================================
;; SECURITY AND VALIDATION FUNCTIONS
;; ========================================

;; Multi-factor authentication mechanism for critical operations
(define-public (verify-operation (item-id uint) (code uint) (operation (string-ascii 32)))
  (let
    (
      (entry (unwrap! (map-get? archive-entries { item-id: item-id }) ERR_ITEM_MISSING))
      (permission (unwrap! (map-get? access-permissions { item-id: item-id, viewer: tx-sender }) ERR_VIEW_DENIED))
      (computed-hash (+ item-id block-height (get mass-value entry)))
    )
    (asserts! (does-item-exist item-id) ERR_ITEM_MISSING)
    (asserts! (has-view-rights item-id tx-sender) ERR_VIEW_DENIED)
    (asserts! (> (len operation) u0) ERR_INVALID_NAME)
    (asserts! (< (len operation) u33) ERR_INVALID_NAME)
    (asserts! (> code u0) ERR_BAD_TOKEN)

    (asserts! (is-eq (mod computed-hash u1000) (mod code u1000)) ERR_BAD_TOKEN)

    (map-set access-permissions
      { item-id: item-id, viewer: tx-sender }
      (merge permission { granted-at-block: block-height })
    )

    (ok computed-hash)
  )
)

;; Records interaction history for audit purposes
(define-public (record-interaction (item-id uint) (interaction-type (string-ascii 32)) (description (string-ascii 96)))
  (let
    (
      (entry (unwrap! (map-get? archive-entries { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (does-item-exist item-id) ERR_ITEM_MISSING)
    (asserts! (has-view-rights item-id tx-sender) ERR_VIEW_DENIED)
    (asserts! (> (len interaction-type) u0) ERR_INVALID_NAME)
    (asserts! (< (len interaction-type) u33) ERR_INVALID_NAME)
    (asserts! (> (len description) u0) ERR_INVALID_NAME)
    (asserts! (< (len description) u97) ERR_INVALID_NAME)

    (map-set access-permissions
      { item-id: item-id, viewer: tx-sender }
      { 
        has-access: true,
        granted-by: tx-sender,
        granted-at-block: block-height
      }
    )

    (ok block-height)
  )
)

;; Validates complete integrity of archive entry
(define-public (check-entry-integrity (item-id uint))
  (let
    (
      (entry (unwrap! (map-get? archive-entries { item-id: item-id }) ERR_ITEM_MISSING))
      (owner-permission (map-get? access-permissions { item-id: item-id, viewer: (get current-owner entry) }))
    )
    (asserts! (does-item-exist item-id) ERR_ITEM_MISSING)
    (asserts! (is-item-owner item-id tx-sender) ERR_UNAUTHORIZED_ACTION)

    (asserts! (is-some owner-permission) ERR_VIEW_DENIED)
    (asserts! (and (> (len (get item-name entry)) u0) (< (len (get item-name entry)) u65)) ERR_INVALID_NAME)
    (asserts! (and (> (get mass-value entry) u0) (< (get mass-value entry) u1000000000)) ERR_PARAM_OUT_OF_BOUNDS)
    (asserts! (and (> (len (get source-location entry)) u0) (< (len (get source-location entry)) u33)) ERR_INVALID_LOCATION)
    (asserts! (and (> (len (get metadata-info entry)) u0) (< (len (get metadata-info entry)) u129)) ERR_INVALID_NAME)
    (asserts! (are-tags-valid (get classification-list entry)) ERR_INVALID_NAME)

    (ok true)
  )
)

;; Administrative override for ownership transfer
(define-public (admin-transfer-ownership (item-id uint) (recipient principal) (justification (string-ascii 64)))
  (let
    (
      (entry (unwrap! (map-get? archive-entries { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (is-eq tx-sender PROTOCOL_ADMIN) ERR_UNAUTHORIZED_ACTION)
    (asserts! (does-item-exist item-id) ERR_ITEM_MISSING)
    (asserts! (is-principal-valid recipient) ERR_PRINCIPAL_INVALID)
    (asserts! (> (len justification) u0) ERR_INVALID_NAME)
    (asserts! (< (len justification) u65) ERR_INVALID_NAME)
    (asserts! (not (is-eq recipient (get current-owner entry))) ERR_BAD_TOKEN)

    (map-set archive-entries
      { item-id: item-id }
      (merge entry { current-owner: recipient })
    )

    (map-set access-permissions
      { item-id: item-id, viewer: recipient }
      {
        has-access: true,
        granted-by: PROTOCOL_ADMIN,
        granted-at-block: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; READ-ONLY QUERY FUNCTIONS
;; ========================================

;; Checks if viewer has permission for item
(define-read-only (check-access-status (item-id uint) (viewer principal))
  (ok (has-view-rights item-id viewer))
)

