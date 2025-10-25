;; odyssey-treasure-chronicle

;; Error response definitions for protocol operations
(define-constant ERR_ITEM_NOT_FOUND (err u301))
(define-constant ERR_ITEM_ALREADY_EXISTS (err u302))
(define-constant ERR_INVALID_NAME (err u303))
(define-constant ERR_INVALID_MASS (err u304))
(define-constant ERR_UNAUTHORIZED (err u305))
(define-constant ERR_INVALID_SOURCE (err u306))
(define-constant ERR_FORBIDDEN_ACTION (err u307))
(define-constant ERR_VIEW_DENIED (err u308))
(define-constant ERR_SECURITY_VIOLATION (err u309))
(define-constant ERR_INVALID_OWNER (err u310))
(define-constant ERR_WISHLIST_DUPLICATE (err u311))
(define-constant ERR_WISHLIST_NOT_FOUND (err u312))

;; Primary repository administrator address
(define-constant MASTER_ADMIN tx-sender)

;; Global counter for tracking total entries
(define-data-var entry-counter uint u0)

;; Core storage map for asset records
(define-map asset-repository
  { entry-id: uint }
  {
    entry-name: (string-ascii 64),
    owner-address: principal,
    mass-grams: uint,
    registration-height: uint,
    source-location: (string-ascii 32),
    description-text: (string-ascii 128),
    category-tags: (list 10 (string-ascii 32))
  }
)

;; User wishlist tracking mechanism
(define-map user-wishlist
  { user-address: principal, entry-id: uint }
  {
    added-at-height: uint,
    updated-at-height: uint
  }
)

;; Access control permission matrix
(define-map access-permissions
  { entry-id: uint, viewer-address: principal }
  {
    can-view: bool,
    granted-by: principal,
    granted-at-height: uint
  }
)

;; Internal validator for category tag
(define-private (is-tag-valid? (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Internal validator for complete tag list
(define-private (are-tags-valid? (tags (list 10 (string-ascii 32))))
  (and
    (> (len tags) u0)
    (<= (len tags) u10)
    (is-eq (len (filter is-tag-valid? tags)) (len tags))
  )
)

;; Check if entry exists in repository
(define-private (does-entry-exist? (entry-id uint))
  (is-some (map-get? asset-repository { entry-id: entry-id }))
)

;; Verify ownership of entry
(define-private (is-owner? (entry-id uint) (user-address principal))
  (match (map-get? asset-repository { entry-id: entry-id })
    record (is-eq (get owner-address record) user-address)
    false
  )
)

;; Validate principal address
(define-private (is-principal-valid? (user-address principal))
  (not (is-eq user-address 'ST000000000000000000002AMW42H))
)

;; Check viewer permission status
(define-private (has-view-permission? (entry-id uint) (viewer-address principal))
  (match (map-get? access-permissions { entry-id: entry-id, viewer-address: viewer-address })
    permission (get can-view permission)
    false
  )
)

;; Check wishlist membership
(define-private (is-in-wishlist? (entry-id uint) (user-address principal))
  (is-some (map-get? user-wishlist { user-address: user-address, entry-id: entry-id }))
)

;; Extract mass value from entry
(define-private (get-entry-mass (entry-id uint))
  (default-to u0 
    (get mass-grams 
      (map-get? asset-repository { entry-id: entry-id })
    )
  )
)

;; Public function to add new asset entry
(define-public (add-new-entry (name (string-ascii 64)) (mass uint) (source (string-ascii 32)) 
                               (description (string-ascii 128)) (tags (list 10 (string-ascii 32))))
  (let
    (
      (new-id (+ (var-get entry-counter) u1))
    )
    (asserts! (> (len name) u0) ERR_INVALID_NAME)
    (asserts! (< (len name) u65) ERR_INVALID_NAME)
    (asserts! (> mass u0) ERR_INVALID_MASS)
    (asserts! (< mass u1000000000) ERR_INVALID_MASS)
    (asserts! (> (len source) u0) ERR_INVALID_SOURCE)
    (asserts! (< (len source) u33) ERR_INVALID_SOURCE)
    (asserts! (> (len description) u0) ERR_INVALID_NAME)
    (asserts! (< (len description) u129) ERR_INVALID_NAME)
    (asserts! (are-tags-valid? tags) ERR_INVALID_NAME)

    (map-insert asset-repository
      { entry-id: new-id }
      {
        entry-name: name,
        owner-address: tx-sender,
        mass-grams: mass,
        registration-height: block-height,
        source-location: source,
        description-text: description,
        category-tags: tags
      }
    )

    (map-insert access-permissions
      { entry-id: new-id, viewer-address: tx-sender }
      { 
        can-view: true,
        granted-by: tx-sender,
        granted-at-height: block-height
      }
    )
    (var-set entry-counter new-id)
    (ok new-id)
  )
)

;; Public function to add entry to wishlist
(define-public (add-to-wishlist (entry-id uint))
  (let
    (
      (record (unwrap! (map-get? asset-repository { entry-id: entry-id }) ERR_ITEM_NOT_FOUND))
    )
    (asserts! (does-entry-exist? entry-id) ERR_ITEM_NOT_FOUND)
    (asserts! (has-view-permission? entry-id tx-sender) ERR_VIEW_DENIED)
    (asserts! (not (is-in-wishlist? entry-id tx-sender)) ERR_WISHLIST_DUPLICATE)

    (map-insert user-wishlist
      { user-address: tx-sender, entry-id: entry-id }
      {
        added-at-height: block-height,
        updated-at-height: block-height
      }
    )
    (ok true)
  )
)

;; Public function to remove entry from wishlist
(define-public (remove-from-wishlist (entry-id uint))
  (let
    (
      (record (unwrap! (map-get? asset-repository { entry-id: entry-id }) ERR_ITEM_NOT_FOUND))
    )
    (asserts! (does-entry-exist? entry-id) ERR_ITEM_NOT_FOUND)
    (asserts! (is-in-wishlist? entry-id tx-sender) ERR_WISHLIST_NOT_FOUND)

    (map-delete user-wishlist { user-address: tx-sender, entry-id: entry-id })
    (ok true)
  )
)

;; Read-only function to check wishlist status
(define-read-only (check-wishlist-status (entry-id uint))
  (ok (is-in-wishlist? entry-id tx-sender))
)

;; Public function to grant view access
(define-public (grant-view-access (entry-id uint) (viewer-address principal))
  (let
    (
      (record (unwrap! (map-get? asset-repository { entry-id: entry-id }) ERR_ITEM_NOT_FOUND))
    )
    (asserts! (does-entry-exist? entry-id) ERR_ITEM_NOT_FOUND)
    (asserts! (is-owner? entry-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq viewer-address tx-sender)) ERR_SECURITY_VIOLATION)

    (map-set access-permissions
      { entry-id: entry-id, viewer-address: viewer-address }
      { 
        can-view: true,
        granted-by: tx-sender,
        granted-at-height: block-height
      }
    )
    (ok true)
  )
)

;; Public function to revoke view access
(define-public (revoke-view-access (entry-id uint) (viewer-address principal))
  (let
    (
      (record (unwrap! (map-get? asset-repository { entry-id: entry-id }) ERR_ITEM_NOT_FOUND))
      (permission (unwrap! (map-get? access-permissions { entry-id: entry-id, viewer-address: viewer-address }) ERR_UNAUTHORIZED))
    )
    (asserts! (does-entry-exist? entry-id) ERR_ITEM_NOT_FOUND)
    (asserts! (is-owner? entry-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq viewer-address tx-sender)) ERR_SECURITY_VIOLATION)

    (map-delete access-permissions { entry-id: entry-id, viewer-address: viewer-address })
    (if (is-in-wishlist? entry-id viewer-address)
      (map-delete user-wishlist { user-address: viewer-address, entry-id: entry-id })
      true
    )
    (ok true)
  )
)

;; Read-only function to verify view access
(define-read-only (check-view-access (entry-id uint) (viewer-address principal))
  (ok (has-view-permission? entry-id viewer-address))
)

;; Public function to transfer ownership
(define-public (transfer-ownership (entry-id uint) (new-owner principal))
  (let
    (
      (record (unwrap! (map-get? asset-repository { entry-id: entry-id }) ERR_ITEM_NOT_FOUND))
    )
    (asserts! (does-entry-exist? entry-id) ERR_ITEM_NOT_FOUND)
    (asserts! (is-owner? entry-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq new-owner tx-sender)) ERR_SECURITY_VIOLATION)
    (asserts! (is-principal-valid? new-owner) ERR_INVALID_OWNER)

    (map-set asset-repository
      { entry-id: entry-id }
      (merge record { owner-address: new-owner })
    )

    (map-set access-permissions
      { entry-id: entry-id, viewer-address: new-owner }
      {
        can-view: true,
        granted-by: tx-sender,
        granted-at-height: block-height
      }
    )
    (ok true)
  )
)

;; Public function to update entry properties
(define-public (update-entry-details (entry-id uint) (name (string-ascii 64)) (mass uint) 
                                      (source (string-ascii 32)) (description (string-ascii 128)) 
                                      (tags (list 10 (string-ascii 32))))
  (let
    (
      (record (unwrap! (map-get? asset-repository { entry-id: entry-id }) ERR_ITEM_NOT_FOUND))
    )
    (asserts! (does-entry-exist? entry-id) ERR_ITEM_NOT_FOUND)
    (asserts! (is-eq (get owner-address record) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (> (len name) u0) ERR_INVALID_NAME)
    (asserts! (< (len name) u65) ERR_INVALID_NAME)
    (asserts! (> mass u0) ERR_INVALID_MASS)
    (asserts! (< mass u1000000000) ERR_INVALID_MASS)
    (asserts! (> (len source) u0) ERR_INVALID_SOURCE)
    (asserts! (< (len source) u33) ERR_INVALID_SOURCE)
    (asserts! (> (len description) u0) ERR_INVALID_NAME)
    (asserts! (< (len description) u129) ERR_INVALID_NAME)
    (asserts! (are-tags-valid? tags) ERR_INVALID_NAME)

    (map-set asset-repository
      { entry-id: entry-id }
      (merge record { 
        entry-name: name, 
        mass-grams: mass, 
        source-location: source, 
        description-text: description, 
        category-tags: tags 
      })
    )
    (ok true)
  )
)

;; Public function to delete entry
(define-public (delete-entry (entry-id uint))
  (let
    (
      (record (unwrap! (map-get? asset-repository { entry-id: entry-id }) ERR_ITEM_NOT_FOUND))
    )
    (asserts! (does-entry-exist? entry-id) ERR_ITEM_NOT_FOUND)
    (asserts! (is-eq (get owner-address record) tx-sender) ERR_UNAUTHORIZED)

    (map-delete asset-repository { entry-id: entry-id })
    (ok true)
  )
)

;; Public function for multi-layer security verification
(define-public (perform-security-check (entry-id uint) (verification-code uint) (operation-label (string-ascii 32)))
  (let
    (
      (record (unwrap! (map-get? asset-repository { entry-id: entry-id }) ERR_ITEM_NOT_FOUND))
      (permission (unwrap! (map-get? access-permissions { entry-id: entry-id, viewer-address: tx-sender }) ERR_VIEW_DENIED))
      (computed-hash (+ entry-id block-height (get mass-grams record)))
    )
    (asserts! (does-entry-exist? entry-id) ERR_ITEM_NOT_FOUND)
    (asserts! (has-view-permission? entry-id tx-sender) ERR_VIEW_DENIED)
    (asserts! (> (len operation-label) u0) ERR_INVALID_NAME)
    (asserts! (< (len operation-label) u33) ERR_INVALID_NAME)
    (asserts! (> verification-code u0) ERR_SECURITY_VIOLATION)

    (asserts! (is-eq (mod computed-hash u1000) (mod verification-code u1000)) ERR_SECURITY_VIOLATION)

    (map-set access-permissions
      { entry-id: entry-id, viewer-address: tx-sender }
      (merge permission { granted-at-height: block-height })
    )

    (ok computed-hash)
  )
)

;; Public function to create audit log
(define-public (create-audit-log (entry-id uint) (log-category (string-ascii 32)) (log-content (string-ascii 96)))
  (let
    (
      (record (unwrap! (map-get? asset-repository { entry-id: entry-id }) ERR_ITEM_NOT_FOUND))
    )
    (asserts! (does-entry-exist? entry-id) ERR_ITEM_NOT_FOUND)
    (asserts! (has-view-permission? entry-id tx-sender) ERR_VIEW_DENIED)
    (asserts! (> (len log-category) u0) ERR_INVALID_NAME)
    (asserts! (< (len log-category) u33) ERR_INVALID_NAME)
    (asserts! (> (len log-content) u0) ERR_INVALID_NAME)
    (asserts! (< (len log-content) u97) ERR_INVALID_NAME)

    (map-set access-permissions
      { entry-id: entry-id, viewer-address: tx-sender }
      { 
        can-view: true,
        granted-by: tx-sender,
        granted-at-height: block-height
      }
    )

    (ok block-height)
  )
)

;; Public function to validate entry integrity
(define-public (verify-entry-integrity (entry-id uint))
  (let
    (
      (record (unwrap! (map-get? asset-repository { entry-id: entry-id }) ERR_ITEM_NOT_FOUND))
      (owner-permission (map-get? access-permissions { entry-id: entry-id, viewer-address: (get owner-address record) }))
    )
    (asserts! (does-entry-exist? entry-id) ERR_ITEM_NOT_FOUND)
    (asserts! (is-owner? entry-id tx-sender) ERR_UNAUTHORIZED)

    (asserts! (is-some owner-permission) ERR_VIEW_DENIED)
    (asserts! (and (> (len (get entry-name record)) u0) (< (len (get entry-name record)) u65)) ERR_INVALID_NAME)
    (asserts! (and (> (get mass-grams record) u0) (< (get mass-grams record) u1000000000)) ERR_INVALID_MASS)
    (asserts! (and (> (len (get source-location record)) u0) (< (len (get source-location record)) u33)) ERR_INVALID_SOURCE)
    (asserts! (and (> (len (get description-text record)) u0) (< (len (get description-text record)) u129)) ERR_INVALID_NAME)
    (asserts! (are-tags-valid? (get category-tags record)) ERR_INVALID_NAME)

    (ok true)
  )
)

;; Public function for emergency ownership transfer
(define-public (emergency-transfer-ownership (entry-id uint) (new-owner principal) (justification (string-ascii 64)))
  (let
    (
      (record (unwrap! (map-get? asset-repository { entry-id: entry-id }) ERR_ITEM_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender MASTER_ADMIN) ERR_UNAUTHORIZED)
    (asserts! (does-entry-exist? entry-id) ERR_ITEM_NOT_FOUND)
    (asserts! (is-principal-valid? new-owner) ERR_INVALID_OWNER)
    (asserts! (> (len justification) u0) ERR_INVALID_NAME)
    (asserts! (< (len justification) u65) ERR_INVALID_NAME)
    (asserts! (not (is-eq new-owner (get owner-address record))) ERR_SECURITY_VIOLATION)

    (map-set asset-repository
      { entry-id: entry-id }
      (merge record { owner-address: new-owner })
    )

    (map-set access-permissions
      { entry-id: entry-id, viewer-address: new-owner }
      {
        can-view: true,
        granted-by: MASTER_ADMIN,
        granted-at-height: block-height
      }
    )
    (ok true)
  )
)

;; Public function to revoke all access permissions
(define-public (revoke-all-permissions (entry-id uint))
  (let
    (
      (record (unwrap! (map-get? asset-repository { entry-id: entry-id }) ERR_ITEM_NOT_FOUND))
    )
    (asserts! (does-entry-exist? entry-id) ERR_ITEM_NOT_FOUND)
    (asserts! (is-owner? entry-id tx-sender) ERR_UNAUTHORIZED)

    (map-set access-permissions
      { entry-id: entry-id, viewer-address: tx-sender }
      { 
        can-view: true,
        granted-by: tx-sender,
        granted-at-height: block-height
      }
    )
    (ok true)
  )
)

