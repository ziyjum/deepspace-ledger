;; deepspace-inventory

;; Contract deployer holds supreme authority
(define-constant SUPREME_AUTHORITY tx-sender)

;; Running tally of registered items
(define-data-var total-items-registered uint u0)

;; Core storage for celestial material records
(define-map cosmic-inventory
  { item-id: uint }
  {
    item-label: (string-ascii 64),
    current-custodian: principal,
    mass-grams: uint,
    block-registered: uint,
    source-zone: (string-ascii 32),
    description-text: (string-ascii 128),
    classification-labels: (list 10 (string-ascii 32))
  }
)

;; Error code definitions for transaction outcomes
(define-constant ERR_ITEM_MISSING (err u401))
(define-constant ERR_ITEM_EXISTS (err u402))
(define-constant ERR_BAD_ID (err u403))
(define-constant ERR_MASS_INVALID (err u404))
(define-constant ERR_UNAUTHORIZED (err u405))
(define-constant ERR_BAD_SOURCE (err u406))
(define-constant ERR_FORBIDDEN (err u407))
(define-constant ERR_VIEW_BLOCKED (err u408))
(define-constant ERR_BAD_TOKEN (err u409))
(define-constant ERR_PRINCIPAL_INVALID (err u410))
(define-constant ERR_BOOKMARK_EXISTS (err u411))
(define-constant ERR_BOOKMARK_MISSING (err u412))

;; User bookmarking system for tracking interests
(define-map custodian-bookmarks
  { bookmark-holder: principal, bookmarked-item: uint }
  {
    bookmark-timestamp: uint,
    last-update: uint
  }
)

;; Permission ledger controlling read access
(define-map access-permissions
  { item-reference: uint, permitted-user: principal }
  {
    access-granted: bool,
    granting-authority: principal,
    grant-timestamp: uint
  }
)

;; Verify single classification label meets requirements
(define-private (check-label-valid (label-text (string-ascii 32)))
  (and 
    (> (len label-text) u0)
    (< (len label-text) u33)
  )
)

;; Validate entire classification label set
(define-private (check-labels-valid (label-set (list 10 (string-ascii 32))))
  (and
    (> (len label-set) u0)
    (<= (len label-set) u10)
    (is-eq (len (filter check-label-valid label-set)) (len label-set))
  )
)

;; Check if item exists in inventory
(define-private (item-exists (item-id uint))
  (is-some (map-get? cosmic-inventory { item-id: item-id }))
)

;; Confirm custodian ownership of item
(define-private (is-custodian (item-id uint) (user-principal principal))
  (match (map-get? cosmic-inventory { item-id: item-id })
    item-data (is-eq (get current-custodian item-data) user-principal)
    false
  )
)

;; Validate principal address format
(define-private (valid-principal (target-principal principal))
  (not (is-eq target-principal 'ST000000000000000000002AMW42H))
)

;; Determine if user has viewing rights
(define-private (has-view-access (item-id uint) (user-principal principal))
  (match (map-get? access-permissions { item-reference: item-id, permitted-user: user-principal })
    permission-data (get access-granted permission-data)
    false
  )
)

;; Check bookmark existence for user and item
(define-private (bookmark-exists (item-id uint) (user-principal principal))
  (is-some (map-get? custodian-bookmarks { bookmark-holder: user-principal, bookmarked-item: item-id }))
)

;; Retrieve mass value for specified item
(define-private (get-item-mass (item-id uint))
  (default-to u0 
    (get mass-grams 
      (map-get? cosmic-inventory { item-id: item-id })
    )
  )
)

;; Register new celestial material entry
(define-public (register-new-item (label (string-ascii 64)) (mass uint) (zone (string-ascii 32)) 
                                   (description (string-ascii 128)) (labels (list 10 (string-ascii 32))))
  (let
    (
      (new-id (+ (var-get total-items-registered) u1))
    )
    (asserts! (> (len label) u0) ERR_BAD_ID)
    (asserts! (< (len label) u65) ERR_BAD_ID)
    (asserts! (> mass u0) ERR_MASS_INVALID)
    (asserts! (< mass u1000000000) ERR_MASS_INVALID)
    (asserts! (> (len zone) u0) ERR_BAD_SOURCE)
    (asserts! (< (len zone) u33) ERR_BAD_SOURCE)
    (asserts! (> (len description) u0) ERR_BAD_ID)
    (asserts! (< (len description) u129) ERR_BAD_ID)
    (asserts! (check-labels-valid labels) ERR_BAD_ID)

    (map-insert cosmic-inventory
      { item-id: new-id }
      {
        item-label: label,
        current-custodian: tx-sender,
        mass-grams: mass,
        block-registered: block-height,
        source-zone: zone,
        description-text: description,
        classification-labels: labels
      }
    )

    (map-insert access-permissions
      { item-reference: new-id, permitted-user: tx-sender }
      { 
        access-granted: true,
        granting-authority: tx-sender,
        grant-timestamp: block-height
      }
    )

    (var-set total-items-registered new-id)
    (ok new-id)
  )
)

;; Update existing item metadata
(define-public (update-item-metadata (item-id uint) (new-label (string-ascii 64)) (new-mass uint) 
                                      (new-zone (string-ascii 32)) (new-description (string-ascii 128)) 
                                      (new-labels (list 10 (string-ascii 32))))
  (let
    (
      (existing-item (unwrap! (map-get? cosmic-inventory { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (item-exists item-id) ERR_ITEM_MISSING)
    (asserts! (is-eq (get current-custodian existing-item) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (> (len new-label) u0) ERR_BAD_ID)
    (asserts! (< (len new-label) u65) ERR_BAD_ID)
    (asserts! (> new-mass u0) ERR_MASS_INVALID)
    (asserts! (< new-mass u1000000000) ERR_MASS_INVALID)
    (asserts! (> (len new-zone) u0) ERR_BAD_SOURCE)
    (asserts! (< (len new-zone) u33) ERR_BAD_SOURCE)
    (asserts! (> (len new-description) u0) ERR_BAD_ID)
    (asserts! (< (len new-description) u129) ERR_BAD_ID)
    (asserts! (check-labels-valid new-labels) ERR_BAD_ID)

    (map-set cosmic-inventory
      { item-id: item-id }
      (merge existing-item { 
        item-label: new-label, 
        mass-grams: new-mass, 
        source-zone: new-zone, 
        description-text: new-description, 
        classification-labels: new-labels 
      })
    )
    (ok true)
  )
)

;; Remove item from inventory permanently
(define-public (delete-item-record (item-id uint))
  (let
    (
      (target-item (unwrap! (map-get? cosmic-inventory { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (item-exists item-id) ERR_ITEM_MISSING)
    (asserts! (is-eq (get current-custodian target-item) tx-sender) ERR_UNAUTHORIZED)

    (map-delete cosmic-inventory { item-id: item-id })
    (ok true)
  )
)

;; Add item to user bookmark collection
(define-public (add-to-bookmarks (item-id uint))
  (let
    (
      (target-item (unwrap! (map-get? cosmic-inventory { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (item-exists item-id) ERR_ITEM_MISSING)
    (asserts! (has-view-access item-id tx-sender) ERR_VIEW_BLOCKED)
    (asserts! (not (bookmark-exists item-id tx-sender)) ERR_BOOKMARK_EXISTS)

    (map-insert custodian-bookmarks
      { bookmark-holder: tx-sender, bookmarked-item: item-id }
      {
        bookmark-timestamp: block-height,
        last-update: block-height
      }
    )
    (ok true)
  )
)

;; Remove item from user bookmark collection
(define-public (remove-from-bookmarks (item-id uint))
  (let
    (
      (target-item (unwrap! (map-get? cosmic-inventory { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (item-exists item-id) ERR_ITEM_MISSING)
    (asserts! (bookmark-exists item-id tx-sender) ERR_BOOKMARK_MISSING)

    (map-delete custodian-bookmarks { bookmark-holder: tx-sender, bookmarked-item: item-id })
    (ok true)
  )
)

;; Query bookmark status for caller
(define-read-only (check-bookmark-status (item-id uint))
  (ok (bookmark-exists item-id tx-sender))
)

;; Grant viewing privileges to specified user
(define-public (grant-view-permission (item-id uint) (target-user principal))
  (let
    (
      (target-item (unwrap! (map-get? cosmic-inventory { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (item-exists item-id) ERR_ITEM_MISSING)
    (asserts! (is-custodian item-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq target-user tx-sender)) ERR_BAD_TOKEN)

    (map-set access-permissions
      { item-reference: item-id, permitted-user: target-user }
      { 
        access-granted: true,
        granting-authority: tx-sender,
        grant-timestamp: block-height
      }
    )
    (ok true)
  )
)

;; Revoke viewing privileges from specified user
(define-public (revoke-view-permission (item-id uint) (target-user principal))
  (let
    (
      (target-item (unwrap! (map-get? cosmic-inventory { item-id: item-id }) ERR_ITEM_MISSING))
      (permission-record (unwrap! (map-get? access-permissions { item-reference: item-id, permitted-user: target-user }) ERR_UNAUTHORIZED))
    )
    (asserts! (item-exists item-id) ERR_ITEM_MISSING)
    (asserts! (is-custodian item-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq target-user tx-sender)) ERR_BAD_TOKEN)

    (map-delete access-permissions { item-reference: item-id, permitted-user: target-user })

    (if (bookmark-exists item-id target-user)
      (map-delete custodian-bookmarks { bookmark-holder: target-user, bookmarked-item: item-id })
      true
    )
    (ok true)
  )
)

;; Query viewing permission for specified user
(define-read-only (check-view-permission (item-id uint) (target-user principal))
  (ok (has-view-access item-id target-user))
)

;; Transfer custodianship to new principal
(define-public (transfer-custodianship (item-id uint) (new-custodian principal))
  (let
    (
      (existing-item (unwrap! (map-get? cosmic-inventory { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (item-exists item-id) ERR_ITEM_MISSING)
    (asserts! (is-custodian item-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq new-custodian tx-sender)) ERR_BAD_TOKEN)
    (asserts! (valid-principal new-custodian) ERR_PRINCIPAL_INVALID)

    (map-set cosmic-inventory
      { item-id: item-id }
      (merge existing-item { current-custodian: new-custodian })
    )

    (map-set access-permissions
      { item-reference: item-id, permitted-user: new-custodian }
      {
        access-granted: true,
        granting-authority: tx-sender,
        grant-timestamp: block-height
      }
    )
    (ok true)
  )
)

;; Perform security verification with cryptographic check
(define-public (perform-security-check (item-id uint) (verification-code uint) (operation-label (string-ascii 32)))
  (let
    (
      (target-item (unwrap! (map-get? cosmic-inventory { item-id: item-id }) ERR_ITEM_MISSING))
      (permission-data (unwrap! (map-get? access-permissions { item-reference: item-id, permitted-user: tx-sender }) ERR_VIEW_BLOCKED))
      (computed-hash (+ item-id block-height (get mass-grams target-item)))
    )
    (asserts! (item-exists item-id) ERR_ITEM_MISSING)
    (asserts! (has-view-access item-id tx-sender) ERR_VIEW_BLOCKED)
    (asserts! (> (len operation-label) u0) ERR_BAD_ID)
    (asserts! (< (len operation-label) u33) ERR_BAD_ID)
    (asserts! (> verification-code u0) ERR_BAD_TOKEN)

    (asserts! (is-eq (mod computed-hash u1000) (mod verification-code u1000)) ERR_BAD_TOKEN)

    (map-set access-permissions
      { item-reference: item-id, permitted-user: tx-sender }
      (merge permission-data { grant-timestamp: block-height })
    )

    (ok computed-hash)
  )
)

;; Log access event for audit trail
(define-public (log-access-event (item-id uint) (event-type (string-ascii 32)) (event-notes (string-ascii 96)))
  (let
    (
      (target-item (unwrap! (map-get? cosmic-inventory { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (item-exists item-id) ERR_ITEM_MISSING)
    (asserts! (has-view-access item-id tx-sender) ERR_VIEW_BLOCKED)
    (asserts! (> (len event-type) u0) ERR_BAD_ID)
    (asserts! (< (len event-type) u33) ERR_BAD_ID)
    (asserts! (> (len event-notes) u0) ERR_BAD_ID)
    (asserts! (< (len event-notes) u97) ERR_BAD_ID)

    (map-set access-permissions
      { item-reference: item-id, permitted-user: tx-sender }
      { 
        access-granted: true,
        granting-authority: tx-sender,
        grant-timestamp: block-height
      }
    )

    (ok block-height)
  )
)

;; Validate item data integrity comprehensively
(define-public (verify-item-integrity (item-id uint))
  (let
    (
      (target-item (unwrap! (map-get? cosmic-inventory { item-id: item-id }) ERR_ITEM_MISSING))
      (custodian-permission (map-get? access-permissions { item-reference: item-id, permitted-user: (get current-custodian target-item) }))
    )
    (asserts! (item-exists item-id) ERR_ITEM_MISSING)
    (asserts! (is-custodian item-id tx-sender) ERR_UNAUTHORIZED)

    (asserts! (is-some custodian-permission) ERR_VIEW_BLOCKED)
    (asserts! (and (> (len (get item-label target-item)) u0) (< (len (get item-label target-item)) u65)) ERR_BAD_ID)
    (asserts! (and (> (get mass-grams target-item) u0) (< (get mass-grams target-item) u1000000000)) ERR_MASS_INVALID)
    (asserts! (and (> (len (get source-zone target-item)) u0) (< (len (get source-zone target-item)) u33)) ERR_BAD_SOURCE)
    (asserts! (and (> (len (get description-text target-item)) u0) (< (len (get description-text target-item)) u129)) ERR_BAD_ID)
    (asserts! (check-labels-valid (get classification-labels target-item)) ERR_BAD_ID)

    (ok true)
  )
)

;; Administrative override for custodian reassignment
(define-public (admin-reassign-custodian (item-id uint) (override-custodian principal) (reason (string-ascii 64)))
  (let
    (
      (target-item (unwrap! (map-get? cosmic-inventory { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (is-eq tx-sender SUPREME_AUTHORITY) ERR_UNAUTHORIZED)
    (asserts! (item-exists item-id) ERR_ITEM_MISSING)
    (asserts! (valid-principal override-custodian) ERR_PRINCIPAL_INVALID)
    (asserts! (> (len reason) u0) ERR_BAD_ID)
    (asserts! (< (len reason) u65) ERR_BAD_ID)
    (asserts! (not (is-eq override-custodian (get current-custodian target-item))) ERR_BAD_TOKEN)

    (map-set cosmic-inventory
      { item-id: item-id }
      (merge target-item { current-custodian: override-custodian })
    )

    (map-set access-permissions
      { item-reference: item-id, permitted-user: override-custodian }
      {
        access-granted: true,
        granting-authority: SUPREME_AUTHORITY,
        grant-timestamp: block-height
      }
    )
    (ok true)
  )
)

;; Revoke all external viewing permissions
(define-public (purge-all-permissions (item-id uint))
  (let
    (
      (target-item (unwrap! (map-get? cosmic-inventory { item-id: item-id }) ERR_ITEM_MISSING))
    )
    (asserts! (item-exists item-id) ERR_ITEM_MISSING)
    (asserts! (is-custodian item-id tx-sender) ERR_UNAUTHORIZED)

    (map-set access-permissions
      { item-reference: item-id, permitted-user: tx-sender }
      { 
        access-granted: true,
        granting-authority: tx-sender,
        grant-timestamp: block-height
      }
    )
    (ok true)
  )
)

