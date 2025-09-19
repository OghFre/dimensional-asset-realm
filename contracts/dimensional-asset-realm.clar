;; dimensional-asset-realm

;; =========================================
;; System Constants and Configuration
;; =========================================

;; Master vault administrator principal
(define-constant VAULT-MASTER-PRINCIPAL tx-sender)

;; System error response definitions
(define-constant ERR-INVALID-ASSET-SIZE (err u304))
(define-constant ERR-ACCESS-DENIED (err u305))
(define-constant ERR-INVALID-RECIPIENT (err u306))
(define-constant ERR-ADMIN-ONLY-FUNCTION (err u307))
(define-constant ERR-NO-ACCESS-GRANTED (err u308))
(define-constant ERR-ASSET-NOT-FOUND (err u301))
(define-constant ERR-ASSET-EXISTS (err u302))
(define-constant ERR-INVALID-ASSET-TITLE (err u303))

;; Global registry counter for unique asset identification
(define-data-var total-registry-assets uint u0)

;; Primary asset storage mapping structure
(define-map stellar-vault-assets
  { asset-id: uint }
  {
    title: (string-ascii 64),
    creator: principal,
    size-metric: uint,
    creation-block: uint,
    description: (string-ascii 128),
    tag-list: (list 10 (string-ascii 32))
  }
)

;; Asset access control mapping for viewer permissions
(define-map asset-access-control
  { asset-id: uint, accessor: principal }
  { access-granted: bool }
)

;; =========================================
;; Internal Validation Helper Functions
;; =========================================

;; Confirms asset existence in the stellar vault
(define-private (asset-exists-in-vault? (asset-id uint))
  (is-some (map-get? stellar-vault-assets { asset-id: asset-id }))
)

;; Verifies creator ownership of specified asset
(define-private (verify-asset-creator? (asset-id uint) (creator-principal principal))
  (match (map-get? stellar-vault-assets { asset-id: asset-id })
    asset-data (is-eq (get creator asset-data) creator-principal)
    false
  )
)

;; Extracts size metric from asset record
(define-private (get-asset-size-metric (asset-id uint))
  (default-to u0 
    (get size-metric 
      (map-get? stellar-vault-assets { asset-id: asset-id })
    )
  )
)

;; Validates tag list structure and constraints
(define-private (validate-tag-list? (tag-collection (list 10 (string-ascii 32))))
  (and
    (> (len tag-collection) u0)
    (<= (len tag-collection) u10)
    (is-eq (len (filter validate-single-tag? tag-collection)) (len tag-collection))
  )
)

;; Validates string content within specified bounds
(define-private (validate-string-bounds (string-content (string-ascii 64)) (min-chars uint) (max-chars uint))
  (and 
    (>= (len string-content) min-chars)
    (<= (len string-content) max-chars)
  )
)

;; Increments global asset counter and returns previous value
(define-private (increment-asset-counter)
  (let ((current-counter (var-get total-registry-assets)))
    (var-set total-registry-assets (+ current-counter u1))
    (ok current-counter)
  )
)

;; Ensures individual tag meets system requirements
(define-private (validate-single-tag? (tag-content (string-ascii 32)))
  (and 
    (> (len tag-content) u0)
    (< (len tag-content) u33)
  )
)

;; =========================================
;; Public Interface Functions
;; =========================================

;; Creates new asset entry in stellar vault registry
(define-public (create-vault-asset (asset-title (string-ascii 64)) (size-metric uint) (asset-description (string-ascii 128)) (tag-collection (list 10 (string-ascii 32))))
  (let
    (
      (next-asset-id (+ (var-get total-registry-assets) u1))
    )
    ;; Comprehensive input validation
    (asserts! (and (> (len asset-title) u0) (< (len asset-title) u65)) ERR-INVALID-ASSET-TITLE)
    (asserts! (and (> size-metric u0) (< size-metric u1000000000)) ERR-INVALID-ASSET-SIZE)
    (asserts! (and (> (len asset-description) u0) (< (len asset-description) u129)) ERR-INVALID-ASSET-TITLE)
    (asserts! (validate-tag-list? tag-collection) ERR-INVALID-ASSET-TITLE)

    ;; Insert new asset into vault registry
    (map-insert stellar-vault-assets
      { asset-id: next-asset-id }
      {
        title: asset-title,
        creator: tx-sender,
        size-metric: size-metric,
        creation-block: block-height,
        description: asset-description,
        tag-list: tag-collection
      }
    )

    ;; Establish creator access permissions
    (map-insert asset-access-control
      { asset-id: next-asset-id, accessor: tx-sender }
      { access-granted: true }
    )

    ;; Update global asset counter
    (var-set total-registry-assets next-asset-id)
    (ok next-asset-id)
  )
)

;; Fetches asset description from vault registry
(define-public (fetch-asset-description (asset-id uint))
  (let
    (
      (asset-data (unwrap! (map-get? stellar-vault-assets { asset-id: asset-id }) ERR-ASSET-NOT-FOUND))
    )
    (ok (get description asset-data))
  )
)

;; Confirms accessor permissions for specified asset
(define-public (check-access-permissions (asset-id uint) (accessor-principal principal))
  (let
    (
      (permission-record (map-get? asset-access-control { asset-id: asset-id, accessor: accessor-principal }))
    )
    (ok (is-some permission-record))
  )
)

;; Calculates total tag count for specified asset
(define-public (get-asset-tag-count (asset-id uint))
  (let
    (
      (asset-data (unwrap! (map-get? stellar-vault-assets { asset-id: asset-id }) ERR-ASSET-NOT-FOUND))
    )
    (ok (len (get tag-list asset-data)))
  )
)

;; Validates asset title format compliance
(define-public (validate-title-format (asset-title (string-ascii 64)))
  (ok (and (> (len asset-title) u0) (<= (len asset-title) u64)))
)

;; Transfers asset ownership to new creator principal
(define-public (transfer-asset-ownership (asset-id uint) (new-creator-principal principal))
  (let
    (
      (asset-data (unwrap! (map-get? stellar-vault-assets { asset-id: asset-id }) ERR-ASSET-NOT-FOUND))
    )
    (asserts! (asset-exists-in-vault? asset-id) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get creator asset-data) tx-sender) ERR-ACCESS-DENIED)

    ;; Execute ownership transfer
    (map-set stellar-vault-assets
      { asset-id: asset-id }
      (merge asset-data { creator: new-creator-principal })
    )
    (ok true)
  )
)

;; Updates comprehensive asset metadata information
(define-public (update-asset-metadata (asset-id uint) (new-title (string-ascii 64)) (new-size-metric uint) (new-description (string-ascii 128)) (new-tag-collection (list 10 (string-ascii 32))))
  (let
    (
      (asset-data (unwrap! (map-get? stellar-vault-assets { asset-id: asset-id }) ERR-ASSET-NOT-FOUND))
    )
    ;; Authorization and validation checks
    (asserts! (asset-exists-in-vault? asset-id) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get creator asset-data) tx-sender) ERR-ACCESS-DENIED)
    (asserts! (and (> (len new-title) u0) (< (len new-title) u65)) ERR-INVALID-ASSET-TITLE)
    (asserts! (and (> new-size-metric u0) (< new-size-metric u1000000000)) ERR-INVALID-ASSET-SIZE)
    (asserts! (and (> (len new-description) u0) (< (len new-description) u129)) ERR-INVALID-ASSET-TITLE)
    (asserts! (validate-tag-list? new-tag-collection) ERR-INVALID-ASSET-TITLE)

    ;; Execute metadata update operation
    (map-set stellar-vault-assets
      { asset-id: asset-id }
      (merge asset-data { 
        title: new-title, 
        size-metric: new-size-metric, 
        description: new-description, 
        tag-list: new-tag-collection 
      })
    )
    (ok true)
  )
)

;; Permanently removes asset from stellar vault registry
(define-public (remove-vault-asset (asset-id uint))
  (let
    (
      (asset-data (unwrap! (map-get? stellar-vault-assets { asset-id: asset-id }) ERR-ASSET-NOT-FOUND))
    )
    (asserts! (asset-exists-in-vault? asset-id) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get creator asset-data) tx-sender) ERR-ACCESS-DENIED)

    ;; Execute permanent asset deletion
    (map-delete stellar-vault-assets { asset-id: asset-id })
    (ok true)
  )
)

