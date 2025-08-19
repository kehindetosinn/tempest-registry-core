;; Tempest Registry Core - Powerful and dynamic, like a controlled storm system
;; Provides secure originator validation, dimensional constraints, and multi-tier classification systems
;; for maintaining integrity of registered digital assets within the blockchain ecosystem.

;; -----------------------------
;; Core Data Repositories
;; -----------------------------

;; Maintains sequential numbering for asset registration
(define-data-var asset-sequence-tracker uint u0)

;; Central storage for comprehensive asset metadata information
(define-map quantum-asset-vault
  { asset-uuid: uint }
  {
    asset-title: (string-ascii 64),
    creator-principal: principal,
    geometric-specs: uint,
    block-timestamp: uint,
    descriptive-content: (string-ascii 128),
    taxonomy-labels: (list 10 (string-ascii 32))
  }
)

;; Access control matrix for asset visibility management
(define-map viewer-access-matrix
  { asset-uuid: uint, accessor-principal: principal }
  { access-authorized: bool }
)

;; -----------------------------
;; System Configuration Parameters
;; -----------------------------

;; Contract deployment authority
(define-constant CONTRACT-DEPLOYER tx-sender)

;; Protocol response indicators
(define-constant ERR-ASSET-NOT-FOUND (err u301))
(define-constant ERR-ASSET-DUPLICATE (err u302))
(define-constant ERR-TITLE-INVALID (err u303))
(define-constant ERR-GEOMETRY-BOUNDS (err u304))
(define-constant ERR-UNAUTHORIZED-ACTION (err u305))
(define-constant ERR-INVALID-TARGET (err u306))
(define-constant ERR-ADMIN-ONLY (err u307))
(define-constant ERR-ACCESS-DENIED (err u308))

;; -----------------------------
;; Internal Validation Functions
;; -----------------------------

;; Checks string boundaries against defined parameters
(define-private (check-string-bounds (input-string (string-ascii 64)) (min-bound uint) (max-bound uint))
  (and 
    (>= (len input-string) min-bound)
    (<= (len input-string) max-bound)
  )
)

;; Advances asset sequence counter and returns previous value
(define-private (advance-sequence-counter)
  (let ((sequence-value (var-get asset-sequence-tracker)))
    (var-set asset-sequence-tracker (+ sequence-value u1))
    (ok sequence-value)
  )
)

;; Determines existence of asset in vault repository
(define-private (asset-exists-check (asset-uuid uint))
  (is-some (map-get? quantum-asset-vault { asset-uuid: asset-uuid }))
)

;; Validates creator ownership of specified asset
(define-private (verify-creator-ownership (asset-uuid uint) (validator-principal principal))
  (match (map-get? quantum-asset-vault { asset-uuid: asset-uuid })
    asset-record (is-eq (get creator-principal asset-record) validator-principal)
    false
  )
)

;; Extracts geometric specifications from asset record
(define-private (extract-geometric-data (asset-uuid uint))
  (default-to u0 
    (get geometric-specs 
      (map-get? quantum-asset-vault { asset-uuid: asset-uuid })
    )
  )
)

;; Validates individual taxonomy label format
(define-private (validate-single-taxonomy (label (string-ascii 32)))
  (and 
    (> (len label) u0)
    (< (len label) u33)
  )
)

;; Validates complete taxonomy label collection
(define-private (validate-taxonomy-collection (taxonomy-set (list 10 (string-ascii 32))))
  (and
    (> (len taxonomy-set) u0)
    (<= (len taxonomy-set) u10)
    (is-eq (len (filter validate-single-taxonomy taxonomy-set)) (len taxonomy-set))
  )
)

;; -----------------------------
;; External Interface Methods
;; -----------------------------

;; Transfers creator privileges to specified principal
(define-public (reassign-creator-authority (asset-uuid uint) (target-principal principal))
  (let
    (
      (asset-record (unwrap! (map-get? quantum-asset-vault { asset-uuid: asset-uuid }) ERR-ASSET-NOT-FOUND))
    )
    (asserts! (asset-exists-check asset-uuid) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get creator-principal asset-record) tx-sender) ERR-UNAUTHORIZED-ACTION)

    (map-set quantum-asset-vault
      { asset-uuid: asset-uuid }
      (merge asset-record { creator-principal: target-principal })
    )
    (ok true)
  )
)

;; Updates existing asset metadata with new values
(define-public (update-asset-metadata (asset-uuid uint) (new-title (string-ascii 64)) (new-geometry uint) (new-description (string-ascii 128)) (new-taxonomy (list 10 (string-ascii 32))))
  (let
    (
      (asset-record (unwrap! (map-get? quantum-asset-vault { asset-uuid: asset-uuid }) ERR-ASSET-NOT-FOUND))
    )
    (asserts! (asset-exists-check asset-uuid) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get creator-principal asset-record) tx-sender) ERR-UNAUTHORIZED-ACTION)
    (asserts! (and (> (len new-title) u0) (< (len new-title) u65)) ERR-TITLE-INVALID)
    (asserts! (and (> new-geometry u0) (< new-geometry u1000000000)) ERR-GEOMETRY-BOUNDS)
    (asserts! (and (> (len new-description) u0) (< (len new-description) u129)) ERR-TITLE-INVALID)
    (asserts! (validate-taxonomy-collection new-taxonomy) ERR-TITLE-INVALID)

    (map-set quantum-asset-vault
      { asset-uuid: asset-uuid }
      (merge asset-record { 
        asset-title: new-title, 
        geometric-specs: new-geometry, 
        descriptive-content: new-description, 
        taxonomy-labels: new-taxonomy 
      })
    )
    (ok true)
  )
)

;; Creates new asset entry in the quantum vault
(define-public (create-quantum-asset (title (string-ascii 64)) (geometry uint) (description (string-ascii 128)) (taxonomy (list 10 (string-ascii 32))))
  (let
    (
      (next-uuid (+ (var-get asset-sequence-tracker) u1))
    )
    (asserts! (and (> (len title) u0) (< (len title) u65)) ERR-TITLE-INVALID)
    (asserts! (and (> geometry u0) (< geometry u1000000000)) ERR-GEOMETRY-BOUNDS)
    (asserts! (and (> (len description) u0) (< (len description) u129)) ERR-TITLE-INVALID)
    (asserts! (validate-taxonomy-collection taxonomy) ERR-TITLE-INVALID)

    (map-insert quantum-asset-vault
      { asset-uuid: next-uuid }
      {
        asset-title: title,
        creator-principal: tx-sender,
        geometric-specs: geometry,
        block-timestamp: block-height,
        descriptive-content: description,
        taxonomy-labels: taxonomy
      }
    )

    (map-insert viewer-access-matrix
      { asset-uuid: next-uuid, accessor-principal: tx-sender }
      { access-authorized: true }
    )

    (var-set asset-sequence-tracker next-uuid)
    (ok next-uuid)
  )
)

;; Fetches descriptive content from asset record
(define-public (fetch-asset-description (asset-uuid uint))
  (let
    (
      (asset-record (unwrap! (map-get? quantum-asset-vault { asset-uuid: asset-uuid }) ERR-ASSET-NOT-FOUND))
    )
    (ok (get descriptive-content asset-record))
  )
)

;; Confirms access permissions for specified principal
(define-public (confirm-access-rights (asset-uuid uint) (accessor-principal principal))
  (let
    (
      (access-record (map-get? viewer-access-matrix { asset-uuid: asset-uuid, accessor-principal: accessor-principal }))
    )
    (ok (is-some access-record))
  )
)

;; Calculates total taxonomy labels for asset
(define-public (calculate-taxonomy-count (asset-uuid uint))
  (let
    (
      (asset-record (unwrap! (map-get? quantum-asset-vault { asset-uuid: asset-uuid }) ERR-ASSET-NOT-FOUND))
    )
    (ok (len (get taxonomy-labels asset-record)))
  )
)

;; Validates asset title against system constraints
(define-public (verify-title-compliance (title (string-ascii 64)))
  (ok (and (> (len title) u0) (<= (len title) u64)))
)

;; Permanently removes asset from quantum vault
(define-public (purge-quantum-asset (asset-uuid uint))
  (let
    (
      (asset-record (unwrap! (map-get? quantum-asset-vault { asset-uuid: asset-uuid }) ERR-ASSET-NOT-FOUND))
    )
    (asserts! (asset-exists-check asset-uuid) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get creator-principal asset-record) tx-sender) ERR-UNAUTHORIZED-ACTION)

    (map-delete quantum-asset-vault { asset-uuid: asset-uuid })
    (ok true)
  )
)

;; Retrieves current asset sequence value
(define-public (get-current-sequence)
  (ok (var-get asset-sequence-tracker))
)

;; Fetches complete asset record
(define-public (retrieve-asset-data (asset-uuid uint))
  (let
    (
      (asset-record (unwrap! (map-get? quantum-asset-vault { asset-uuid: asset-uuid }) ERR-ASSET-NOT-FOUND))
    )
    (ok asset-record)
  )
)

;; Validates geometric specifications
(define-public (validate-geometry-bounds (geometry uint))
  (ok (and (> geometry u0) (< geometry u1000000000)))
)

