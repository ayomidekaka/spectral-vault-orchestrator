;; Spectral Vault Orchestrator Smart Contract
;; Advanced management system for ethereal asset registration with multi-layered access controls
;; Implements secure storage protocols for dimensional artifacts with comprehensive validation mechanisms
;; Provides complete lifecycle management including creation, modification, transfer, and deletion operations

;; -----------------------------
;; System Configuration Constants
;; -----------------------------

;; Master controller principal established during contract deployment
(define-constant VAULT-MASTER-CONTROLLER tx-sender)

;; Operational status codes for transaction responses
(define-constant ERR-ASSET-TITLE-INVALID (err u303))
(define-constant ERR-SIZE-PARAMETER-INVALID (err u304))
(define-constant ERR-UNAUTHORIZED-ACCESS (err u305))
(define-constant ERR-RESTRICTED-OPERATION (err u307))
(define-constant ERR-SECURITY-BREACH (err u308))
(define-constant ERR-ASSET-MISSING (err u301))
(define-constant ERR-RECORD-EXISTS (err u302))
(define-constant ERR-TARGET-INVALID (err u306))

;; -----------------------------
;; Storage Infrastructure
;; -----------------------------

;; Global counter tracking total registered ethereal assets
(define-data-var vault-asset-counter uint u0)

;; Core storage map containing complete asset information records
(define-map ethereal-asset-registry
  { asset-id: uint }
  {
    title: (string-ascii 64),
    controller: principal,
    size: uint,
    created-at: uint,
    description: (string-ascii 128),
    tags: (list 10 (string-ascii 32))
  }
)

;; Access control matrix managing viewing privileges per asset per principal
(define-map access-control-matrix
  { asset-id: uint, accessor: principal }
  { viewing-granted: bool }
)

;; -----------------------------
;; Internal Validation Mechanisms
;; -----------------------------

;; Validate controller ownership of specified asset
(define-private (confirm-asset-controller? (asset-id uint) (controller principal))
  (match (map-get? ethereal-asset-registry { asset-id: asset-id })
    registry-record (is-eq (get controller registry-record) controller)
    false
  )
)

;; Retrieve size parameter from asset registry
(define-private (get-asset-size (asset-id uint))
  (default-to u0 
    (get size 
      (map-get? ethereal-asset-registry { asset-id: asset-id })
    )
  )
)

;; Validate individual tag format and constraints
(define-private (validate-single-tag? (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Comprehensive tag list validation
(define-private (validate-tag-collection? (tags (list 10 (string-ascii 32))))
  (and
    (> (len tags) u0)
    (<= (len tags) u10)
    (is-eq (len (filter validate-single-tag? tags)) (len tags))
  )
)

;; String length boundary verification
(define-private (verify-string-bounds (text (string-ascii 64)) (min-length uint) (max-length uint))
  (and 
    (>= (len text) min-length)
    (<= (len text) max-length)
  )
)

;; Safe increment operation for asset counter
(define-private (advance-counter-safely)
  (let ((current-count (var-get vault-asset-counter)))
    (var-set vault-asset-counter (+ current-count u1))
    (ok current-count)
  )
)

;; Asset existence verification in registry
(define-private (asset-exists-in-vault? (asset-id uint))
  (is-some (map-get? ethereal-asset-registry { asset-id: asset-id }))
)

;; -----------------------------
;; Public Interface Functions
;; -----------------------------

;; Title format validation service
(define-public (validate-asset-title (title (string-ascii 64)))
  (ok (and (> (len title) u0) (<= (len title) u64)))
)

;; Asset ownership transfer mechanism
(define-public (transfer-asset-ownership (asset-id uint) (new-controller principal))
  (let
    (
      (registry-record (unwrap! (map-get? ethereal-asset-registry { asset-id: asset-id }) ERR-ASSET-MISSING))
    )
    (asserts! (asset-exists-in-vault? asset-id) ERR-ASSET-MISSING)
    (asserts! (is-eq (get controller registry-record) tx-sender) ERR-UNAUTHORIZED-ACCESS)

    ;; Execute ownership transfer in registry
    (map-set ethereal-asset-registry
      { asset-id: asset-id }
      (merge registry-record { controller: new-controller })
    )
    (ok true)
  )
)

;; New asset registration process
(define-public (create-ethereal-asset (title (string-ascii 64)) (size uint) (description (string-ascii 128)) (tags (list 10 (string-ascii 32))))
  (let
    (
      (next-asset-id (+ (var-get vault-asset-counter) u1))
    )
    ;; Comprehensive input parameter validation
    (asserts! (and (> (len title) u0) (< (len title) u65)) ERR-ASSET-TITLE-INVALID)
    (asserts! (and (> size u0) (< size u1000000000)) ERR-SIZE-PARAMETER-INVALID)
    (asserts! (and (> (len description) u0) (< (len description) u129)) ERR-ASSET-TITLE-INVALID)
    (asserts! (validate-tag-collection? tags) ERR-ASSET-TITLE-INVALID)

    ;; Create new registry entry with complete asset information
    (map-insert ethereal-asset-registry
      { asset-id: next-asset-id }
      {
        title: title,
        controller: tx-sender,
        size: size,
        created-at: block-height,
        description: description,
        tags: tags
      }
    )

    ;; Establish initial access permissions for asset controller
    (map-insert access-control-matrix
      { asset-id: next-asset-id, accessor: tx-sender }
      { viewing-granted: true }
    )

    ;; Update global counter and return new asset identifier
    (var-set vault-asset-counter next-asset-id)
    (ok next-asset-id)
  )
)

;; Asset description retrieval service
(define-public (get-asset-description (asset-id uint))
  (let
    (
      (registry-record (unwrap! (map-get? ethereal-asset-registry { asset-id: asset-id }) ERR-ASSET-MISSING))
    )
    (ok (get description registry-record))
  )
)

;; Access permission verification service
(define-public (check-access-permission (asset-id uint) (accessor principal))
  (let
    (
      (access-record (map-get? access-control-matrix { asset-id: asset-id, accessor: accessor }))
    )
    (ok (is-some access-record))
  )
)

;; Asset tag count calculation
(define-public (calculate-tag-count (asset-id uint))
  (let
    (
      (registry-record (unwrap! (map-get? ethereal-asset-registry { asset-id: asset-id }) ERR-ASSET-MISSING))
    )
    (ok (len (get tags registry-record)))
  )
)

;; Comprehensive asset modification system
(define-public (update-ethereal-asset (asset-id uint) (new-title (string-ascii 64)) (new-size uint) (new-description (string-ascii 128)) (new-tags (list 10 (string-ascii 32))))
  (let
    (
      (registry-record (unwrap! (map-get? ethereal-asset-registry { asset-id: asset-id }) ERR-ASSET-MISSING))
    )
    ;; Authority and existence validation
    (asserts! (asset-exists-in-vault? asset-id) ERR-ASSET-MISSING)
    (asserts! (is-eq (get controller registry-record) tx-sender) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (and (> (len new-title) u0) (< (len new-title) u65)) ERR-ASSET-TITLE-INVALID)
    (asserts! (and (> new-size u0) (< new-size u1000000000)) ERR-SIZE-PARAMETER-INVALID)
    (asserts! (and (> (len new-description) u0) (< (len new-description) u129)) ERR-ASSET-TITLE-INVALID)
    (asserts! (validate-tag-collection? new-tags) ERR-ASSET-TITLE-INVALID)

    ;; Execute comprehensive registry update
    (map-set ethereal-asset-registry
      { asset-id: asset-id }
      (merge registry-record { 
        title: new-title, 
        size: new-size, 
        description: new-description, 
        tags: new-tags 
      })
    )
    (ok true)
  )
)

;; Permanent asset deletion mechanism
(define-public (delete-ethereal-asset (asset-id uint))
  (let
    (
      (registry-record (unwrap! (map-get? ethereal-asset-registry { asset-id: asset-id }) ERR-ASSET-MISSING))
    )
    (asserts! (asset-exists-in-vault? asset-id) ERR-ASSET-MISSING)
    (asserts! (is-eq (get controller registry-record) tx-sender) ERR-UNAUTHORIZED-ACCESS)

    ;; Execute permanent removal from registry
    (map-delete ethereal-asset-registry { asset-id: asset-id })
    (ok true)
  )
)

