;; RadiantCatalog-Framework Registry Protocol
;; Advanced digital asset management system providing comprehensive indexing, validation, and access control mechanisms for virtual collectibles with multi-layered security protocols

;; -----------------------------
;; System Configuration Constants
;; -----------------------------

;; Primary system operator established during contract initialization
(define-constant PROTOCOL-OWNER tx-sender)

;; Operation result identifiers for comprehensive error handling
(define-constant ERR-IDENTIFIER-MALFORMED (err u303))
(define-constant ERR-MEASUREMENT-INVALID (err u304))
(define-constant ERR-AUTHORIZATION-FAILED (err u305))
(define-constant ERR-TARGET-INVALID (err u306))
(define-constant ERR-OWNER-PRIVILEGE-REQUIRED (err u307))
(define-constant ERR-ACCESS-BREACH (err u308))
(define-constant ERR-REGISTRY-ENTRY-MISSING (err u301))
(define-constant ERR-DUPLICATE-REGISTRATION (err u302))

;; -----------------------------
;; Global State Variables
;; -----------------------------

;; Sequential counter tracking total registered assets in the vault system
(define-data-var vault-asset-counter uint u0)

;; -----------------------------
;; Primary Data Structures
;; -----------------------------

;; Core asset registry maintaining comprehensive metadata for each registered item
(define-map asset-registry-vault
  { asset-id: uint }
  {
    identifier-tag: (string-ascii 64),
    owner-principal: principal,
    measurement-value: uint,
    creation-block: uint,
    description-text: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32))
  }
)

;; Authorization framework controlling viewing privileges across the platform
(define-map access-control-framework
  { asset-id: uint, accessor-principal: principal }
  { viewing-authorized: bool }
)

;; -----------------------------
;; Internal Validation Utilities
;; -----------------------------

;; Verification function determining if specified principal owns the target asset
(define-private (confirm-asset-ownership (asset-id uint) (claiming-owner principal))
  (match (map-get? asset-registry-vault { asset-id: asset-id })
    registry-record (is-eq (get owner-principal registry-record) claiming-owner)
    false
  )
)

;; Extraction utility retrieving measurement data from registered assets
(define-private (retrieve-asset-measurement (asset-id uint))
  (default-to u0 
    (get measurement-value 
      (map-get? asset-registry-vault { asset-id: asset-id })
    )
  )
)

;; Single classification tag validation ensuring proper format compliance
(define-private (validate-single-tag (classification-tag (string-ascii 32)))
  (and 
    (> (len classification-tag) u0)
    (< (len classification-tag) u33)
  )
)

;; Comprehensive tag list validation for classification system integrity
(define-private (validate-tag-collection (tag-list (list 10 (string-ascii 32))))
  (and
    (> (len tag-list) u0)
    (<= (len tag-list) u10)
    (is-eq (len (filter validate-single-tag tag-list)) (len tag-list))
  )
)

;; String boundary validation utility for text field compliance
(define-private (validate-string-boundaries (input-text (string-ascii 64)) (minimum-length uint) (maximum-length uint))
  (and 
    (>= (len input-text) minimum-length)
    (<= (len input-text) maximum-length)
  )
)

;; Safe counter increment operation with overflow protection
(define-private (advance-asset-counter)
  (let ((current-count (var-get vault-asset-counter)))
    (var-set vault-asset-counter (+ current-count u1))
    (ok current-count)
  )
)

;; Asset existence verification within the registry system
(define-private (asset-exists-in-registry (asset-id uint))
  (is-some (map-get? asset-registry-vault { asset-id: asset-id }))
)

;; -----------------------------
;; Public Interface Functions
;; -----------------------------

;; Identifier format validation service for external verification
(define-public (validate-identifier-format (identifier-tag (string-ascii 64)))
  (ok (and (> (len identifier-tag) u0) (<= (len identifier-tag) u64)))
)

;; Asset ownership transfer mechanism with comprehensive validation
(define-public (execute-ownership-transfer (asset-id uint) (recipient-principal principal))
  (let
    (
      (registry-record (unwrap! (map-get? asset-registry-vault { asset-id: asset-id }) ERR-REGISTRY-ENTRY-MISSING))
    )
    (asserts! (asset-exists-in-registry asset-id) ERR-REGISTRY-ENTRY-MISSING)
    (asserts! (is-eq (get owner-principal registry-record) tx-sender) ERR-AUTHORIZATION-FAILED)

    ;; Execute ownership modification in registry
    (map-set asset-registry-vault
      { asset-id: asset-id }
      (merge registry-record { owner-principal: recipient-principal })
    )
    (ok true)
  )
)

;; Description text retrieval service for registered assets
(define-public (retrieve-asset-description (asset-id uint))
  (let
    (
      (registry-record (unwrap! (map-get? asset-registry-vault { asset-id: asset-id }) ERR-REGISTRY-ENTRY-MISSING))
    )
    (ok (get description-text registry-record))
  )
)

;; Access permission verification for viewing authorization
(define-public (check-viewing-authorization (asset-id uint) (requesting-principal principal))
  (let
    (
      (access-record (map-get? access-control-framework { asset-id: asset-id, accessor-principal: requesting-principal }))
    )
    (ok (is-some access-record))
  )
)

;; Classification tag enumeration service for registered assets
(define-public (enumerate-asset-classifications (asset-id uint))
  (let
    (
      (registry-record (unwrap! (map-get? asset-registry-vault { asset-id: asset-id }) ERR-REGISTRY-ENTRY-MISSING))
    )
    (ok (len (get classification-tags registry-record)))
  )
)

;; Asset registration service with comprehensive validation and initialization
(define-public (register-new-asset (identifier-tag (string-ascii 64)) (measurement-value uint) (description-text (string-ascii 128)) (classification-tags (list 10 (string-ascii 32))))
  (let
    (
      (next-asset-id (+ (var-get vault-asset-counter) u1))
    )
    ;; Comprehensive input parameter validation
    (asserts! (and (> (len identifier-tag) u0) (< (len identifier-tag) u65)) ERR-IDENTIFIER-MALFORMED)
    (asserts! (and (> measurement-value u0) (< measurement-value u1000000000)) ERR-MEASUREMENT-INVALID)
    (asserts! (and (> (len description-text) u0) (< (len description-text) u129)) ERR-IDENTIFIER-MALFORMED)
    (asserts! (validate-tag-collection classification-tags) ERR-IDENTIFIER-MALFORMED)

    ;; Create new registry entry with complete metadata
    (map-insert asset-registry-vault
      { asset-id: next-asset-id }
      {
        identifier-tag: identifier-tag,
        owner-principal: tx-sender,
        measurement-value: measurement-value,
        creation-block: block-height,
        description-text: description-text,
        classification-tags: classification-tags
      }
    )

    ;; Establish initial viewing permissions for asset owner
    (map-insert access-control-framework
      { asset-id: next-asset-id, accessor-principal: tx-sender }
      { viewing-authorized: true }
    )

    ;; Update global counter and return newly assigned identifier
    (var-set vault-asset-counter next-asset-id)
    (ok next-asset-id)
  )
)

;; Comprehensive asset modification service with ownership verification
(define-public (update-asset-metadata (asset-id uint) (new-identifier-tag (string-ascii 64)) (new-measurement-value uint) (new-description-text (string-ascii 128)) (new-classification-tags (list 10 (string-ascii 32))))
  (let
    (
      (registry-record (unwrap! (map-get? asset-registry-vault { asset-id: asset-id }) ERR-REGISTRY-ENTRY-MISSING))
    )
    ;; Authorization and existence validation
    (asserts! (asset-exists-in-registry asset-id) ERR-REGISTRY-ENTRY-MISSING)
    (asserts! (is-eq (get owner-principal registry-record) tx-sender) ERR-AUTHORIZATION-FAILED)
    (asserts! (and (> (len new-identifier-tag) u0) (< (len new-identifier-tag) u65)) ERR-IDENTIFIER-MALFORMED)
    (asserts! (and (> new-measurement-value u0) (< new-measurement-value u1000000000)) ERR-MEASUREMENT-INVALID)
    (asserts! (and (> (len new-description-text) u0) (< (len new-description-text) u129)) ERR-IDENTIFIER-MALFORMED)
    (asserts! (validate-tag-collection new-classification-tags) ERR-IDENTIFIER-MALFORMED)

    ;; Execute comprehensive metadata update
    (map-set asset-registry-vault
      { asset-id: asset-id }
      (merge registry-record { 
        identifier-tag: new-identifier-tag, 
        measurement-value: new-measurement-value, 
        description-text: new-description-text, 
        classification-tags: new-classification-tags 
      })
    )
    (ok true)
  )
)

;; Permanent asset removal service with ownership verification
(define-public (deregister-asset (asset-id uint))
  (let
    (
      (registry-record (unwrap! (map-get? asset-registry-vault { asset-id: asset-id }) ERR-REGISTRY-ENTRY-MISSING))
    )
    (asserts! (asset-exists-in-registry asset-id) ERR-REGISTRY-ENTRY-MISSING)
    (asserts! (is-eq (get owner-principal registry-record) tx-sender) ERR-AUTHORIZATION-FAILED)

    ;; Execute permanent registry removal
    (map-delete asset-registry-vault { asset-id: asset-id })
    (ok true)
  )
)

