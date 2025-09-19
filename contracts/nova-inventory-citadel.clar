;; nova-inventory-citadel
;; Provides comprehensive cataloging system for virtual assets with dimensional properties

;; -----------------------------
;; CORE SYSTEM CONSTANTS
;; -----------------------------
(define-constant VAULT-MASTER tx-sender)

;; System response codes for various operational outcomes  
(define-constant ERROR-ASSET-NOT-FOUND (err u301))
(define-constant ERROR-UNAUTHORIZED-ACCESS (err u305))
(define-constant ERROR-DUPLICATE-ENTRY (err u302))
(define-constant ERROR-INVALID-TITLE-LENGTH (err u303))
(define-constant ERROR-DIMENSION-OUT-OF-BOUNDS (err u304))
(define-constant ERROR-ADMIN-ONLY-OPERATION (err u307))
(define-constant ERROR-INVALID-RECIPIENT (err u306))
(define-constant ERROR-VIEW-PERMISSION-DENIED (err u308))

;; -----------------------------
;; PERSISTENT STORAGE DEFINITIONS
;; -----------------------------

;; Global counter tracking total registered digital assets
(define-data-var total-vault-entries uint u0)

;; Core asset information storage mapping
(define-map digital-asset-vault
  { asset-identifier: uint }
  {
    asset-title: (string-ascii 64),
    creator-principal: principal,
    dimensional-value: uint,
    creation-block-height: uint,
    extended-description: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32))
  }
)

;; Access control system for individual assets
(define-map vault-access-control
  { asset-identifier: uint, authorized-principal: principal }
  { has-viewing-rights: bool }
)

;; -----------------------------
;; PRIVATE UTILITY FUNCTIONS
;; -----------------------------

;; Confirms whether an asset exists in the vault system
(define-private (does-asset-exist (asset-identifier uint))
  (is-some (map-get? digital-asset-vault { asset-identifier: asset-identifier }))
)

;; Validates if the caller is the original creator of the specified asset
(define-private (validate-asset-ownership (asset-identifier uint) (potential-owner principal))
  (match (map-get? digital-asset-vault { asset-identifier: asset-identifier })
    vault-record (is-eq (get creator-principal vault-record) potential-owner)
    false
  )
)

;; Extracts dimensional measurement from asset record
(define-private (extract-asset-dimension (asset-identifier uint))
  (default-to u0 
    (get dimensional-value 
      (map-get? digital-asset-vault { asset-identifier: asset-identifier })
    )
  )
)

;; Validates individual classification tag format compliance
(define-private (validate-single-tag (tag-value (string-ascii 32)))
  (and 
    (> (len tag-value) u0)
    (< (len tag-value) u33)
  )
)

;; Comprehensive validation for complete tag collection
(define-private (validate-tag-collection (tag-list (list 10 (string-ascii 32))))
  (and
    (> (len tag-list) u0)
    (<= (len tag-list) u10)
    (is-eq (len (filter validate-single-tag tag-list)) (len tag-list))
  )
)

;; Generic string length validation utility
(define-private (check-string-bounds (text-input (string-ascii 64)) (minimum-length uint) (maximum-length uint))
  (and 
    (>= (len text-input) minimum-length)
    (<= (len text-input) maximum-length)
  )
)

;; Atomic counter increment with previous value return
(define-private (advance-vault-counter)
  (let ((previous-count (var-get total-vault-entries)))
    (var-set total-vault-entries (+ previous-count u1))
    (ok previous-count)
  )
)

;; -----------------------------
;; PUBLIC INTERFACE METHODS
;; -----------------------------

;; Registers new digital asset with comprehensive metadata
(define-public (create-vault-entry (asset-title (string-ascii 64)) (dimensional-value uint) (extended-description (string-ascii 128)) (classification-tags (list 10 (string-ascii 32))))
  (let
    (
      (next-asset-id (+ (var-get total-vault-entries) u1))
    )
    ;; Comprehensive input validation sequence
    (asserts! (and (> (len asset-title) u0) (< (len asset-title) u65)) ERROR-INVALID-TITLE-LENGTH)
    (asserts! (and (> dimensional-value u0) (< dimensional-value u1000000000)) ERROR-DIMENSION-OUT-OF-BOUNDS)
    (asserts! (and (> (len extended-description) u0) (< (len extended-description) u129)) ERROR-INVALID-TITLE-LENGTH)
    (asserts! (validate-tag-collection classification-tags) ERROR-INVALID-TITLE-LENGTH)

    ;; Insert comprehensive asset record into vault
    (map-insert digital-asset-vault
      { asset-identifier: next-asset-id }
      {
        asset-title: asset-title,
        creator-principal: tx-sender,
        dimensional-value: dimensional-value,
        creation-block-height: block-height,
        extended-description: extended-description,
        classification-tags: classification-tags
      }
    )

    ;; Grant initial access rights to creator
    (map-insert vault-access-control
      { asset-identifier: next-asset-id, authorized-principal: tx-sender }
      { has-viewing-rights: true }
    )

    ;; Update global counter and return new identifier
    (var-set total-vault-entries next-asset-id)
    (ok next-asset-id)
  )
)

;; Retrieves extended description for specified asset
(define-public (get-asset-description (asset-identifier uint))
  (let
    (
      (vault-record (unwrap! (map-get? digital-asset-vault { asset-identifier: asset-identifier }) ERROR-ASSET-NOT-FOUND))
    )
    (ok (get extended-description vault-record))
  )
)

;; Validates access permissions for specific principal and asset
(define-public (check-principal-access (asset-identifier uint) (target-principal principal))
  (let
    (
      (access-record (map-get? vault-access-control { asset-identifier: asset-identifier, authorized-principal: target-principal }))
    )
    (ok (is-some access-record))
  )
)

;; Calculates total classification tags for asset
(define-public (calculate-tag-count (asset-identifier uint))
  (let
    (
      (vault-record (unwrap! (map-get? digital-asset-vault { asset-identifier: asset-identifier }) ERROR-ASSET-NOT-FOUND))
    )
    (ok (len (get classification-tags vault-record)))
  )
)

;; Validates asset title format compliance
(define-public (verify-title-format (asset-title (string-ascii 64)))
  (ok (and (> (len asset-title) u0) (<= (len asset-title) u64)))
)

;; Executes ownership transfer to new principal
(define-public (execute-ownership-transfer (asset-identifier uint) (recipient-principal principal))
  (let
    (
      (current-record (unwrap! (map-get? digital-asset-vault { asset-identifier: asset-identifier }) ERROR-ASSET-NOT-FOUND))
    )
    (asserts! (does-asset-exist asset-identifier) ERROR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get creator-principal current-record) tx-sender) ERROR-UNAUTHORIZED-ACCESS)

    ;; Update ownership in vault record
    (map-set digital-asset-vault
      { asset-identifier: asset-identifier }
      (merge current-record { creator-principal: recipient-principal })
    )
    (ok true)
  )
)

;; Comprehensive asset metadata modification
(define-public (update-asset-metadata (asset-identifier uint) (updated-title (string-ascii 64)) (updated-dimension uint) (updated-description (string-ascii 128)) (updated-tags (list 10 (string-ascii 32))))
  (let
    (
      (existing-record (unwrap! (map-get? digital-asset-vault { asset-identifier: asset-identifier }) ERROR-ASSET-NOT-FOUND))
    )
    ;; Validation sequence for all parameters
    (asserts! (does-asset-exist asset-identifier) ERROR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get creator-principal existing-record) tx-sender) ERROR-UNAUTHORIZED-ACCESS)
    (asserts! (and (> (len updated-title) u0) (< (len updated-title) u65)) ERROR-INVALID-TITLE-LENGTH)
    (asserts! (and (> updated-dimension u0) (< updated-dimension u1000000000)) ERROR-DIMENSION-OUT-OF-BOUNDS)
    (asserts! (and (> (len updated-description) u0) (< (len updated-description) u129)) ERROR-INVALID-TITLE-LENGTH)
    (asserts! (validate-tag-collection updated-tags) ERROR-INVALID-TITLE-LENGTH)

    ;; Apply comprehensive metadata updates
    (map-set digital-asset-vault
      { asset-identifier: asset-identifier }
      (merge existing-record { 
        asset-title: updated-title, 
        dimensional-value: updated-dimension, 
        extended-description: updated-description, 
        classification-tags: updated-tags 
      })
    )
    (ok true)
  )
)

;; Removes asset completely from vault system
(define-public (delete-vault-asset (asset-identifier uint))
  (let
    (
      (target-record (unwrap! (map-get? digital-asset-vault { asset-identifier: asset-identifier }) ERROR-ASSET-NOT-FOUND))
    )
    (asserts! (does-asset-exist asset-identifier) ERROR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get creator-principal target-record) tx-sender) ERROR-UNAUTHORIZED-ACCESS)

    ;; Execute permanent removal from vault
    (map-delete digital-asset-vault { asset-identifier: asset-identifier })
    (ok true)
  )
)

