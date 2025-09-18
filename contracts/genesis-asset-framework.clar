;; genesis-asset-framework

;; -----------------------------
;; System Configuration Constants  
;; -----------------------------
(define-constant SYSTEM-OWNER tx-sender)

;; Protocol response codes for transaction validation
(define-constant ERR-ASSET-NOT-FOUND (err u301))
(define-constant ERR-DUPLICATE-REGISTRY (err u302)) 
(define-constant ERR-INVALID-TITLE (err u303))
(define-constant ERR-INVALID-MEASUREMENTS (err u304))
(define-constant ERR-UNAUTHORIZED-ACCESS (err u305))
(define-constant ERR-INVALID-RECIPIENT (err u306))
(define-constant ERR-INSUFFICIENT-PERMISSIONS (err u307))
(define-constant ERR-RESTRICTED-OPERATION (err u308))

;; -----------------------------
;; State Management Variables
;; -----------------------------
(define-data-var total-registered-assets uint u0)

;; -----------------------------
;; Core Data Mapping Structures
;; -----------------------------
;; Primary asset tracking database with comprehensive metadata storage
(define-map digital-asset-vault
  { asset-id: uint }
  {
    title: (string-ascii 64),
    current-holder: principal, 
    measurement-data: uint,
    genesis-block: uint,
    description: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32))
  }
)

;; Access control matrix for granular permission management
(define-map access-control-matrix
  { asset-id: uint, authorized-party: principal }
  { permission-status: bool }
)

;; -----------------------------
;; Internal Validation Logic
;; -----------------------------
;; Asset existence verification in registry
(define-private (asset-exists-check (asset-id uint))
  (is-some (map-get? digital-asset-vault { asset-id: asset-id }))
)

;; Ownership validation against current transaction sender
(define-private (validate-current-owner (asset-id uint) (candidate-owner principal))
  (match (map-get? digital-asset-vault { asset-id: asset-id })
    asset-record (is-eq (get current-holder asset-record) candidate-owner)
    false
  )
)

;; Classification tag format validation with length constraints
(define-private (validate-tag-structure (single-tag (string-ascii 32)))
  (and 
    (> (len single-tag) u0)
    (< (len single-tag) u33)
  )
)

;; Comprehensive classification collection validator
(define-private (validate-classification-set (tag-collection (list 10 (string-ascii 32))))
  (and
    (> (len tag-collection) u0)
    (<= (len tag-collection) u10)
    (is-eq (len (filter validate-tag-structure tag-collection)) (len tag-collection))
  )
)

;; String boundary validation with configurable limits
(define-private (check-string-constraints (input-text (string-ascii 64)) (min-bound uint) (max-bound uint))
  (and 
    (>= (len input-text) min-bound)
    (<= (len input-text) max-bound)
  )
)

;; Asset counter management and unique identifier generation
(define-private (increment-asset-counter)
  (let ((current-count (var-get total-registered-assets)))
    (var-set total-registered-assets (+ current-count u1))
    (ok current-count)
  )
)

;; Measurement data extraction utility
(define-private (get-asset-measurements (asset-id uint))
  (default-to u0 
    (get measurement-data 
      (map-get? digital-asset-vault { asset-id: asset-id })
    )
  )
)

;; -----------------------------
;; Public Interface Functions
;; -----------------------------
;; Asset registration with comprehensive metadata validation
(define-public (create-vault-entry (title (string-ascii 64)) (measurement-data uint) (description (string-ascii 128)) (classification-tags (list 10 (string-ascii 32))))
  (let
    (
      (new-asset-id (+ (var-get total-registered-assets) u1))
    )
    ;; Pre-flight validation checks
    (asserts! (and (> (len title) u0) (< (len title) u65)) ERR-INVALID-TITLE)
    (asserts! (and (> measurement-data u0) (< measurement-data u1000000000)) ERR-INVALID-MEASUREMENTS)  
    (asserts! (and (> (len description) u0) (< (len description) u129)) ERR-INVALID-TITLE)
    (asserts! (validate-classification-set classification-tags) ERR-INVALID-TITLE)

    ;; Registry insertion operation
    (map-insert digital-asset-vault
      { asset-id: new-asset-id }
      {
        title: title,
        current-holder: tx-sender,
        measurement-data: measurement-data,
        genesis-block: block-height,
        description: description,
        classification-tags: classification-tags
      }
    )

    ;; Permission initialization for asset creator
    (map-insert access-control-matrix
      { asset-id: new-asset-id, authorized-party: tx-sender }
      { permission-status: true }
    )

    ;; Counter update and return
    (var-set total-registered-assets new-asset-id)
    (ok new-asset-id)
  )
)

;; Description retrieval interface
(define-public (fetch-asset-description (asset-id uint))
  (let
    (
      (asset-record (unwrap! (map-get? digital-asset-vault { asset-id: asset-id }) ERR-ASSET-NOT-FOUND))
    )
    (ok (get description asset-record))
  )
)

;; Permission verification endpoint
(define-public (check-party-authorization (asset-id uint) (party-address principal))
  (let
    (
      (authorization-record (map-get? access-control-matrix { asset-id: asset-id, authorized-party: party-address }))
    )
    (ok (is-some authorization-record))
  )
)

;; Classification count utility function
(define-public (get-classification-count (asset-id uint))
  (let
    (
      (asset-record (unwrap! (map-get? digital-asset-vault { asset-id: asset-id }) ERR-ASSET-NOT-FOUND))
    )
    (ok (len (get classification-tags asset-record)))
  )
)

;; Title format validation service
(define-public (verify-title-compliance (title (string-ascii 64)))
  (ok (and (> (len title) u0) (<= (len title) u64)))
)

;; Ownership transfer protocol with authentication
(define-public (execute-ownership-transfer (asset-id uint) (recipient-address principal))
  (let
    (
      (asset-record (unwrap! (map-get? digital-asset-vault { asset-id: asset-id }) ERR-ASSET-NOT-FOUND))
    )
    (asserts! (asset-exists-check asset-id) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get current-holder asset-record) tx-sender) ERR-UNAUTHORIZED-ACCESS)

    ;; Registry update with new ownership data
    (map-set digital-asset-vault
      { asset-id: asset-id }
      (merge asset-record { current-holder: recipient-address })
    )
    (ok true)
  )
)

;; Asset modification interface with full validation suite
(define-public (modify-asset-metadata (asset-id uint) (updated-title (string-ascii 64)) (updated-measurements uint) (updated-description (string-ascii 128)) (updated-classifications (list 10 (string-ascii 32))))
  (let
    (
      (existing-record (unwrap! (map-get? digital-asset-vault { asset-id: asset-id }) ERR-ASSET-NOT-FOUND))
    )
    ;; Authentication and validation pipeline
    (asserts! (asset-exists-check asset-id) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get current-holder existing-record) tx-sender) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (and (> (len updated-title) u0) (< (len updated-title) u65)) ERR-INVALID-TITLE)
    (asserts! (and (> updated-measurements u0) (< updated-measurements u1000000000)) ERR-INVALID-MEASUREMENTS)
    (asserts! (and (> (len updated-description) u0) (< (len updated-description) u129)) ERR-INVALID-TITLE)
    (asserts! (validate-classification-set updated-classifications) ERR-INVALID-TITLE)

    ;; Registry modification with comprehensive data merge
    (map-set digital-asset-vault
      { asset-id: asset-id }
      (merge existing-record { 
        title: updated-title, 
        measurement-data: updated-measurements, 
        description: updated-description, 
        classification-tags: updated-classifications 
      })
    )
    (ok true)
  )
)

;; Asset removal protocol with ownership verification
(define-public (remove-vault-entry (asset-id uint))
  (let
    (
      (target-record (unwrap! (map-get? digital-asset-vault { asset-id: asset-id }) ERR-ASSET-NOT-FOUND))
    )
    (asserts! (asset-exists-check asset-id) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get current-holder target-record) tx-sender) ERR-UNAUTHORIZED-ACCESS)

    ;; Registry deletion operation
    (map-delete digital-asset-vault { asset-id: asset-id })
    (ok true)
  )
)

