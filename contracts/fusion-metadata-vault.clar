;; fusion-metadata-vault

;; =========================================
;; Administrative Control Framework
;; =========================================
(define-constant NEXUS-CONTROLLER tx-sender)

;; =========================================
;; Digital Asset Registry Core Storage
;; =========================================
(define-map digital-asset-registry
  { asset-key: uint }
  {
    asset-label: (string-ascii 64),
    creator-principal: principal,
    scale-factor: uint,
    creation-block: uint,
    metadata-description: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32))
  }
)

;; Global registry counter for unique asset identification
(define-data-var total-registered-assets uint u0)

;; =========================================
;; Access Control Permission Matrix
;; =========================================
(define-map access-control-matrix
  { asset-key: uint, accessor-principal: principal }
  { access-granted: bool }
)

;; =========================================
;; System Error Response Definitions
;; =========================================
(define-constant ERR-ASSET-NOT-FOUND (err u301))
(define-constant ERR-ASSET-EXISTS (err u302))
(define-constant ERR-INVALID-LABEL (err u303))
(define-constant ERR-INVALID-SCALE (err u304))
(define-constant ERR-ACCESS-DENIED (err u305))
(define-constant ERR-INVALID-RECIPIENT (err u306))
(define-constant ERR-CONTROLLER-ONLY (err u307))
(define-constant ERR-NO-ACCESS-RIGHTS (err u308))

;; =========================================
;; Private Utility Functions Layer
;; =========================================

;; Validation function for tag classification requirements
(define-private (validate-tag-structure? (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Asset existence verification mechanism
(define-private (asset-registry-contains? (asset-key uint))
  (is-some (map-get? digital-asset-registry { asset-key: asset-key }))
)

;; Creator authentication verification process
(define-private (verify-creator-identity? (asset-key uint) (creator-principal principal))
  (match (map-get? digital-asset-registry { asset-key: asset-key })
    asset-record (is-eq (get creator-principal asset-record) creator-principal)
    false
  )
)

;; Asset scale factor extraction utility
(define-private (extract-asset-scale (asset-key uint))
  (default-to u0 
    (get scale-factor 
      (map-get? digital-asset-registry { asset-key: asset-key })
    )
  )
)

;; Text field length validation helper
(define-private (validate-string-boundaries (text-input (string-ascii 64)) (min-len uint) (max-len uint))
  (and 
    (>= (len text-input) min-len)
    (<= (len text-input) max-len)
  )
)

;; Registry counter increment and retrieval function
(define-private (increment-asset-counter)
  (let ((current-total (var-get total-registered-assets)))
    (var-set total-registered-assets (+ current-total u1))
    (ok current-total)
  )
)

;; Classification tags validation processor
(define-private (validate-tag-collection? (tag-list (list 10 (string-ascii 32))))
  (and
    (> (len tag-list) u0)
    (<= (len tag-list) u10)
    (is-eq (len (filter validate-tag-structure? tag-list)) (len tag-list))
  )
)

;; =========================================
;; Public Interface Functions
;; =========================================

;; Asset label compliance verification endpoint
(define-public (check-label-validity (label (string-ascii 64)))
  (ok (and (> (len label) u0) (<= (len label) u64)))
)

;; Primary asset registration interface
(define-public (register-digital-asset (label (string-ascii 64)) (scale-factor uint) (metadata-description (string-ascii 128)) (classification-tags (list 10 (string-ascii 32))))
  (let
    (
      (next-asset-id (+ (var-get total-registered-assets) u1))
    )
    ;; Input validation checkpoint
    (asserts! (and (> (len label) u0) (< (len label) u65)) ERR-INVALID-LABEL)
    (asserts! (and (> scale-factor u0) (< scale-factor u1000000000)) ERR-INVALID-SCALE)
    (asserts! (and (> (len metadata-description) u0) (< (len metadata-description) u129)) ERR-INVALID-LABEL)
    (asserts! (validate-tag-collection? classification-tags) ERR-INVALID-LABEL)

    ;; Asset registry insertion process
    (map-insert digital-asset-registry
      { asset-key: next-asset-id }
      {
        asset-label: label,
        creator-principal: tx-sender,
        scale-factor: scale-factor,
        creation-block: block-height,
        metadata-description: metadata-description,
        classification-tags: classification-tags
      }
    )

    ;; Default access permission establishment
    (map-insert access-control-matrix
      { asset-key: next-asset-id, accessor-principal: tx-sender }
      { access-granted: true }
    )

    ;; Registry statistics update
    (var-set total-registered-assets next-asset-id)
    (ok next-asset-id)
  )
)

;; Asset metadata description retrieval service
(define-public (fetch-asset-metadata (asset-key uint))
  (let
    (
      (asset-record (unwrap! (map-get? digital-asset-registry { asset-key: asset-key }) ERR-ASSET-NOT-FOUND))
    )
    (ok (get metadata-description asset-record))
  )
)

;; Access permission verification interface
(define-public (validate-accessor-rights (asset-key uint) (accessor-principal principal))
  (let
    (
      (permission-record (map-get? access-control-matrix { asset-key: asset-key, accessor-principal: accessor-principal }))
    )
    (ok (is-some permission-record))
  )
)

;; Classification tag count determination
(define-public (determine-tag-quantity (asset-key uint))
  (let
    (
      (asset-record (unwrap! (map-get? digital-asset-registry { asset-key: asset-key }) ERR-ASSET-NOT-FOUND))
    )
    (ok (len (get classification-tags asset-record)))
  )
)

;; Asset ownership transfer mechanism
(define-public (transfer-asset-ownership (asset-key uint) (new-creator principal))
  (let
    (
      (asset-record (unwrap! (map-get? digital-asset-registry { asset-key: asset-key }) ERR-ASSET-NOT-FOUND))
    )
    (asserts! (asset-registry-contains? asset-key) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get creator-principal asset-record) tx-sender) ERR-ACCESS-DENIED)

    ;; Ownership record modification
    (map-set digital-asset-registry
      { asset-key: asset-key }
      (merge asset-record { creator-principal: new-creator })
    )
    (ok true)
  )
)

;; Comprehensive asset metadata update interface
(define-public (update-asset-properties (asset-key uint) (new-label (string-ascii 64)) (new-scale uint) (new-description (string-ascii 128)) (new-tags (list 10 (string-ascii 32))))
  (let
    (
      (asset-record (unwrap! (map-get? digital-asset-registry { asset-key: asset-key }) ERR-ASSET-NOT-FOUND))
    )
    ;; Authorization and validation procedures
    (asserts! (asset-registry-contains? asset-key) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get creator-principal asset-record) tx-sender) ERR-ACCESS-DENIED)
    (asserts! (and (> (len new-label) u0) (< (len new-label) u65)) ERR-INVALID-LABEL)
    (asserts! (and (> new-scale u0) (< new-scale u1000000000)) ERR-INVALID-SCALE)
    (asserts! (and (> (len new-description) u0) (< (len new-description) u129)) ERR-INVALID-LABEL)
    (asserts! (validate-tag-collection? new-tags) ERR-INVALID-LABEL)

    ;; Asset record modification process
    (map-set digital-asset-registry
      { asset-key: asset-key }
      (merge asset-record { 
        asset-label: new-label, 
        scale-factor: new-scale, 
        metadata-description: new-description, 
        classification-tags: new-tags 
      })
    )
    (ok true)
  )
)

;; Asset removal from registry operation
(define-public (remove-asset-from-registry (asset-key uint))
  (let
    (
      (asset-record (unwrap! (map-get? digital-asset-registry { asset-key: asset-key }) ERR-ASSET-NOT-FOUND))
    )
    (asserts! (asset-registry-contains? asset-key) ERR-ASSET-NOT-FOUND)
    (asserts! (is-eq (get creator-principal asset-record) tx-sender) ERR-ACCESS-DENIED)

    ;; Registry entry deletion process
    (map-delete digital-asset-registry { asset-key: asset-key })
    (ok true)
  )
)

