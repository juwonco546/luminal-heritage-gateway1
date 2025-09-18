;; Luminal-Heritage-Gateway
;; Implements ownership protocols and access control mechanisms for archived digital assets

;; Error handling constants for operation feedback
(define-constant ERR-ARCHIVE-NOT-FOUND (err u301))
(define-constant ERR-DUPLICATE-ARCHIVE (err u302))  
(define-constant ERR-INVALID-LABEL (err u303))
(define-constant ERR-INVALID-SIZE (err u304))
(define-constant ERR-AUTH-FAILURE (err u305))
(define-constant ERR-BAD-RECIPIENT (err u306))
(define-constant ERR-ADMIN-ONLY (err u307))
(define-constant ERR-NO-PERMISSIONS (err u308))

;; Contract deployer becomes system administrator
(define-constant VAULT-ADMIN tx-sender)

;; Global archive counter for unique identification
(define-data-var total-archives uint u0)

;; Main storage for digital artifact records
(define-map digital-artifacts
  { archive-id: uint }
  {
    asset-label: (string-ascii 64),
    current-curator: principal,
    storage-size: uint,
    creation-block: uint,
    descriptive-text: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32))
  }
)

;; Access control registry for artifact permissions
(define-map curator-access
  { archive-id: uint, user-address: principal }
  { has-access: bool }
)

;; Verification function to check if archive exists in vault
(define-private (archive-in-vault? (archive-id uint))
  (is-some (map-get? digital-artifacts { archive-id: archive-id }))
)

;; Authentication function for curator verification
(define-private (validate-curator? (archive-id uint) (curator-address principal))
  (match (map-get? digital-artifacts { archive-id: archive-id })
    artifact-info (is-eq (get current-curator artifact-info) curator-address)
    false
  )
)

;; Tag collection validation logic
(define-private (verify-tag-collection? (tag-list (list 10 (string-ascii 32))))
  (and
    (> (len tag-list) u0)
    (<= (len tag-list) u10)
    (is-eq (len (filter check-tag-format? tag-list)) (len tag-list))
  )
)

;; Individual tag format checker
(define-private (check-tag-format? (single-tag (string-ascii 32)))
  (and 
    (> (len single-tag) u0)
    (< (len single-tag) u33)
  )
)

;; String length boundary validation utility
(define-private (check-string-bounds (text-input (string-ascii 64)) (min-chars uint) (max-chars uint))
  (and 
    (>= (len text-input) min-chars)
    (<= (len text-input) max-chars)
  )
)

;; Archive counter increment mechanism
(define-private (increment-archive-counter)
  (let ((current-count (var-get total-archives)))
    (var-set total-archives (+ current-count u1))
    (ok current-count)
  )
)

;; Size specification retrieval function
(define-private (get-archive-size (archive-id uint))
  (default-to u0 
    (get storage-size 
      (map-get? digital-artifacts { archive-id: archive-id })
    )
  )
)

;; Public function to store new digital artifact in vault
(define-public (store-digital-artifact (asset-label (string-ascii 64)) (storage-size uint) (descriptive-text (string-ascii 128)) (classification-tags (list 10 (string-ascii 32))))
  (let
    (
      (next-archive-id (+ (var-get total-archives) u1))
    )
    ;; Comprehensive input validation
    (asserts! (and (> (len asset-label) u0) (< (len asset-label) u65)) ERR-INVALID-LABEL)
    (asserts! (and (> storage-size u0) (< storage-size u1000000000)) ERR-INVALID-SIZE)
    (asserts! (and (> (len descriptive-text) u0) (< (len descriptive-text) u129)) ERR-INVALID-LABEL)
    (asserts! (verify-tag-collection? classification-tags) ERR-INVALID-LABEL)

    ;; Insert new record into vault storage
    (map-insert digital-artifacts
      { archive-id: next-archive-id }
      {
        asset-label: asset-label,
        current-curator: tx-sender,
        storage-size: storage-size,
        creation-block: block-height,
        descriptive-text: descriptive-text,
        classification-tags: classification-tags
      }
    )

    ;; Grant initial access to creator
    (map-insert curator-access
      { archive-id: next-archive-id, user-address: tx-sender }
      { has-access: true }
    )

    ;; Update global counter
    (var-set total-archives next-archive-id)
    (ok next-archive-id)
  )
)

;; Public function to fetch artifact description
(define-public (fetch-artifact-description (archive-id uint))
  (let
    (
      (artifact-info (unwrap! (map-get? digital-artifacts { archive-id: archive-id }) ERR-ARCHIVE-NOT-FOUND))
    )
    (ok (get descriptive-text artifact-info))
  )
)

;; Public function to check user access status
(define-public (check-user-access (archive-id uint) (user-address principal))
  (let
    (
      (access-info (map-get? curator-access { archive-id: archive-id, user-address: user-address }))
    )
    (ok (is-some access-info))
  )
)

;; Public function to count classification tags
(define-public (enumerate-classifications (archive-id uint))
  (let
    (
      (artifact-info (unwrap! (map-get? digital-artifacts { archive-id: archive-id }) ERR-ARCHIVE-NOT-FOUND))
    )
    (ok (len (get classification-tags artifact-info)))
  )
)

;; Public function to validate label format
(define-public (check-label-validity (asset-label (string-ascii 64)))
  (ok (and (> (len asset-label) u0) (<= (len asset-label) u64)))
)

;; Public function for curator transfer operation
(define-public (reassign-curator (archive-id uint) (new-curator principal))
  (let
    (
      (artifact-info (unwrap! (map-get? digital-artifacts { archive-id: archive-id }) ERR-ARCHIVE-NOT-FOUND))
    )
    (asserts! (archive-in-vault? archive-id) ERR-ARCHIVE-NOT-FOUND)
    (asserts! (is-eq (get current-curator artifact-info) tx-sender) ERR-AUTH-FAILURE)

    ;; Execute curator transfer
    (map-set digital-artifacts
      { archive-id: archive-id }
      (merge artifact-info { current-curator: new-curator })
    )
    (ok true)
  )
)

;; Public function for comprehensive artifact modification
(define-public (modify-artifact-metadata (archive-id uint) (updated-label (string-ascii 64)) (updated-size uint) (updated-description (string-ascii 128)) (updated-tags (list 10 (string-ascii 32))))
  (let
    (
      (artifact-info (unwrap! (map-get? digital-artifacts { archive-id: archive-id }) ERR-ARCHIVE-NOT-FOUND))
    )
    ;; Authorization and validation checks
    (asserts! (archive-in-vault? archive-id) ERR-ARCHIVE-NOT-FOUND)
    (asserts! (is-eq (get current-curator artifact-info) tx-sender) ERR-AUTH-FAILURE)
    (asserts! (and (> (len updated-label) u0) (< (len updated-label) u65)) ERR-INVALID-LABEL)
    (asserts! (and (> updated-size u0) (< updated-size u1000000000)) ERR-INVALID-SIZE)
    (asserts! (and (> (len updated-description) u0) (< (len updated-description) u129)) ERR-INVALID-LABEL)
    (asserts! (verify-tag-collection? updated-tags) ERR-INVALID-LABEL)

    ;; Apply metadata updates
    (map-set digital-artifacts
      { archive-id: archive-id }
      (merge artifact-info { 
        asset-label: updated-label, 
        storage-size: updated-size, 
        descriptive-text: updated-description, 
        classification-tags: updated-tags 
      })
    )
    (ok true)
  )
)

;; Public function to remove artifact from vault
(define-public (purge-artifact (archive-id uint))
  (let
    (
      (artifact-info (unwrap! (map-get? digital-artifacts { archive-id: archive-id }) ERR-ARCHIVE-NOT-FOUND))
    )
    (asserts! (archive-in-vault? archive-id) ERR-ARCHIVE-NOT-FOUND)
    (asserts! (is-eq (get current-curator artifact-info) tx-sender) ERR-AUTH-FAILURE)

    ;; Execute removal from vault
    (map-delete digital-artifacts { archive-id: archive-id })
    (ok true)
  )
)

