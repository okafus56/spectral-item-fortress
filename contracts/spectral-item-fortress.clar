;; spectral-item-fortress

;; System administrator designation (set during contract deployment)
(define-constant VAULT-OVERSEER tx-sender)

;; Error response codes for operational states
(define-constant ERR-RELIC-NOT-FOUND (err u301))
(define-constant ERR-RELIC-ALREADY-EXISTS (err u302))
(define-constant ERR-INVALID-IDENTIFIER (err u303))
(define-constant ERR-POWER-LEVEL-EXCEEDED (err u304))
(define-constant ERR-UNAUTHORIZED-ACCESS (err u305))
(define-constant ERR-INVALID-TARGET (err u306))
(define-constant ERR-OPERATION-FORBIDDEN (err u307))
(define-constant ERR-VIEW-RESTRICTED (err u308))

;; Primary data structures for relic management

;; Sequential identifier tracking for all registered relics
(define-data-var total-relic-count uint u0)

;; Access control matrix for relic viewing permissions
(define-map access-control-matrix
  { relic-id: uint, viewer: principal }
  { has-access: bool }
)

;; Central data vault for relic information storage
(define-map quantum-relic-vault
  { relic-id: uint }
  {
    title: (string-ascii 64),
    guardian: principal,
    power-rating: uint,
    creation-height: uint,
    description: (string-ascii 128),
    category-tags: (list 10 (string-ascii 32))
  }
)

;; Internal validation functions for data integrity

;; Checks if a relic exists in the vault system
(define-private (relic-record-exists (target-relic-id uint))
  (is-some (map-get? quantum-relic-vault { relic-id: target-relic-id }))
)

;; Validates individual category tag format and length
(define-private (valid-category-tag (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Validates the complete set of category tags
(define-private (valid-category-set (tags (list 10 (string-ascii 32))))
  (and
    (> (len tags) u0)
    (<= (len tags) u10)
    (is-eq (len (filter valid-category-tag tags)) (len tags))
  )
)

;; Validates text field length constraints
(define-private (check-text-limits (text (string-ascii 64)) (min-len uint) (max-len uint))
  (and 
    (>= (len text) min-len)
    (<= (len text) max-len)
  )
)

;; Retrieves power rating for a specified relic
(define-private (get-relic-power-level (target-relic-id uint))
  (default-to u0 
    (get power-rating 
      (map-get? quantum-relic-vault { relic-id: target-relic-id })
    )
  )
)

;; Increments the global relic counter and returns previous value
(define-private (increment-relic-counter)
  (let ((current-count (var-get total-relic-count)))
    (var-set total-relic-count (+ current-count u1))
    (ok current-count)
  )
)

;; Public interface functions for relic management

;; Creates and registers a new quantum relic in the vault
(define-public (create-quantum-relic 
    (relic-title (string-ascii 64)) 
    (power-level uint) 
    (relic-description (string-ascii 128)) 
    (tags (list 10 (string-ascii 32))))
  (let
    (
      (next-relic-id (+ (var-get total-relic-count) u1))
    )
    ;; Comprehensive input validation
    (asserts! (and (> (len relic-title) u0) (< (len relic-title) u65)) ERR-INVALID-IDENTIFIER)
    (asserts! (and (> power-level u0) (< power-level u1000000000)) ERR-POWER-LEVEL-EXCEEDED)
    (asserts! (and (> (len relic-description) u0) (< (len relic-description) u129)) ERR-INVALID-IDENTIFIER)
    (asserts! (valid-category-set tags) ERR-INVALID-IDENTIFIER)

    ;; Store relic data in vault
    (map-insert quantum-relic-vault
      { relic-id: next-relic-id }
      {
        title: relic-title,
        guardian: tx-sender,
        power-rating: power-level,
        creation-height: block-height,
        description: relic-description,
        category-tags: tags
      }
    )

    ;; Grant default access to creator
    (map-insert access-control-matrix
      { relic-id: next-relic-id, viewer: tx-sender }
      { has-access: true }
    )

    ;; Update counter and return new relic ID
    (var-set total-relic-count next-relic-id)
    (ok next-relic-id)
  )
)

;; Transfers guardian rights to another principal
(define-public (transfer-guardianship (target-relic-id uint) (new-guardian principal))
  (let
    (
      (relic-info (unwrap! (map-get? quantum-relic-vault { relic-id: target-relic-id }) ERR-RELIC-NOT-FOUND))
    )
    (asserts! (relic-record-exists target-relic-id) ERR-RELIC-NOT-FOUND)
    (asserts! (is-eq (get guardian relic-info) tx-sender) ERR-UNAUTHORIZED-ACCESS)

    ;; Update guardian information
    (map-set quantum-relic-vault
      { relic-id: target-relic-id }
      (merge relic-info { guardian: new-guardian })
    )
    (ok true)
  )
)

;; Updates all mutable properties of an existing relic
(define-public (modify-relic-data 
    (target-relic-id uint) 
    (new-title (string-ascii 64)) 
    (new-power-level uint) 
    (new-description (string-ascii 128)) 
    (new-tags (list 10 (string-ascii 32))))
  (let
    (
      (relic-info (unwrap! (map-get? quantum-relic-vault { relic-id: target-relic-id }) ERR-RELIC-NOT-FOUND))
    )
    ;; Authorization and validation checks
    (asserts! (relic-record-exists target-relic-id) ERR-RELIC-NOT-FOUND)
    (asserts! (is-eq (get guardian relic-info) tx-sender) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (and (> (len new-title) u0) (< (len new-title) u65)) ERR-INVALID-IDENTIFIER)
    (asserts! (and (> new-power-level u0) (< new-power-level u1000000000)) ERR-POWER-LEVEL-EXCEEDED)
    (asserts! (and (> (len new-description) u0) (< (len new-description) u129)) ERR-INVALID-IDENTIFIER)
    (asserts! (valid-category-set new-tags) ERR-INVALID-IDENTIFIER)

    ;; Apply updates to relic record
    (map-set quantum-relic-vault
      { relic-id: target-relic-id }
      (merge relic-info { 
        title: new-title, 
        power-rating: new-power-level, 
        description: new-description, 
        category-tags: new-tags 
      })
    )
    (ok true)
  )
)

;; Permanently removes a relic from the vault
(define-public (destroy-relic-record (target-relic-id uint))
  (let
    (
      (relic-info (unwrap! (map-get? quantum-relic-vault { relic-id: target-relic-id }) ERR-RELIC-NOT-FOUND))
    )
    (asserts! (relic-record-exists target-relic-id) ERR-RELIC-NOT-FOUND)
    (asserts! (is-eq (get guardian relic-info) tx-sender) ERR-UNAUTHORIZED-ACCESS)

    ;; Remove relic from vault storage
    (map-delete quantum-relic-vault { relic-id: target-relic-id })
    (ok true)
  )
)

;; Retrieves the descriptive text of a specified relic
(define-public (get-relic-description (target-relic-id uint))
  (let
    (
      (relic-info (unwrap! (map-get? quantum-relic-vault { relic-id: target-relic-id }) ERR-RELIC-NOT-FOUND))
    )
    (ok (get description relic-info))
  )
)

;; Checks if a viewer has access permissions for a relic
(define-public (check-viewer-access (target-relic-id uint) (viewer principal))
  (let
    (
      (access-record (map-get? access-control-matrix { relic-id: target-relic-id, viewer: viewer }))
    )
    (ok (is-some access-record))
  )
)

;; Counts the number of category tags assigned to a relic
(define-public (count-relic-categories (target-relic-id uint))
  (let
    (
      (relic-info (unwrap! (map-get? quantum-relic-vault { relic-id: target-relic-id }) ERR-RELIC-NOT-FOUND))
    )
    (ok (len (get category-tags relic-info)))
  )
)

;; Validates title format according to system requirements
(define-public (validate-relic-title (title (string-ascii 64)))
  (ok (and (> (len title) u0) (<= (len title) u64)))
)

