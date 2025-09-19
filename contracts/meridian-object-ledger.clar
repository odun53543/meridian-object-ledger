;; meridian-object-ledger

;; This protocol manages digital specimens with comprehensive metadata tracking
;; including dimensional properties, creator attribution, and taxonomic classification

;; -----------------------------
;; PROTOCOL RESPONSE CODES
;; -----------------------------
(define-constant ERR-SPECIMEN-NOT-FOUND (err u301))
(define-constant ERR-UNAUTHORIZED-ACCESS (err u307))  
(define-constant ERR-DUPLICATE-SPECIMEN (err u302))
(define-constant ERR-INVALID-TITLE-FORMAT (err u303))
(define-constant ERR-DIMENSION-OUT-OF-RANGE (err u304))
(define-constant ERR-ACCESS-LEVEL-INSUFFICIENT (err u305))
(define-constant ERR-INVALID-TARGET-PRINCIPAL (err u306))
(define-constant ERR-VIEW-PERMISSION-DENIED (err u308))

;; Protocol administrator designation
(define-constant NEXUS-CONTROLLER tx-sender)

;; -----------------------------
;; DATA STORAGE ARCHITECTURE
;; -----------------------------
;; Global specimen counter for sequential identification
(define-data-var total-specimen-count uint u0)

;; Core specimen data structure mapping
(define-map specimen-vault
  { specimen-key: uint }
  {
    title: (string-ascii 64),
    creator: principal,
    size-metric: uint,
    genesis-block: uint,
    description: (string-ascii 128),
    taxonomy: (list 10 (string-ascii 32))
  }
)

;; Access control matrix for specimen viewing rights
(define-map access-control-matrix
  { specimen-key: uint, accessor: principal }
  { view-granted: bool }
)

;; -----------------------------
;; INTERNAL VALIDATION MECHANISMS
;; -----------------------------
;; Confirms specimen presence in vault storage
(define-private (specimen-registered? (specimen-key uint))
  (is-some (map-get? specimen-vault { specimen-key: specimen-key }))
)

;; Validates creator ownership of specified specimen
(define-private (creator-verification (specimen-key uint) (creator principal))
  (match (map-get? specimen-vault { specimen-key: specimen-key })
    specimen-data (is-eq (get creator specimen-data) creator)
    false
  )
)

;; Extracts dimensional measurement from specimen record
(define-private (extract-size-metric (specimen-key uint))
  (default-to u0 
    (get size-metric 
      (map-get? specimen-vault { specimen-key: specimen-key })
    )
  )
)

;; Validates individual taxonomy classification string
(define-private (valid-taxonomy-element? (element (string-ascii 32)))
  (and 
    (> (len element) u0)
    (< (len element) u33)
  )
)

;; Comprehensive taxonomy collection validation
(define-private (taxonomy-collection-valid? (taxonomy (list 10 (string-ascii 32))))
  (and
    (> (len taxonomy) u0)
    (<= (len taxonomy) u10)
    (is-eq (len (filter valid-taxonomy-element? taxonomy)) (len taxonomy))
  )
)

;; String boundary verification utility
(define-private (string-bounds-check (text (string-ascii 64)) (minimum uint) (maximum uint))
  (and 
    (>= (len text) minimum)
    (<= (len text) maximum)
  )
)

;; Sequential counter advancement function
(define-private (advance-specimen-counter)
  (let ((current-count (var-get total-specimen-count)))
    (var-set total-specimen-count (+ current-count u1))
    (ok current-count)
  )
)

;; -----------------------------
;; PUBLIC PROTOCOL INTERFACE
;; -----------------------------
;; Primary specimen registration endpoint
(define-public (create-new-specimen (title (string-ascii 64)) (size-metric uint) (description (string-ascii 128)) (taxonomy (list 10 (string-ascii 32))))
  (let
    (
      (next-specimen-id (+ (var-get total-specimen-count) u1))
    )
    ;; Pre-registration validation sequence
    (asserts! (and (> (len title) u0) (< (len title) u65)) ERR-INVALID-TITLE-FORMAT)
    (asserts! (and (> size-metric u0) (< size-metric u1000000000)) ERR-DIMENSION-OUT-OF-RANGE)
    (asserts! (and (> (len description) u0) (< (len description) u129)) ERR-INVALID-TITLE-FORMAT)
    (asserts! (taxonomy-collection-valid? taxonomy) ERR-INVALID-TITLE-FORMAT)

    ;; Specimen data persistence operation
    (map-insert specimen-vault
      { specimen-key: next-specimen-id }
      {
        title: title,
        creator: tx-sender,
        size-metric: size-metric,
        genesis-block: block-height,
        description: description,
        taxonomy: taxonomy
      }
    )

    ;; Creator access privilege establishment
    (map-insert access-control-matrix
      { specimen-key: next-specimen-id, accessor: tx-sender }
      { view-granted: true }
    )

    ;; Counter state update
    (var-set total-specimen-count next-specimen-id)
    (ok next-specimen-id)
  )
)

;; Specimen description retrieval function
(define-public (get-specimen-description (specimen-key uint))
  (let
    (
      (specimen-data (unwrap! (map-get? specimen-vault { specimen-key: specimen-key }) ERR-SPECIMEN-NOT-FOUND))
    )
    (ok (get description specimen-data))
  )
)

;; Access permission verification endpoint
(define-public (check-access-rights (specimen-key uint) (accessor principal))
  (let
    (
      (access-data (map-get? access-control-matrix { specimen-key: specimen-key, accessor: accessor }))
    )
    (ok (is-some access-data))
  )
)

;; Taxonomy element counting utility
(define-public (get-taxonomy-count (specimen-key uint))
  (let
    (
      (specimen-data (unwrap! (map-get? specimen-vault { specimen-key: specimen-key }) ERR-SPECIMEN-NOT-FOUND))
    )
    (ok (len (get taxonomy specimen-data)))
  )
)

;; Title format validation service
(define-public (verify-title-format (title (string-ascii 64)))
  (ok (and (> (len title) u0) (<= (len title) u64)))
)

;; Specimen ownership transfer protocol
(define-public (transfer-specimen-ownership (specimen-key uint) (new-creator principal))
  (let
    (
      (specimen-data (unwrap! (map-get? specimen-vault { specimen-key: specimen-key }) ERR-SPECIMEN-NOT-FOUND))
    )
    (asserts! (specimen-registered? specimen-key) ERR-SPECIMEN-NOT-FOUND)
    (asserts! (is-eq (get creator specimen-data) tx-sender) ERR-ACCESS-LEVEL-INSUFFICIENT)

    ;; Ownership record modification
    (map-set specimen-vault
      { specimen-key: specimen-key }
      (merge specimen-data { creator: new-creator })
    )
    (ok true)
  )
)

;; Comprehensive specimen metadata modification
(define-public (update-specimen-metadata (specimen-key uint) (new-title (string-ascii 64)) (new-size-metric uint) (new-description (string-ascii 128)) (new-taxonomy (list 10 (string-ascii 32))))
  (let
    (
      (specimen-data (unwrap! (map-get? specimen-vault { specimen-key: specimen-key }) ERR-SPECIMEN-NOT-FOUND))
    )
    ;; Authorization and validation checkpoint
    (asserts! (specimen-registered? specimen-key) ERR-SPECIMEN-NOT-FOUND)
    (asserts! (is-eq (get creator specimen-data) tx-sender) ERR-ACCESS-LEVEL-INSUFFICIENT)
    (asserts! (and (> (len new-title) u0) (< (len new-title) u65)) ERR-INVALID-TITLE-FORMAT)
    (asserts! (and (> new-size-metric u0) (< new-size-metric u1000000000)) ERR-DIMENSION-OUT-OF-RANGE)
    (asserts! (and (> (len new-description) u0) (< (len new-description) u129)) ERR-INVALID-TITLE-FORMAT)
    (asserts! (taxonomy-collection-valid? new-taxonomy) ERR-INVALID-TITLE-FORMAT)

    ;; Metadata replacement operation
    (map-set specimen-vault
      { specimen-key: specimen-key }
      (merge specimen-data { 
        title: new-title, 
        size-metric: new-size-metric, 
        description: new-description, 
        taxonomy: new-taxonomy 
      })
    )
    (ok true)
  )
)

;; Specimen vault removal protocol
(define-public (delete-specimen (specimen-key uint))
  (let
    (
      (specimen-data (unwrap! (map-get? specimen-vault { specimen-key: specimen-key }) ERR-SPECIMEN-NOT-FOUND))
    )
    (asserts! (specimen-registered? specimen-key) ERR-SPECIMEN-NOT-FOUND)
    (asserts! (is-eq (get creator specimen-data) tx-sender) ERR-ACCESS-LEVEL-INSUFFICIENT)

    ;; Vault entry elimination
    (map-delete specimen-vault { specimen-key: specimen-key })
    (ok true)
  )
)

