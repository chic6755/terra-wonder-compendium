;; terra-wonder-compendium

;; =========================================
;; System Administrator and Authority Management
;; =========================================

;; Contract deployer becomes supreme vault administrator
(define-constant SUPREME-VAULT-ADMINISTRATOR tx-sender)

;; =========================================
;; Error Response Definitions and Status Codes
;; =========================================

;; Authentication and authorization errors
(define-constant ERR-UNAUTHORIZED-ACCESS-DENIED (err u305))
(define-constant ERR-ADMINISTRATIVE-PRIVILEGE-REQUIRED (err u307))

;; Data validation and integrity errors
(define-constant ERR-INVALID-SPECIMEN-MEASUREMENTS (err u304))
(define-constant ERR-INVALID-RECIPIENT-ADDRESS (err u306))
(define-constant ERR-SPECIMEN-IDENTIFIER-NOT-FOUND (err u301))
(define-constant ERR-SPECIMEN-ALREADY-REGISTERED (err u302))
(define-constant ERR-INVALID-SPECIMEN-DESIGNATION (err u303))
(define-constant ERR-VIEWING-PRIVILEGES-DENIED (err u308))

;; =========================================
;; Global State Variables and Counters
;; =========================================

;; Master counter for tracking total vault specimens
(define-data-var vault-specimen-registry-count uint u0)

;; =========================================
;; Data Structure Mappings and Storage
;; =========================================

;; Core specimen repository with comprehensive metadata
(define-map vault-specimen-repository
  { specimen-id: uint }
  {
    designation: (string-ascii 64),
    originator: principal,
    measurement-value: uint,
    registration-height: uint,
    descriptive-metadata: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32))
  }
)

;; Access control matrix for viewing permissions
(define-map specimen-access-control
  { specimen-id: uint, authorized-viewer: principal }
  { viewing-granted: bool }
)

;; =========================================
;; Private Utility and Validation Functions
;; =========================================

;; Verification function to confirm specimen existence in vault
(define-private (specimen-exists-in-vault? (specimen-id uint))
  (is-some (map-get? vault-specimen-repository { specimen-id: specimen-id }))
)

;; Authorization checker for specimen originator rights
(define-private (verify-originator-authority? (specimen-id uint) (requesting-principal principal))
  (match (map-get? vault-specimen-repository { specimen-id: specimen-id })
    specimen-record (is-eq (get originator specimen-record) requesting-principal)
    false
  )
)

;; Measurement value extraction utility
(define-private (extract-specimen-measurements (specimen-id uint))
  (default-to u0 
    (get measurement-value 
      (map-get? vault-specimen-repository { specimen-id: specimen-id })
    )
  )
)

;; Classification tag validation system
(define-private (validate-classification-tag-format? (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Comprehensive classification tags validation
(define-private (validate-all-classification-tags? (tags (list 10 (string-ascii 32))))
  (and
    (> (len tags) u0)
    (<= (len tags) u10)
    (is-eq (len (filter validate-classification-tag-format? tags)) (len tags))
  )
)

;; String field length validation utility
(define-private (validate-string-boundaries (text-content (string-ascii 64)) (min-length uint) (max-length uint))
  (and 
    (>= (len text-content) min-length)
    (<= (len text-content) max-length)
  )
)

;; Registry counter increment and previous value retrieval
(define-private (increment-vault-registry-counter)
  (let ((previous-count (var-get vault-specimen-registry-count)))
    (var-set vault-specimen-registry-count (+ previous-count u1))
    (ok previous-count)
  )
)

;; =========================================
;; Public Interface Functions and Operations
;; =========================================

;; Primary specimen registration function with comprehensive validation
(define-public (register-vault-specimen (designation (string-ascii 64)) (measurement-value uint) (descriptive-metadata (string-ascii 128)) (classification-tags (list 10 (string-ascii 32))))
  (let
    (
      (next-specimen-id (+ (var-get vault-specimen-registry-count) u1))
    )
    ;; Comprehensive input validation checks
    (asserts! (and (> (len designation) u0) (< (len designation) u65)) ERR-INVALID-SPECIMEN-DESIGNATION)
    (asserts! (and (> measurement-value u0) (< measurement-value u1000000000)) ERR-INVALID-SPECIMEN-MEASUREMENTS)
    (asserts! (and (> (len descriptive-metadata) u0) (< (len descriptive-metadata) u129)) ERR-INVALID-SPECIMEN-DESIGNATION)
    (asserts! (validate-all-classification-tags? classification-tags) ERR-INVALID-SPECIMEN-DESIGNATION)

    ;; Insert new specimen record into vault repository
    (map-insert vault-specimen-repository
      { specimen-id: next-specimen-id }
      {
        designation: designation,
        originator: tx-sender,
        measurement-value: measurement-value,
        registration-height: block-height,
        descriptive-metadata: descriptive-metadata,
        classification-tags: classification-tags
      }
    )

    ;; Grant default viewing privileges to originator
    (map-insert specimen-access-control
      { specimen-id: next-specimen-id, authorized-viewer: tx-sender }
      { viewing-granted: true }
    )

    ;; Update global registry counter
    (var-set vault-specimen-registry-count next-specimen-id)
    (ok next-specimen-id)
  )
)

;; Specimen metadata retrieval function
(define-public (fetch-specimen-metadata (specimen-id uint))
  (let
    (
      (specimen-record (unwrap! (map-get? vault-specimen-repository { specimen-id: specimen-id }) ERR-SPECIMEN-IDENTIFIER-NOT-FOUND))
    )
    (ok (get descriptive-metadata specimen-record))
  )
)

;; Viewing permission verification function
(define-public (check-viewer-authorization (specimen-id uint) (viewer-principal principal))
  (let
    (
      (permission-record (map-get? specimen-access-control { specimen-id: specimen-id, authorized-viewer: viewer-principal }))
    )
    (ok (is-some permission-record))
  )
)

;; Classification tag counting utility
(define-public (calculate-classification-tag-count (specimen-id uint))
  (let
    (
      (specimen-record (unwrap! (map-get? vault-specimen-repository { specimen-id: specimen-id }) ERR-SPECIMEN-IDENTIFIER-NOT-FOUND))
    )
    (ok (len (get classification-tags specimen-record)))
  )
)

;; Designation format validation function
(define-public (validate-designation-format (designation (string-ascii 64)))
  (ok (and (> (len designation) u0) (<= (len designation) u64)))
)

;; Specimen ownership transfer function
(define-public (transfer-specimen-ownership (specimen-id uint) (new-originator principal))
  (let
    (
      (specimen-record (unwrap! (map-get? vault-specimen-repository { specimen-id: specimen-id }) ERR-SPECIMEN-IDENTIFIER-NOT-FOUND))
    )
    (asserts! (specimen-exists-in-vault? specimen-id) ERR-SPECIMEN-IDENTIFIER-NOT-FOUND)
    (asserts! (is-eq (get originator specimen-record) tx-sender) ERR-UNAUTHORIZED-ACCESS-DENIED)

    ;; Execute ownership transfer
    (map-set vault-specimen-repository
      { specimen-id: specimen-id }
      (merge specimen-record { originator: new-originator })
    )
    (ok true)
  )
)

;; Comprehensive specimen metadata update function
(define-public (update-specimen-metadata (specimen-id uint) (new-designation (string-ascii 64)) (new-measurement-value uint) (new-descriptive-metadata (string-ascii 128)) (new-classification-tags (list 10 (string-ascii 32))))
  (let
    (
      (specimen-record (unwrap! (map-get? vault-specimen-repository { specimen-id: specimen-id }) ERR-SPECIMEN-IDENTIFIER-NOT-FOUND))
    )
    ;; Authorization and validation checks
    (asserts! (specimen-exists-in-vault? specimen-id) ERR-SPECIMEN-IDENTIFIER-NOT-FOUND)
    (asserts! (is-eq (get originator specimen-record) tx-sender) ERR-UNAUTHORIZED-ACCESS-DENIED)
    (asserts! (and (> (len new-designation) u0) (< (len new-designation) u65)) ERR-INVALID-SPECIMEN-DESIGNATION)
    (asserts! (and (> new-measurement-value u0) (< new-measurement-value u1000000000)) ERR-INVALID-SPECIMEN-MEASUREMENTS)
    (asserts! (and (> (len new-descriptive-metadata) u0) (< (len new-descriptive-metadata) u129)) ERR-INVALID-SPECIMEN-DESIGNATION)
    (asserts! (validate-all-classification-tags? new-classification-tags) ERR-INVALID-SPECIMEN-DESIGNATION)

    ;; Execute comprehensive metadata update
    (map-set vault-specimen-repository
      { specimen-id: specimen-id }
      (merge specimen-record { 
        designation: new-designation, 
        measurement-value: new-measurement-value, 
        descriptive-metadata: new-descriptive-metadata, 
        classification-tags: new-classification-tags 
      })
    )
    (ok true)
  )
)

;; Specimen removal and vault purging function
(define-public (remove-specimen-from-vault (specimen-id uint))
  (let
    (
      (specimen-record (unwrap! (map-get? vault-specimen-repository { specimen-id: specimen-id }) ERR-SPECIMEN-IDENTIFIER-NOT-FOUND))
    )
    (asserts! (specimen-exists-in-vault? specimen-id) ERR-SPECIMEN-IDENTIFIER-NOT-FOUND)
    (asserts! (is-eq (get originator specimen-record) tx-sender) ERR-UNAUTHORIZED-ACCESS-DENIED)

    ;; Execute permanent specimen removal
    (map-delete vault-specimen-repository { specimen-id: specimen-id })
    (ok true)
  )
)

