;; temporal-treasure-matrix
;; Implements secure artifact lifecycle management including registration, modification,
;; ownership transfers, and permission-based viewing restrictions.

;; -----------------------------
;; System Configuration Constants
;; -----------------------------

;; Primary system controller established during contract deployment
(define-constant GENESIS-CONTROLLER tx-sender)

;; Operation result codes for standardized error handling
(define-constant FAULT-INVALID-IDENTIFIER (err u303))
(define-constant FAULT-INVALID-SCALE (err u304))
(define-constant FAULT-UNAUTHORIZED-ACCESS (err u305))
(define-constant FAULT-INVALID-RECIPIENT (err u306))
(define-constant FAULT-ADMIN-ONLY-OPERATION (err u307))
(define-constant FAULT-SECURITY-BREACH (err u308))
(define-constant FAULT-ARTIFACT-MISSING (err u301))
(define-constant FAULT-DUPLICATE-REGISTRATION (err u302))

;; -----------------------------
;; Global State Variables
;; -----------------------------

;; Registry counter for sequential artifact identification
(define-data-var total-registered-artifacts uint u0)

;; -----------------------------
;; Data Structure Definitions
;; -----------------------------

;; Primary artifact registry mapping structure
(define-map ethereal-artifact-registry
  { artifact-id: uint }
  {
    identifier-string: (string-ascii 64),
    creator-principal: principal,
    scale-factor: uint,
    creation-block: uint,
    descriptive-metadata: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32))
  }
)

;; Access control matrix for viewing permissions
(define-map viewing-authorization-grid
  { artifact-id: uint, authorized-viewer: principal }
  { viewing-granted: bool }
)

;; -----------------------------
;; Internal Utility Functions
;; -----------------------------

;; Validates creator ownership of specified artifact
(define-private (confirm-creator-authority? (artifact-id uint) (claiming-creator principal))
  (match (map-get? ethereal-artifact-registry { artifact-id: artifact-id })
    registry-record (is-eq (get creator-principal registry-record) claiming-creator)
    false
  )
)

;; Retrieves scale factor for specified artifact
(define-private (retrieve-scale-value (artifact-id uint))
  (default-to u0 
    (get scale-factor 
      (map-get? ethereal-artifact-registry { artifact-id: artifact-id })
    )
  )
)

;; Validates individual classification tag format
(define-private (verify-tag-format? (classification-tag (string-ascii 32)))
  (and 
    (> (len classification-tag) u0)
    (< (len classification-tag) u33)
  )
)

;; Validates complete classification tag collection
(define-private (verify-tag-collection? (classification-tags (list 10 (string-ascii 32))))
  (and
    (> (len classification-tags) u0)
    (<= (len classification-tags) u10)
    (is-eq (len (filter verify-tag-format? classification-tags)) (len classification-tags))
  )
)

;; Validates string length within specified boundaries
(define-private (verify-string-boundaries (text-string (string-ascii 64)) (minimum-length uint) (maximum-length uint))
  (and 
    (>= (len text-string) minimum-length)
    (<= (len text-string) maximum-length)
  )
)

;; Safely increments the artifact counter
(define-private (advance-artifact-counter)
  (let ((current-counter (var-get total-registered-artifacts)))
    (var-set total-registered-artifacts (+ current-counter u1))
    (ok current-counter)
  )
)

;; Verifies artifact existence in registry
(define-private (artifact-exists-in-registry? (artifact-id uint))
  (is-some (map-get? ethereal-artifact-registry { artifact-id: artifact-id }))
)

;; -----------------------------
;; Public Interface Functions
;; -----------------------------

;; Validates identifier string format compliance
(define-public (validate-identifier-format (identifier-string (string-ascii 64)))
  (ok (and (> (len identifier-string) u0) (<= (len identifier-string) u64)))
)

;; Executes ownership transfer to designated recipient
(define-public (execute-artifact-transfer (artifact-id uint) (recipient-principal principal))
  (let
    (
      (registry-record (unwrap! (map-get? ethereal-artifact-registry { artifact-id: artifact-id }) FAULT-ARTIFACT-MISSING))
    )
    (asserts! (artifact-exists-in-registry? artifact-id) FAULT-ARTIFACT-MISSING)
    (asserts! (is-eq (get creator-principal registry-record) tx-sender) FAULT-UNAUTHORIZED-ACCESS)

    ;; Execute registry update with new owner
    (map-set ethereal-artifact-registry
      { artifact-id: artifact-id }
      (merge registry-record { creator-principal: recipient-principal })
    )
    (ok true)
  )
)

;; Permanently removes artifact from registry
(define-public (purge-artifact-record (artifact-id uint))
  (let
    (
      (registry-record (unwrap! (map-get? ethereal-artifact-registry { artifact-id: artifact-id }) FAULT-ARTIFACT-MISSING))
    )
    (asserts! (artifact-exists-in-registry? artifact-id) FAULT-ARTIFACT-MISSING)
    (asserts! (is-eq (get creator-principal registry-record) tx-sender) FAULT-UNAUTHORIZED-ACCESS)

    ;; Execute permanent deletion
    (map-delete ethereal-artifact-registry { artifact-id: artifact-id })
    (ok true)
  )
)

;; Retrieves descriptive metadata for specified artifact
(define-public (retrieve-artifact-metadata (artifact-id uint))
  (let
    (
      (registry-record (unwrap! (map-get? ethereal-artifact-registry { artifact-id: artifact-id }) FAULT-ARTIFACT-MISSING))
    )
    (ok (get descriptive-metadata registry-record))
  )
)

;; Validates viewing authorization for specified user
(define-public (confirm-viewing-authorization (artifact-id uint) (requesting-viewer principal))
  (let
    (
      (authorization-record (map-get? viewing-authorization-grid { artifact-id: artifact-id, authorized-viewer: requesting-viewer }))
    )
    (ok (is-some authorization-record))
  )
)

;; Calculates total classification tags for artifact
(define-public (calculate-tag-quantity (artifact-id uint))
  (let
    (
      (registry-record (unwrap! (map-get? ethereal-artifact-registry { artifact-id: artifact-id }) FAULT-ARTIFACT-MISSING))
    )
    (ok (len (get classification-tags registry-record)))
  )
)

;; Registers new artifact in the ethereal ledger
(define-public (register-ethereal-artifact 
    (identifier-string (string-ascii 64)) 
    (scale-factor uint) 
    (descriptive-metadata (string-ascii 128)) 
    (classification-tags (list 10 (string-ascii 32))))
  (let
    (
      (next-artifact-id (+ (var-get total-registered-artifacts) u1))
    )
    ;; Comprehensive input validation sequence
    (asserts! (and (> (len identifier-string) u0) (< (len identifier-string) u65)) FAULT-INVALID-IDENTIFIER)
    (asserts! (and (> scale-factor u0) (< scale-factor u1000000000)) FAULT-INVALID-SCALE)
    (asserts! (and (> (len descriptive-metadata) u0) (< (len descriptive-metadata) u129)) FAULT-INVALID-IDENTIFIER)
    (asserts! (verify-tag-collection? classification-tags) FAULT-INVALID-IDENTIFIER)

    ;; Create new registry entry
    (map-insert ethereal-artifact-registry
      { artifact-id: next-artifact-id }
      {
        identifier-string: identifier-string,
        creator-principal: tx-sender,
        scale-factor: scale-factor,
        creation-block: block-height,
        descriptive-metadata: descriptive-metadata,
        classification-tags: classification-tags
      }
    )

    ;; Initialize creator viewing permissions
    (map-insert viewing-authorization-grid
      { artifact-id: next-artifact-id, authorized-viewer: tx-sender }
      { viewing-granted: true }
    )

    ;; Update global counter and return new identifier
    (var-set total-registered-artifacts next-artifact-id)
    (ok next-artifact-id)
  )
)

;; Updates existing artifact properties
(define-public (update-artifact-properties 
    (artifact-id uint) 
    (revised-identifier (string-ascii 64)) 
    (revised-scale uint) 
    (revised-metadata (string-ascii 128)) 
    (revised-tags (list 10 (string-ascii 32))))
  (let
    (
      (registry-record (unwrap! (map-get? ethereal-artifact-registry { artifact-id: artifact-id }) FAULT-ARTIFACT-MISSING))
    )
    ;; Authorization and validation checks
    (asserts! (artifact-exists-in-registry? artifact-id) FAULT-ARTIFACT-MISSING)
    (asserts! (is-eq (get creator-principal registry-record) tx-sender) FAULT-UNAUTHORIZED-ACCESS)
    (asserts! (and (> (len revised-identifier) u0) (< (len revised-identifier) u65)) FAULT-INVALID-IDENTIFIER)
    (asserts! (and (> revised-scale u0) (< revised-scale u1000000000)) FAULT-INVALID-SCALE)
    (asserts! (and (> (len revised-metadata) u0) (< (len revised-metadata) u129)) FAULT-INVALID-IDENTIFIER)
    (asserts! (verify-tag-collection? revised-tags) FAULT-INVALID-IDENTIFIER)

    ;; Execute registry update
    (map-set ethereal-artifact-registry
      { artifact-id: artifact-id }
      (merge registry-record { 
        identifier-string: revised-identifier, 
        scale-factor: revised-scale, 
        descriptive-metadata: revised-metadata, 
        classification-tags: revised-tags 
      })
    )
    (ok true)
  )
)

