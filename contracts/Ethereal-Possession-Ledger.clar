;; Ethereal Possession Ledger Management Protocol
;; Advanced ledger system for tracking ethereal possessions with enhanced security protocols
;; Implements comprehensive ownership verification, access control, and secure transfer mechanisms
;; Built with robust validation layers and permission-based viewing restrictions

;; -----------------------------
;; System Configuration Constants  
;; -----------------------------

;; Primary system authority established at contract initialization
(define-constant LEDGER-AUTHORITY tx-sender)

;; Operational status codes for transaction responses
(define-constant STATUS-INVALID-IDENTIFIER (err u303))
(define-constant STATUS-INVALID-MAGNITUDE (err u304))
(define-constant STATUS-ACCESS-RESTRICTED (err u305))
(define-constant STATUS-UNAUTHORIZED-OPERATION (err u307))
(define-constant STATUS-FORBIDDEN-ACTION (err u308))
(define-constant STATUS-RECORD-MISSING (err u301))
(define-constant STATUS-DUPLICATE-RECORD (err u302))
(define-constant STATUS-INVALID-RECIPIENT (err u306))

;; -----------------------------
;; Ledger State Variables
;; -----------------------------

;; Global counter for possession entries
(define-data-var possession-sequence-number uint u0)

;; Core possession registry mapping
(define-map ethereal-possession-registry
  { possession-id: uint }
  {
    identifier: (string-ascii 64),
    custodian: principal,
    magnitude: uint,
    creation-height: uint,
    description: (string-ascii 128),
    classification-tags: (list 10 (string-ascii 32))
  }
)

;; Access control matrix for possession viewing
(define-map viewing-authorization-grid
  { possession-id: uint, observer: principal }
  { viewing-granted: bool }
)

;; -----------------------------
;; Validation and Utility Functions
;; -----------------------------

;; Confirm custodian authority for specific possession
(define-private (confirm-custodian-authority? (possession-id uint) (custodian principal))
  (match (map-get? ethereal-possession-registry { possession-id: possession-id })
    registry-record (is-eq (get custodian registry-record) custodian)
    false
  )
)

;; Retrieve magnitude value from possession record
(define-private (retrieve-possession-magnitude (possession-id uint))
  (default-to u0 
    (get magnitude 
      (map-get? ethereal-possession-registry { possession-id: possession-id })
    )
  )
)

;; Validate individual classification tag format
(define-private (validate-classification-tag? (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Validate complete classification tag collection
(define-private (validate-classification-collection? (tags (list 10 (string-ascii 32))))
  (and
    (> (len tags) u0)
    (<= (len tags) u10)
    (is-eq (len (filter validate-classification-tag? tags)) (len tags))
  )
)

;; Validate string field boundaries
(define-private (validate-string-boundaries (text (string-ascii 64)) (minimum-length uint) (maximum-length uint))
  (and 
    (>= (len text) minimum-length)
    (<= (len text) maximum-length)
  )
)

;; Safely increment possession counter
(define-private (advance-possession-counter)
  (let ((current-counter (var-get possession-sequence-number)))
    (var-set possession-sequence-number (+ current-counter u1))
    (ok current-counter)
  )
)

;; Verify possession existence in registry
(define-private (possession-exists? (possession-id uint))
  (is-some (map-get? ethereal-possession-registry { possession-id: possession-id }))
)

;; -----------------------------
;; Public Interface Functions
;; -----------------------------

;; Validate identifier string format compliance
(define-public (validate-identifier-format (identifier (string-ascii 64)))
  (ok (and (> (len identifier) u0) (<= (len identifier) u64)))
)

;; Execute possession ownership transfer protocol
(define-public (execute-possession-transfer (possession-id uint) (new-custodian principal))
  (let
    (
      (registry-record (unwrap! (map-get? ethereal-possession-registry { possession-id: possession-id }) STATUS-RECORD-MISSING))
    )
    ;; Verify possession exists and caller has authority
    (asserts! (possession-exists? possession-id) STATUS-RECORD-MISSING)
    (asserts! (is-eq (get custodian registry-record) tx-sender) STATUS-ACCESS-RESTRICTED)

    ;; Execute registry update with new custodian
    (map-set ethereal-possession-registry
      { possession-id: possession-id }
      (merge registry-record { custodian: new-custodian })
    )
    (ok true)
  )
)

;; Initialize new possession record in registry
(define-public (initialize-possession-record (identifier (string-ascii 64)) (magnitude uint) (description (string-ascii 128)) (classification-tags (list 10 (string-ascii 32))))
  (let
    (
      (next-possession-id (+ (var-get possession-sequence-number) u1))
    )
    ;; Comprehensive input validation checks
    (asserts! (and (> (len identifier) u0) (< (len identifier) u65)) STATUS-INVALID-IDENTIFIER)
    (asserts! (and (> magnitude u0) (< magnitude u1000000000)) STATUS-INVALID-MAGNITUDE)
    (asserts! (and (> (len description) u0) (< (len description) u129)) STATUS-INVALID-IDENTIFIER)
    (asserts! (validate-classification-collection? classification-tags) STATUS-INVALID-IDENTIFIER)

    ;; Create new registry entry
    (map-insert ethereal-possession-registry
      { possession-id: next-possession-id }
      {
        identifier: identifier,
        custodian: tx-sender,
        magnitude: magnitude,
        creation-height: block-height,
        description: description,
        classification-tags: classification-tags
      }
    )

    ;; Establish initial viewing authorization for custodian
    (map-insert viewing-authorization-grid
      { possession-id: next-possession-id, observer: tx-sender }
      { viewing-granted: true }
    )

    ;; Update sequence counter and return new possession ID
    (var-set possession-sequence-number next-possession-id)
    (ok next-possession-id)
  )
)

;; Retrieve possession description content
(define-public (retrieve-possession-description (possession-id uint))
  (let
    (
      (registry-record (unwrap! (map-get? ethereal-possession-registry { possession-id: possession-id }) STATUS-RECORD-MISSING))
    )
    (ok (get description registry-record))
  )
)

;; Verify observer viewing authorization status
(define-public (check-viewing-authorization (possession-id uint) (observer principal))
  (let
    (
      (authorization-record (map-get? viewing-authorization-grid { possession-id: possession-id, observer: observer }))
    )
    (ok (is-some authorization-record))
  )
)

;; Calculate classification tag count for possession
(define-public (calculate-classification-count (possession-id uint))
  (let
    (
      (registry-record (unwrap! (map-get? ethereal-possession-registry { possession-id: possession-id }) STATUS-RECORD-MISSING))
    )
    (ok (len (get classification-tags registry-record)))
  )
)

;; Update existing possession registry data
(define-public (update-possession-data (possession-id uint) (new-identifier (string-ascii 64)) (new-magnitude uint) (new-description (string-ascii 128)) (new-classification-tags (list 10 (string-ascii 32))))
  (let
    (
      (registry-record (unwrap! (map-get? ethereal-possession-registry { possession-id: possession-id }) STATUS-RECORD-MISSING))
    )
    ;; Authority and data validation checks
    (asserts! (possession-exists? possession-id) STATUS-RECORD-MISSING)
    (asserts! (is-eq (get custodian registry-record) tx-sender) STATUS-ACCESS-RESTRICTED)
    (asserts! (and (> (len new-identifier) u0) (< (len new-identifier) u65)) STATUS-INVALID-IDENTIFIER)
    (asserts! (and (> new-magnitude u0) (< new-magnitude u1000000000)) STATUS-INVALID-MAGNITUDE)
    (asserts! (and (> (len new-description) u0) (< (len new-description) u129)) STATUS-INVALID-IDENTIFIER)
    (asserts! (validate-classification-collection? new-classification-tags) STATUS-INVALID-IDENTIFIER)

    ;; Execute registry record update
    (map-set ethereal-possession-registry
      { possession-id: possession-id }
      (merge registry-record { 
        identifier: new-identifier, 
        magnitude: new-magnitude, 
        description: new-description, 
        classification-tags: new-classification-tags 
      })
    )
    (ok true)
  )
)

;; Permanently eliminate possession from registry
(define-public (eliminate-possession-record (possession-id uint))
  (let
    (
      (registry-record (unwrap! (map-get? ethereal-possession-registry { possession-id: possession-id }) STATUS-RECORD-MISSING))
    )
    ;; Verify existence and custodian authority
    (asserts! (possession-exists? possession-id) STATUS-RECORD-MISSING)
    (asserts! (is-eq (get custodian registry-record) tx-sender) STATUS-ACCESS-RESTRICTED)

    ;; Execute permanent registry removal
    (map-delete ethereal-possession-registry { possession-id: possession-id })
    (ok true)
  )
)

