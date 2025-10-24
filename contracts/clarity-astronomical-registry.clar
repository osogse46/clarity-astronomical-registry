;; astronomical-registry-substrate
;; Primary data structure for stored celestial records
(define-map stellar-record-vault
  { record-id: uint }
  {
    record-name: (string-ascii 64),
    custodian: principal,
    mass-value: uint,
    creation-height: uint,
    region-code: (string-ascii 32),
    metadata-info: (string-ascii 128),
    classification-labels: (list 10 (string-ascii 32))
  }
)

;; ========================================
;; ADMINISTRATIVE CONTROL DEFINITION
;; ========================================
(define-constant CONTRACT_DEPLOYER tx-sender)

;; ========================================
;; STATE VARIABLES AND TRACKING MAPS
;; ========================================
(define-data-var record-counter uint u0)

;; Custodian interest tracking for records
(define-map custodian-interest-log
  { custodian: principal, record-id: uint }
  {
    interest-block: uint,
    last-update-block: uint
  }
)

;; Access control registry for viewing privileges
(define-map viewer-permission-map
  { record-id: uint, viewer-address: principal }
  { 
    has-permission: bool,
    granted-by: principal,
    grant-height: uint
  }
)

;; ========================================
;; ERROR CONSTANTS
;; ========================================
(define-constant ERR_RECORD_MISSING (err u301))
(define-constant ERR_RECORD_EXISTS (err u302))
(define-constant ERR_INVALID_NAME (err u303))
(define-constant ERR_INVALID_MASS (err u304))
(define-constant ERR_UNAUTHORIZED (err u305))
(define-constant ERR_INVALID_REGION (err u306))
(define-constant ERR_NOT_IMPLEMENTED (err u307))
(define-constant ERR_NO_VIEW_ACCESS (err u308))
(define-constant ERR_INVALID_CREDENTIALS (err u309))
(define-constant ERR_INVALID_ADDRESS (err u310))
(define-constant ERR_ALREADY_INTERESTED (err u311))
(define-constant ERR_NO_INTEREST (err u312))

;; ========================================
;; LABEL VALIDATION FUNCTIONS
;; ========================================

;; Validate single classification label
(define-private (is-label-valid (label (string-ascii 32)))
  (and 
    (> (len label) u0)
    (< (len label) u33)
  )
)

;; Validate entire label list
(define-private (are-labels-valid (labels (list 10 (string-ascii 32))))
  (and
    (> (len labels) u0)
    (<= (len labels) u10)
    (is-eq (len (filter is-label-valid labels)) (len labels))
  )
)

;; ========================================
;; RECORD CREATION AND MODIFICATION
;; ========================================

;; Create new stellar record entry
(define-public (create-stellar-record (name (string-ascii 64)) (mass uint) (region (string-ascii 32)) 
                                      (metadata (string-ascii 128)) (labels (list 10 (string-ascii 32))))
  (let
    (
      (new-id (+ (var-get record-counter) u1))
    )
    ;; Input validation checks
    (asserts! (> (len name) u0) ERR_INVALID_NAME)
    (asserts! (< (len name) u65) ERR_INVALID_NAME)
    (asserts! (is-mass-valid mass) ERR_INVALID_MASS)
    (asserts! (> (len region) u0) ERR_INVALID_REGION)
    (asserts! (< (len region) u33) ERR_INVALID_REGION)
    (asserts! (> (len metadata) u0) ERR_INVALID_NAME)
    (asserts! (< (len metadata) u129) ERR_INVALID_NAME)
    (asserts! (are-labels-valid labels) ERR_INVALID_NAME)

    ;; Insert record into vault
    (map-insert stellar-record-vault
      { record-id: new-id }
      {
        record-name: name,
        custodian: tx-sender,
        mass-value: mass,
        creation-height: block-height,
        region-code: region,
        metadata-info: metadata,
        classification-labels: labels
      }
    )

    ;; Grant creator automatic view access
    (map-insert viewer-permission-map
      { record-id: new-id, viewer-address: tx-sender }
      { 
        has-permission: true,
        granted-by: tx-sender,
        grant-height: block-height
      }
    )

    (var-set record-counter new-id)
    (ok new-id)
  )
)

;; Update existing stellar record
(define-public (update-stellar-record (record-id uint) (name (string-ascii 64)) (mass uint) 
                                      (region (string-ascii 32)) (metadata (string-ascii 128)) 
                                      (labels (list 10 (string-ascii 32))))
  (let
    (
      (rec (unwrap! (map-get? stellar-record-vault { record-id: record-id }) ERR_RECORD_MISSING))
    )
    ;; Authorization and validation checks
    (asserts! (does-record-exist record-id) ERR_RECORD_MISSING)
    (asserts! (is-eq (get custodian rec) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (> (len name) u0) ERR_INVALID_NAME)
    (asserts! (< (len name) u65) ERR_INVALID_NAME)
    (asserts! (is-mass-valid mass) ERR_INVALID_MASS)
    (asserts! (> (len region) u0) ERR_INVALID_REGION)
    (asserts! (< (len region) u33) ERR_INVALID_REGION)
    (asserts! (> (len metadata) u0) ERR_INVALID_NAME)
    (asserts! (< (len metadata) u129) ERR_INVALID_NAME)
    (asserts! (are-labels-valid labels) ERR_INVALID_NAME)

    ;; Update record with new values
    (map-set stellar-record-vault
      { record-id: record-id }
      (merge rec { 
        record-name: name, 
        mass-value: mass, 
        region-code: region, 
        metadata-info: metadata, 
        classification-labels: labels 
      })
    )
    (ok true)
  )
)

;; ========================================
;; CUSTODIAN TRANSFER OPERATIONS
;; ========================================

;; Transfer custodianship to new principal
(define-public (transfer-custodianship (record-id uint) (new-custodian principal))
  (let
    (
      (rec (unwrap! (map-get? stellar-record-vault { record-id: record-id }) ERR_RECORD_MISSING))
    )
    ;; Validation checks for transfer
    (asserts! (does-record-exist record-id) ERR_RECORD_MISSING)
    (asserts! (is-custodian record-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq new-custodian tx-sender)) ERR_INVALID_CREDENTIALS)
    (asserts! (is-valid-address new-custodian) ERR_INVALID_ADDRESS)

    ;; Execute custodian change
    (map-set stellar-record-vault
      { record-id: record-id }
      (merge rec { custodian: new-custodian })
    )

    ;; Provide view access to new custodian
    (map-set viewer-permission-map
      { record-id: record-id, viewer-address: new-custodian }
      {
        has-permission: true,
        granted-by: tx-sender,
        grant-height: block-height
      }
    )
    (ok true)
  )
)

;; Administrative override for custodian transfer
(define-public (admin-override-custodian (record-id uint) (new-custodian principal) (reason (string-ascii 64)))
  (let
    (
      (rec (unwrap! (map-get? stellar-record-vault { record-id: record-id }) ERR_RECORD_MISSING))
    )
    ;; Admin validation checks
    (asserts! (is-eq tx-sender CONTRACT_DEPLOYER) ERR_UNAUTHORIZED)
    (asserts! (does-record-exist record-id) ERR_RECORD_MISSING)
    (asserts! (is-valid-address new-custodian) ERR_INVALID_ADDRESS)
    (asserts! (> (len reason) u0) ERR_INVALID_NAME)
    (asserts! (< (len reason) u65) ERR_INVALID_NAME)
    (asserts! (not (is-eq new-custodian (get custodian rec))) ERR_INVALID_CREDENTIALS)

    ;; Execute admin transfer
    (map-set stellar-record-vault
      { record-id: record-id }
      (merge rec { custodian: new-custodian })
    )

    ;; Grant view permission to new custodian
    (map-set viewer-permission-map
      { record-id: record-id, viewer-address: new-custodian }
      {
        has-permission: true,
        granted-by: CONTRACT_DEPLOYER,
        grant-height: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; SECURITY VERIFICATION PROTOCOLS
;; ========================================

;; Multi-step verification for sensitive operations
(define-public (verify-operation (record-id uint) (token uint) (operation-type (string-ascii 32)))
  (let
    (
      (rec (unwrap! (map-get? stellar-record-vault { record-id: record-id }) ERR_RECORD_MISSING))
      (perm (unwrap! (map-get? viewer-permission-map { record-id: record-id, viewer-address: tx-sender }) ERR_NO_VIEW_ACCESS))
      (hash-value (+ record-id block-height (get mass-value rec)))
    )
    ;; Security validation checks
    (asserts! (does-record-exist record-id) ERR_RECORD_MISSING)
    (asserts! (has-view-rights record-id tx-sender) ERR_NO_VIEW_ACCESS)
    (asserts! (> (len operation-type) u0) ERR_INVALID_NAME)
    (asserts! (< (len operation-type) u33) ERR_INVALID_NAME)
    (asserts! (> token u0) ERR_INVALID_CREDENTIALS)

    ;; Token verification using computed hash
    (asserts! (is-eq (mod hash-value u1000) (mod token u1000)) ERR_INVALID_CREDENTIALS)

    ;; Update permission timestamp
    (map-set viewer-permission-map
      { record-id: record-id, viewer-address: tx-sender }
      (merge perm { grant-height: block-height })
    )

    ;; Verification successful
    (ok hash-value)
  )
)


;; ========================================
;; VALIDATION HELPER FUNCTIONS
;; ========================================

;; Verify mass value is within acceptable range
(define-private (is-mass-valid (mass uint))
  (and (> mass u0) (< mass u1000000000))
)

;; Check if record exists in vault
(define-private (does-record-exist (record-id uint))
  (is-some (map-get? stellar-record-vault { record-id: record-id }))
)

;; Verify custodian owns the record
(define-private (is-custodian (record-id uint) (custodian principal))
  (match (map-get? stellar-record-vault { record-id: record-id })
    rec (is-eq (get custodian rec) custodian)
    false
  )
)

;; Validate principal address is not zero address
(define-private (is-valid-address (addr principal))
  (not (is-eq addr 'ST000000000000000000002AMW42H))
)

;; Check if viewer has access to record
(define-private (has-view-rights (record-id uint) (viewer principal))
  (match (map-get? viewer-permission-map { record-id: record-id, viewer-address: viewer })
    perm (get has-permission perm)
    false
  )
)

;; Check if custodian has registered interest
(define-private (has-interest (record-id uint) (custodian principal))
  (is-some (map-get? custodian-interest-log { custodian: custodian, record-id: record-id }))
)

;; Get mass value from record
(define-private (get-record-mass (record-id uint))
  (default-to u0 
    (get mass-value 
      (map-get? stellar-record-vault { record-id: record-id })
    )
  )
)


;; Generate audit log entry for interactions
(define-public (create-audit-log (record-id uint) (action (string-ascii 32)) (details (string-ascii 96)))
  (let
    (
      (rec (unwrap! (map-get? stellar-record-vault { record-id: record-id }) ERR_RECORD_MISSING))
    )
    ;; Audit validation checks
    (asserts! (does-record-exist record-id) ERR_RECORD_MISSING)
    (asserts! (has-view-rights record-id tx-sender) ERR_NO_VIEW_ACCESS)
    (asserts! (> (len action) u0) ERR_INVALID_NAME)
    (asserts! (< (len action) u33) ERR_INVALID_NAME)
    (asserts! (> (len details) u0) ERR_INVALID_NAME)
    (asserts! (< (len details) u97) ERR_INVALID_NAME)

    ;; Record audit entry on blockchain
    (map-set viewer-permission-map
      { record-id: record-id, viewer-address: tx-sender }
      { 
        has-permission: true,
        granted-by: tx-sender,
        grant-height: block-height
      }
    )

    ;; Audit log created
    (ok block-height)
  )
)

;; Comprehensive record integrity check
(define-public (verify-record-integrity (record-id uint))
  (let
    (
      (rec (unwrap! (map-get? stellar-record-vault { record-id: record-id }) ERR_RECORD_MISSING))
      (custodian-perm (map-get? viewer-permission-map { record-id: record-id, viewer-address: (get custodian rec) }))
    )
    ;; Integrity validation checks
    (asserts! (does-record-exist record-id) ERR_RECORD_MISSING)
    (asserts! (is-custodian record-id tx-sender) ERR_UNAUTHORIZED)

    ;; Verify all record fields
    (asserts! (is-some custodian-perm) ERR_NO_VIEW_ACCESS)
    (asserts! (and (> (len (get record-name rec)) u0) (< (len (get record-name rec)) u65)) ERR_INVALID_NAME)
    (asserts! (is-mass-valid (get mass-value rec)) ERR_INVALID_MASS)
    (asserts! (and (> (len (get region-code rec)) u0) (< (len (get region-code rec)) u33)) ERR_INVALID_REGION)
    (asserts! (and (> (len (get metadata-info rec)) u0) (< (len (get metadata-info rec)) u129)) ERR_INVALID_NAME)
    (asserts! (are-labels-valid (get classification-labels rec)) ERR_INVALID_NAME)

    ;; Integrity check passed
    (ok true)
  )
)

;; ========================================
;; INTEREST TRACKING SYSTEM
;; ========================================

;; Register interest in a record
(define-public (register-interest (record-id uint))
  (let
    (
      (rec (unwrap! (map-get? stellar-record-vault { record-id: record-id }) ERR_RECORD_MISSING))
    )
    ;; Interest registration checks
    (asserts! (does-record-exist record-id) ERR_RECORD_MISSING)
    (asserts! (has-view-rights record-id tx-sender) ERR_NO_VIEW_ACCESS)
    (asserts! (not (has-interest record-id tx-sender)) ERR_ALREADY_INTERESTED)

    ;; Add to interest log
    (map-insert custodian-interest-log
      { custodian: tx-sender, record-id: record-id }
      {
        interest-block: block-height,
        last-update-block: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; VIEW PERMISSION MANAGEMENT
;; ========================================

;; Grant view permission to another principal
(define-public (grant-view-permission (record-id uint) (viewer principal))
  (let
    (
      (rec (unwrap! (map-get? stellar-record-vault { record-id: record-id }) ERR_RECORD_MISSING))
    )
    ;; Permission grant validation
    (asserts! (does-record-exist record-id) ERR_RECORD_MISSING)
    (asserts! (is-custodian record-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq viewer tx-sender)) ERR_INVALID_CREDENTIALS)

    ;; Add viewer permission
    (map-set viewer-permission-map
      { record-id: record-id, viewer-address: viewer }
      { 
        has-permission: true,
        granted-by: tx-sender,
        grant-height: block-height
      }
    )
    (ok true)
  )
)

;; Revoke view permission from principal
(define-public (revoke-view-permission (record-id uint) (viewer principal))
  (let
    (
      (rec (unwrap! (map-get? stellar-record-vault { record-id: record-id }) ERR_RECORD_MISSING))
      (perm (unwrap! (map-get? viewer-permission-map { record-id: record-id, viewer-address: viewer }) ERR_UNAUTHORIZED))
    )
    ;; Permission revocation validation
    (asserts! (does-record-exist record-id) ERR_RECORD_MISSING)
    (asserts! (is-custodian record-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq viewer tx-sender)) ERR_INVALID_CREDENTIALS)

    ;; Remove viewer permission
    (map-delete viewer-permission-map { record-id: record-id, viewer-address: viewer })

    ;; Remove interest if exists
    (if (has-interest record-id viewer)
      (map-delete custodian-interest-log { custodian: viewer, record-id: record-id })
      true
    )
    (ok true)
  )
)

