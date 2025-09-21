;; infinite-memory-constellation - Immutable Data Management System
;;

;; System Error Response Definitions
(define-constant ARCHIVE_CUSTODIAL_VIOLATION (err u300))
(define-constant ARCHIVE_ENTRY_MISSING (err u301))
(define-constant ARCHIVE_ENTRY_DUPLICATE (err u302))
(define-constant ARCHIVE_DATA_OVERFLOW (err u303))
(define-constant ARCHIVE_VALUE_CONSTRAINT (err u304))
(define-constant ARCHIVE_ACCESS_DENIED (err u305))
(define-constant ARCHIVE_OWNER_MISMATCH (err u306))
(define-constant ARCHIVE_LABEL_MALFORMED (err u307))
(define-constant ARCHIVE_PRIVILEGE_INSUFFICIENT (err u308))

;; Archive Control Authority
(define-constant stellar-administrator tx-sender)

;; Global Entry Sequence Tracker
(define-data-var global-entry-index uint u0)

;; Data Storage Structures
(define-map metadata-vault
  { entry-identifier: uint }
  {
    title-descriptor: (string-ascii 64),
    creator-address: principal,
    data-volume: uint,
    timestamp-created: uint,
    description-text: (string-ascii 128),
    category-markers: (list 10 (string-ascii 32))
  }
)

;; Permission Control Matrix
(define-map viewer-permissions
  { entry-identifier: uint, viewer-address: principal }
  { access-granted: bool }
)

;; Internal Validation Functions

;; Verifies entry existence in the archive
(define-private (does-entry-exist (entry-identifier uint))
  (is-some (map-get? metadata-vault { entry-identifier: entry-identifier }))
)

;; Confirms creator ownership of specific entry
(define-private (validate-creator-ownership (entry-identifier uint) (potential-creator principal))
  (match (map-get? metadata-vault { entry-identifier: entry-identifier })
    entry-info (is-eq (get creator-address entry-info) potential-creator)
    false
  )
)

;; Retrieves data volume for specified entry
(define-private (get-entry-data-volume (entry-identifier uint))
  (default-to u0
    (get data-volume
      (map-get? metadata-vault { entry-identifier: entry-identifier })
    )
  )
)

;; Validates individual category marker format
(define-private (is-marker-valid (marker-element (string-ascii 32)))
  (and 
    (> (len marker-element) u0)
    (< (len marker-element) u33)
  )
)

;; Validates complete category marker collection
(define-private (validate-marker-collection (marker-list (list 10 (string-ascii 32))))
  (and
    (> (len marker-list) u0)
    (<= (len marker-list) u10)
    (is-eq (len (filter is-marker-valid marker-list)) (len marker-list))
  )
)

;; Public Interface Functions

;; Creates new archive entry with metadata
(define-public (create-archive-entry 
  (title-descriptor (string-ascii 64))
  (data-volume uint)
  (description-text (string-ascii 128))
  (category-markers (list 10 (string-ascii 32)))
)
  (let
    (
      (new-entry-id (+ (var-get global-entry-index) u1))
    )
    ;; Input validation checks
    (asserts! (> (len title-descriptor) u0) ARCHIVE_DATA_OVERFLOW)
    (asserts! (< (len title-descriptor) u65) ARCHIVE_DATA_OVERFLOW)
    (asserts! (> data-volume u0) ARCHIVE_VALUE_CONSTRAINT)
    (asserts! (< data-volume u1000000000) ARCHIVE_VALUE_CONSTRAINT)
    (asserts! (> (len description-text) u0) ARCHIVE_DATA_OVERFLOW)
    (asserts! (< (len description-text) u129) ARCHIVE_DATA_OVERFLOW)
    (asserts! (validate-marker-collection category-markers) ARCHIVE_LABEL_MALFORMED)

    ;; Store entry in metadata vault
    (map-insert metadata-vault
      { entry-identifier: new-entry-id }
      {
        title-descriptor: title-descriptor,
        creator-address: tx-sender,
        data-volume: data-volume,
        timestamp-created: block-height,
        description-text: description-text,
        category-markers: category-markers
      }
    )

    ;; Grant initial access permissions to creator
    (map-insert viewer-permissions
      { entry-identifier: new-entry-id, viewer-address: tx-sender }
      { access-granted: true }
    )

    ;; Update global counter
    (var-set global-entry-index new-entry-id)
    (ok new-entry-id)
  )
)

;; Updates existing archive entry metadata
(define-public (modify-archive-entry 
  (entry-identifier uint)
  (updated-title (string-ascii 64))
  (updated-volume uint)
  (updated-description (string-ascii 128))
  (updated-markers (list 10 (string-ascii 32)))
)
  (let
    (
      (current-entry (unwrap! (map-get? metadata-vault { entry-identifier: entry-identifier }) ARCHIVE_ENTRY_MISSING))
    )
    ;; Authorization and validation checks
    (asserts! (does-entry-exist entry-identifier) ARCHIVE_ENTRY_MISSING)
    (asserts! (is-eq (get creator-address current-entry) tx-sender) ARCHIVE_ACCESS_DENIED)
    (asserts! (> (len updated-title) u0) ARCHIVE_DATA_OVERFLOW)
    (asserts! (< (len updated-title) u65) ARCHIVE_DATA_OVERFLOW)
    (asserts! (> updated-volume u0) ARCHIVE_VALUE_CONSTRAINT)
    (asserts! (< updated-volume u1000000000) ARCHIVE_VALUE_CONSTRAINT)
    (asserts! (> (len updated-description) u0) ARCHIVE_DATA_OVERFLOW)
    (asserts! (< (len updated-description) u129) ARCHIVE_DATA_OVERFLOW)
    (asserts! (validate-marker-collection updated-markers) ARCHIVE_LABEL_MALFORMED)

    ;; Apply updates to existing entry
    (map-set metadata-vault
      { entry-identifier: entry-identifier }
      (merge current-entry { 
        title-descriptor: updated-title, 
        data-volume: updated-volume, 
        description-text: updated-description, 
        category-markers: updated-markers 
      })
    )
    (ok true)
  )
)

;; Transfers entry ownership to different address
(define-public (transfer-entry-ownership (entry-identifier uint) (new-owner-address principal))
  (let
    (
      (entry-data (unwrap! (map-get? metadata-vault { entry-identifier: entry-identifier }) ARCHIVE_ENTRY_MISSING))
    )
    ;; Ownership verification
    (asserts! (does-entry-exist entry-identifier) ARCHIVE_ENTRY_MISSING)
    (asserts! (is-eq (get creator-address entry-data) tx-sender) ARCHIVE_ACCESS_DENIED)

    ;; Update ownership records
    (map-set metadata-vault
      { entry-identifier: entry-identifier }
      (merge entry-data { creator-address: new-owner-address })
    )
    (ok true)
  )
)

;; Retrieves category markers for specified entry
(define-public (get-entry-categories (entry-identifier uint))
  (let
    (
      (entry-data (unwrap! (map-get? metadata-vault { entry-identifier: entry-identifier }) ARCHIVE_ENTRY_MISSING))
    )
    (ok (get category-markers entry-data))
  )
)

;; Retrieves owner address for specified entry
(define-public (get-entry-owner (entry-identifier uint))
  (let
    (
      (entry-data (unwrap! (map-get? metadata-vault { entry-identifier: entry-identifier }) ARCHIVE_ENTRY_MISSING))
    )
    (ok (get creator-address entry-data))
  )
)

;; Retrieves creation timestamp for specified entry
(define-public (get-entry-timestamp (entry-identifier uint))
  (let
    (
      (entry-data (unwrap! (map-get? metadata-vault { entry-identifier: entry-identifier }) ARCHIVE_ENTRY_MISSING))
    )
    (ok (get timestamp-created entry-data))
  )
)

;; Returns total number of archived entries
(define-public (get-total-entries-count)
  (ok (var-get global-entry-index))
)

;; Retrieves data volume for specified entry
(define-public (get-entry-volume (entry-identifier uint))
  (let
    (
      (entry-data (unwrap! (map-get? metadata-vault { entry-identifier: entry-identifier }) ARCHIVE_ENTRY_MISSING))
    )
    (ok (get data-volume entry-data))
  )
)

;; Retrieves description text for specified entry
(define-public (get-entry-description (entry-identifier uint))
  (let
    (
      (entry-data (unwrap! (map-get? metadata-vault { entry-identifier: entry-identifier }) ARCHIVE_ENTRY_MISSING))
    )
    (ok (get description-text entry-data))
  )
)

;; Verifies viewer access permissions for entry
(define-public (check-viewer-access (entry-identifier uint) (viewer-address principal))
  (let
    (
      (permission-data (unwrap! (map-get? viewer-permissions { entry-identifier: entry-identifier, viewer-address: viewer-address }) ARCHIVE_PRIVILEGE_INSUFFICIENT))
    )
    (ok (get access-granted permission-data))
  )
)

;; Grants viewing privileges to specified address
(define-public (authorize-viewer-access (entry-identifier uint) (target-viewer principal))
  (let
    (
      (entry-data (unwrap! (map-get? metadata-vault { entry-identifier: entry-identifier }) ARCHIVE_ENTRY_MISSING))
    )
    ;; Permission validation
    (asserts! (does-entry-exist entry-identifier) ARCHIVE_ENTRY_MISSING)
    (asserts! (is-eq (get creator-address entry-data) tx-sender) ARCHIVE_ACCESS_DENIED)
    (ok true)
  )
)

;; Revokes viewing privileges from specified address
(define-public (revoke-viewer-access (entry-identifier uint) (target-viewer principal))
  (let
    (
      (entry-data (unwrap! (map-get? metadata-vault { entry-identifier: entry-identifier }) ARCHIVE_ENTRY_MISSING))
    )
    ;; Permission and ownership validation
    (asserts! (does-entry-exist entry-identifier) ARCHIVE_ENTRY_MISSING)
    (asserts! (is-eq (get creator-address entry-data) tx-sender) ARCHIVE_ACCESS_DENIED)
    (asserts! (not (is-eq target-viewer (get creator-address entry-data))) ARCHIVE_PRIVILEGE_INSUFFICIENT)

    ;; Update permission status
    (map-set viewer-permissions
      { entry-identifier: entry-identifier, viewer-address: target-viewer }
      { access-granted: false }
    )
    (ok true)
  )
)


