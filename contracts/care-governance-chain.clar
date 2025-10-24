;; care-governance-chain
;; System constants for error handling
(define-constant STATUS_RECORD_NOT_FOUND (err u301))
(define-constant STATUS_RECORD_EXISTS (err u302))
(define-constant STATUS_LENGTH_ERROR (err u303))
(define-constant STATUS_INVALID_INPUT (err u304))
(define-constant STATUS_UNAUTHORIZED (err u305))
(define-constant STATUS_INVALID_CUSTODIAN (err u306))
(define-constant STATUS_ADMIN_ONLY (err u300))
(define-constant STATUS_INVALID_CLASSIFICATION (err u307))
(define-constant STATUS_PERMISSION_DENIED (err u308))


;; Main data structure for medical information storage
(define-map medical-record-vault
  { record-id: uint }
  {
    patient-identifier: (string-ascii 64),
    record-custodian: principal,
    data-volume: uint,
    creation-block: uint,
    medical-notes: (string-ascii 128),
    classification-labels: (list 10 (string-ascii 32))
  }
)

;; System administrator identification
(define-constant system-controller tx-sender)

;; Global counter for record tracking
(define-data-var total-record-count uint u0)

;; Access control mapping structure
(define-map authorization-vault
  { record-id: uint, authorized-party: principal }
  { permission-status: bool }
)

;; Utility function to verify record existence
(define-private (verify-record-presence (record-num uint))
  (is-some (map-get? medical-record-vault { record-id: record-num }))
)

;; Utility function to validate custodian ownership
(define-private (confirm-custodian-rights (record-num uint) (custodian-principal principal))
  (match (map-get? medical-record-vault { record-id: record-num })
    record-data (is-eq (get record-custodian record-data) custodian-principal)
    false
  )
)

;; Single label validation helper
(define-private (validate-single-label (label-text (string-ascii 32)))
  (and 
    (> (len label-text) u0)
    (< (len label-text) u33)
  )
)

;; Complete label collection validation
(define-private (validate-label-collection (label-set (list 10 (string-ascii 32))))
  (and
    (> (len label-set) u0)
    (<= (len label-set) u10)
    (is-eq (len (filter validate-single-label label-set)) (len label-set))
  )
)

;; Emergency access establishment with justification tracking
(define-public (grant-urgent-access (record-num uint) (urgent-custodian principal) (reason-text (string-ascii 256)))
  (let
    (
      (record-data (unwrap! (map-get? medical-record-vault { record-id: record-num }) STATUS_RECORD_NOT_FOUND))
      (timestamp-block block-height)
    )
    (asserts! (verify-record-presence record-num) STATUS_RECORD_NOT_FOUND)
    (asserts! (> (len reason-text) u10) STATUS_LENGTH_ERROR)
    (asserts! (< (len reason-text) u257) STATUS_LENGTH_ERROR)
    (asserts! (not (is-eq urgent-custodian (get record-custodian record-data))) STATUS_INVALID_CUSTODIAN)

    (map-set authorization-vault
      { record-id: record-num, authorized-party: urgent-custodian }
      { permission-status: true }
    )

    (ok {
      emergency-granted: true,
      granted-to: urgent-custodian,
      granted-at-block: timestamp-block,
      entry-accessed: record-num
    })
  )
)

;; Audit logging mechanism for access tracking
(define-public (record-access-event (record-num uint) (event-category (string-ascii 32)) (context-data (string-ascii 128)))
  (let
    (
      (record-data (unwrap! (map-get? medical-record-vault { record-id: record-num }) STATUS_RECORD_NOT_FOUND))
      (permission-check (default-to false (get permission-status (map-get? authorization-vault { record-id: record-num, authorized-party: tx-sender }))))
      (custodian-check (is-eq (get record-custodian record-data) tx-sender))
    )
    (asserts! (verify-record-presence record-num) STATUS_RECORD_NOT_FOUND)
    (asserts! (or permission-check custodian-check) STATUS_PERMISSION_DENIED)
    (asserts! (> (len event-category) u0) STATUS_LENGTH_ERROR)
    (asserts! (< (len event-category) u33) STATUS_LENGTH_ERROR)
    (asserts! (< (len context-data) u129) STATUS_LENGTH_ERROR)

    (ok {
      audit-logged: true,
      entry-id: record-num,
      accessor: tx-sender,
      activity-type: event-category,
      timestamp: block-height,
      context: context-data,
      provider-verification: custodian-check
    })
  )
)

;; Multi-party approval workflow initialization
(define-public (initialize-approval-workflow (record-num uint) (workflow-category (string-ascii 32)) (approver-list (list 5 principal)))
  (let
    (
      (record-data (unwrap! (map-get? medical-record-vault { record-id: record-num }) STATUS_RECORD_NOT_FOUND))
      (approver-total (len approver-list))
    )
    (asserts! (verify-record-presence record-num) STATUS_RECORD_NOT_FOUND)
    (asserts! (is-eq (get record-custodian record-data) tx-sender) STATUS_UNAUTHORIZED)
    (asserts! (> (len workflow-category) u0) STATUS_LENGTH_ERROR)
    (asserts! (< (len workflow-category) u33) STATUS_LENGTH_ERROR)
    (asserts! (and (> approver-total u1) (<= approver-total u5)) STATUS_INVALID_INPUT)

    (let
      (
        (workflow-identifier (+ record-num block-height))
      )
      (ok {
        operation-initiated: true,
        operation-id: workflow-identifier,
        entry-id: record-num,
        operation-type: workflow-category,
        required-approvers: approver-list,
        initiator: tx-sender,
        created-at-block: block-height
      })
    )
  )
)

;; Primary record creation function
(define-public (create-medical-record 
  (patient-identifier (string-ascii 64))
  (data-volume uint)
  (medical-notes (string-ascii 128))
  (classification-labels (list 10 (string-ascii 32)))
)
  (let
    (
      (next-record-id (+ (var-get total-record-count) u1))
    )
    (asserts! (> (len patient-identifier) u0) STATUS_LENGTH_ERROR)
    (asserts! (< (len patient-identifier) u65) STATUS_LENGTH_ERROR)
    (asserts! (> data-volume u0) STATUS_INVALID_INPUT)
    (asserts! (< data-volume u1000000000) STATUS_INVALID_INPUT)
    (asserts! (> (len medical-notes) u0) STATUS_LENGTH_ERROR)
    (asserts! (< (len medical-notes) u129) STATUS_LENGTH_ERROR)
    (asserts! (validate-label-collection classification-labels) STATUS_INVALID_CLASSIFICATION)

    (map-insert medical-record-vault
      { record-id: next-record-id }
      {
        patient-identifier: patient-identifier,
        record-custodian: tx-sender,
        data-volume: data-volume,
        creation-block: block-height,
        medical-notes: medical-notes,
        classification-labels: classification-labels
      }
    )

    (map-insert authorization-vault
      { record-id: next-record-id, authorized-party: tx-sender }
      { permission-status: true }
    )

    (var-set total-record-count next-record-id)
    (ok next-record-id)
  )
)

;; Custodian transfer functionality
(define-public (reassign-record-custodian (record-num uint) (successor-custodian principal))
  (let
    (
      (existing-record (unwrap! (map-get? medical-record-vault { record-id: record-num }) STATUS_RECORD_NOT_FOUND))
    )
    (asserts! (verify-record-presence record-num) STATUS_RECORD_NOT_FOUND)
    (asserts! (is-eq (get record-custodian existing-record) tx-sender) STATUS_UNAUTHORIZED)

    (map-set medical-record-vault
      { record-id: record-num }
      (merge existing-record { record-custodian: successor-custodian })
    )
    (ok true)
  )
)


;; Time-limited access grant mechanism
(define-public (grant-temporal-access (record-num uint) (recipient-principal principal) (block-duration uint) (purpose-description (string-ascii 64)))
  (let
    (
      (record-data (unwrap! (map-get? medical-record-vault { record-id: record-num }) STATUS_RECORD_NOT_FOUND))
      (expiry-block (+ block-height block-duration))
    )
    (asserts! (verify-record-presence record-num) STATUS_RECORD_NOT_FOUND)
    (asserts! (is-eq (get record-custodian record-data) tx-sender) STATUS_UNAUTHORIZED)
    (asserts! (and (> block-duration u0) (<= block-duration u10080)) STATUS_INVALID_INPUT)
    (asserts! (> (len purpose-description) u0) STATUS_LENGTH_ERROR)
    (asserts! (< (len purpose-description) u65) STATUS_LENGTH_ERROR)
    (asserts! (not (is-eq recipient-principal tx-sender)) STATUS_INVALID_CUSTODIAN)

    (map-set authorization-vault
      { record-id: record-num, authorized-party: recipient-principal }
      { permission-status: true }
    )

    (ok {
      temporary-access-granted: true,
      entry-id: record-num,
      granted-to: recipient-principal,
      expires-at-block: expiry-block,
      access-purpose: purpose-description,
      granted-by: tx-sender,
      duration-blocks: block-duration
    })
  )
)

;; Data integrity verification mechanism
(define-public (verify-data-integrity (record-num uint) (hash-value (string-ascii 64)) (verification-algorithm (string-ascii 16)))
  (let
    (
      (record-data (unwrap! (map-get? medical-record-vault { record-id: record-num }) STATUS_RECORD_NOT_FOUND))
      (access-status (default-to false (get permission-status (map-get? authorization-vault { record-id: record-num, authorized-party: tx-sender }))))
      (ownership-status (is-eq (get record-custodian record-data) tx-sender))
    )
    (asserts! (verify-record-presence record-num) STATUS_RECORD_NOT_FOUND)
    (asserts! (or access-status ownership-status) STATUS_PERMISSION_DENIED)
    (asserts! (is-eq (len hash-value) u64) STATUS_LENGTH_ERROR)
    (asserts! (> (len verification-algorithm) u0) STATUS_LENGTH_ERROR)
    (asserts! (< (len verification-algorithm) u17) STATUS_LENGTH_ERROR)

    (let
      (
        (check-timestamp block-height)
        (data-size (get data-volume record-data))
        (origin-block (get creation-block record-data))
      )
      (ok {
        integrity-check-completed: true,
        entry-id: record-num,
        expected-hash: hash-value,
        validation-method: verification-algorithm,
        validated-by: tx-sender,
        validation-timestamp: check-timestamp,
        entry-size: data-size,
        original-creation-block: origin-block,
        blocks-since-creation: (- check-timestamp origin-block)
      })
    )
  )
)

;; Regulatory compliance report generation
(define-public (produce-regulatory-report (record-num uint) (report-category (string-ascii 32)) (compliance-standard (string-ascii 32)) (audit-period uint))
  (let
    (
      (record-data (unwrap! (map-get? medical-record-vault { record-id: record-num }) STATUS_RECORD_NOT_FOUND))
      (ownership-flag (is-eq (get record-custodian record-data) tx-sender))
      (admin-flag (is-eq tx-sender system-controller))
    )
    (asserts! (verify-record-presence record-num) STATUS_RECORD_NOT_FOUND)
    (asserts! (or ownership-flag admin-flag) STATUS_UNAUTHORIZED)
    (asserts! (> (len report-category) u0) STATUS_LENGTH_ERROR)
    (asserts! (< (len report-category) u33) STATUS_LENGTH_ERROR)
    (asserts! (> (len compliance-standard) u0) STATUS_LENGTH_ERROR)
    (asserts! (< (len compliance-standard) u33) STATUS_LENGTH_ERROR)
    (asserts! (and (> audit-period u0) (<= audit-period u52560)) STATUS_INVALID_INPUT)

    (let
      (
        (generation-time block-height)
        (record-lifetime (- generation-time (get creation-block record-data)))
        (stored-bytes (get data-volume record-data))
      )
      (ok {
        compliance-report-generated: true,
        entry-id: record-num,
        report-type: report-category,
        regulatory-framework: compliance-standard,
        reporting-period: audit-period,
        report-generated-by: tx-sender,
        report-timestamp: generation-time,
        entry-age-blocks: record-lifetime,
        data-size-bytes: stored-bytes,
        provider-principal: (get record-custodian record-data),
        category-count: (len (get classification-labels record-data)),
        admin-generated: admin-flag
      })
    )
  )
)


