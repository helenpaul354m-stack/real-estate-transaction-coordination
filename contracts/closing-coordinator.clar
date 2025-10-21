;; Real Estate Transaction Coordination Smart Contract

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u101))
(define-constant ERR-TRANSACTION-NOT-FOUND (err u102))
(define-constant ERR-DOCUMENT-NOT-FOUND (err u103))
(define-constant ERR-VENDOR-NOT-FOUND (err u104))
(define-constant ERR-DEADLINE-PASSED (err u105))
(define-constant ERR-INVALID-STATUS (err u106))

;; Data variables
(define-data-var contract-owner principal tx-sender)
(define-data-var next-transaction-id uint u1)
(define-data-var next-document-id uint u1)
(define-data-var next-vendor-id uint u1)

;; Transaction status constants
(define-constant STATUS-PENDING "pending")
(define-constant STATUS-IN-PROGRESS "in-progress")
(define-constant STATUS-READY-TO-CLOSE "ready-to-close")
(define-constant STATUS-CLOSED "closed")
(define-constant STATUS-CANCELLED "cancelled")

;; Data structures
(define-map transactions
    { transaction-id: uint }
    {
        buyer: principal,
        seller: principal,
        coordinator: principal,
        property-address: (string-ascii 200),
        sale-price: uint,
        status: (string-ascii 20),
        closing-date: uint,
        created-date: uint,
        completion-date: (optional uint)
    }
)

(define-map documents
    { document-id: uint }
    {
        transaction-id: uint,
        document-type: (string-ascii 100),
        document-hash: (string-ascii 100),
        uploaded-by: principal,
        upload-date: uint,
        is-verified: bool,
        required-for-closing: bool
    }
)

(define-map deadlines
    { transaction-id: uint, deadline-type: (string-ascii 50) }
    {
        description: (string-ascii 200),
        due-date: uint,
        responsible-party: principal,
        is-completed: bool,
        completion-date: (optional uint)
    }
)

(define-map vendors
    { vendor-id: uint }
    {
        vendor-address: principal,
        business-name: (string-ascii 100),
        service-type: (string-ascii 50),
        contact-info: (string-ascii 100),
        is-verified: bool,
        registration-date: uint
    }
)

(define-map vendor-assignments
    { transaction-id: uint, vendor-id: uint }
    {
        assignment-date: uint,
        service-description: (string-ascii 200),
        estimated-cost: uint,
        is-completed: bool,
        completion-date: (optional uint)
    }
)

(define-map communications
    { transaction-id: uint, message-id: uint }
    {
        sender: principal,
        recipient: principal,
        message-type: (string-ascii 50),
        message-content: (string-ascii 500),
        timestamp: uint,
        is-urgent: bool
    }
)

(define-data-var next-message-id uint u1)

;; Public functions

;; Create new transaction
(define-public (create-transaction (buyer principal) (seller principal) (property-address (string-ascii 200))
                                  (sale-price uint) (closing-date uint))
    (let ((transaction-id (var-get next-transaction-id)))
        (begin
            (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
            (map-set transactions
                { transaction-id: transaction-id }
                {
                    buyer: buyer,
                    seller: seller,
                    coordinator: tx-sender,
                    property-address: property-address,
                    sale-price: sale-price,
                    status: STATUS-PENDING,
                    closing-date: closing-date,
                    created-date: stacks-block-height,
                    completion-date: none
                }
            )
            (var-set next-transaction-id (+ transaction-id u1))
            (ok transaction-id)
        )
    )
)

;; Upload document
(define-public (upload-document (transaction-id uint) (document-type (string-ascii 100))
                               (document-hash (string-ascii 100)) (required-for-closing bool))
    (let ((transaction-data (unwrap! (map-get? transactions { transaction-id: transaction-id }) ERR-TRANSACTION-NOT-FOUND))
          (document-id (var-get next-document-id)))
        (begin
            (asserts! (or (is-eq tx-sender (get buyer transaction-data))
                         (is-eq tx-sender (get seller transaction-data))
                         (is-eq tx-sender (get coordinator transaction-data))) ERR-NOT-AUTHORIZED)
            (map-set documents
                { document-id: document-id }
                {
                    transaction-id: transaction-id,
                    document-type: document-type,
                    document-hash: document-hash,
                    uploaded-by: tx-sender,
                    upload-date: stacks-block-height,
                    is-verified: false,
                    required-for-closing: required-for-closing
                }
            )
            (var-set next-document-id (+ document-id u1))
            (ok document-id)
        )
    )
)

;; Set deadline
(define-public (set-deadline (transaction-id uint) (deadline-type (string-ascii 50))
                            (description (string-ascii 200)) (due-date uint) (responsible-party principal))
    (let ((transaction-data (unwrap! (map-get? transactions { transaction-id: transaction-id }) ERR-TRANSACTION-NOT-FOUND)))
        (begin
            (asserts! (is-eq tx-sender (get coordinator transaction-data)) ERR-NOT-AUTHORIZED)
            (map-set deadlines
                { transaction-id: transaction-id, deadline-type: deadline-type }
                {
                    description: description,
                    due-date: due-date,
                    responsible-party: responsible-party,
                    is-completed: false,
                    completion-date: none
                }
            )
            (ok true)
        )
    )
)

;; Register vendor
(define-public (register-vendor (business-name (string-ascii 100)) (service-type (string-ascii 50))
                               (contact-info (string-ascii 100)))
    (let ((vendor-id (var-get next-vendor-id)))
        (begin
            (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
            (map-set vendors
                { vendor-id: vendor-id }
                {
                    vendor-address: tx-sender,
                    business-name: business-name,
                    service-type: service-type,
                    contact-info: contact-info,
                    is-verified: true,
                    registration-date: stacks-block-height
                }
            )
            (var-set next-vendor-id (+ vendor-id u1))
            (ok vendor-id)
        )
    )
)

;; Assign vendor to transaction
(define-public (assign-vendor (transaction-id uint) (vendor-id uint) (service-description (string-ascii 200))
                             (estimated-cost uint))
    (let ((transaction-data (unwrap! (map-get? transactions { transaction-id: transaction-id }) ERR-TRANSACTION-NOT-FOUND))
          (vendor-data (unwrap! (map-get? vendors { vendor-id: vendor-id }) ERR-VENDOR-NOT-FOUND)))
        (begin
            (asserts! (is-eq tx-sender (get coordinator transaction-data)) ERR-NOT-AUTHORIZED)
            (map-set vendor-assignments
                { transaction-id: transaction-id, vendor-id: vendor-id }
                {
                    assignment-date: stacks-block-height,
                    service-description: service-description,
                    estimated-cost: estimated-cost,
                    is-completed: false,
                    completion-date: none
                }
            )
            (ok true)
        )
    )
)

;; Mark deadline as completed
(define-public (complete-deadline (transaction-id uint) (deadline-type (string-ascii 50)))
    (let ((transaction-data (unwrap! (map-get? transactions { transaction-id: transaction-id }) ERR-TRANSACTION-NOT-FOUND))
          (deadline-data (unwrap! (map-get? deadlines { transaction-id: transaction-id, deadline-type: deadline-type }) ERR-DOCUMENT-NOT-FOUND)))
        (begin
            (asserts! (or (is-eq tx-sender (get responsible-party deadline-data))
                         (is-eq tx-sender (get coordinator transaction-data))) ERR-NOT-AUTHORIZED)
            (map-set deadlines
                { transaction-id: transaction-id, deadline-type: deadline-type }
                (merge deadline-data {
                    is-completed: true,
                    completion-date: (some stacks-block-height)
                })
            )
            (ok true)
        )
    )
)

;; Send communication
(define-public (send-message (transaction-id uint) (recipient principal) (message-type (string-ascii 50))
                            (message-content (string-ascii 500)) (is-urgent bool))
    (let ((transaction-data (unwrap! (map-get? transactions { transaction-id: transaction-id }) ERR-TRANSACTION-NOT-FOUND))
          (message-id (var-get next-message-id)))
        (begin
            (asserts! (or (is-eq tx-sender (get buyer transaction-data))
                         (is-eq tx-sender (get seller transaction-data))
                         (is-eq tx-sender (get coordinator transaction-data))) ERR-NOT-AUTHORIZED)
            (map-set communications
                { transaction-id: transaction-id, message-id: message-id }
                {
                    sender: tx-sender,
                    recipient: recipient,
                    message-type: message-type,
                    message-content: message-content,
                    timestamp: stacks-block-height,
                    is-urgent: is-urgent
                }
            )
            (var-set next-message-id (+ message-id u1))
            (ok message-id)
        )
    )
)

;; Update transaction status
(define-public (update-transaction-status (transaction-id uint) (new-status (string-ascii 20)))
    (let ((transaction-data (unwrap! (map-get? transactions { transaction-id: transaction-id }) ERR-TRANSACTION-NOT-FOUND)))
        (begin
            (asserts! (is-eq tx-sender (get coordinator transaction-data)) ERR-NOT-AUTHORIZED)
            (map-set transactions
                { transaction-id: transaction-id }
                (merge transaction-data { status: new-status })
            )
            (ok true)
        )
    )
)

;; Close transaction
(define-public (close-transaction (transaction-id uint))
    (let ((transaction-data (unwrap! (map-get? transactions { transaction-id: transaction-id }) ERR-TRANSACTION-NOT-FOUND)))
        (begin
            (asserts! (is-eq tx-sender (get coordinator transaction-data)) ERR-NOT-AUTHORIZED)
            (map-set transactions
                { transaction-id: transaction-id }
                (merge transaction-data {
                    status: STATUS-CLOSED,
                    completion-date: (some stacks-block-height)
                })
            )
            (ok true)
        )
    )
)

;; Read-only functions

;; Get transaction details
(define-read-only (get-transaction (transaction-id uint))
    (map-get? transactions { transaction-id: transaction-id })
)

;; Get document details
(define-read-only (get-document (document-id uint))
    (map-get? documents { document-id: document-id })
)

;; Get deadline details
(define-read-only (get-deadline (transaction-id uint) (deadline-type (string-ascii 50)))
    (map-get? deadlines { transaction-id: transaction-id, deadline-type: deadline-type })
)

;; Get vendor details
(define-read-only (get-vendor (vendor-id uint))
    (map-get? vendors { vendor-id: vendor-id })
)

;; Get vendor assignment
(define-read-only (get-vendor-assignment (transaction-id uint) (vendor-id uint))
    (map-get? vendor-assignments { transaction-id: transaction-id, vendor-id: vendor-id })
)

;; Get communication
(define-read-only (get-message (transaction-id uint) (message-id uint))
    (map-get? communications { transaction-id: transaction-id, message-id: message-id })
)

;; Get contract owner
(define-read-only (get-contract-owner)
    (var-get contract-owner)
)


;; title: closing-coordinator
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

