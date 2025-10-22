;; Document Manager Contract
;; Financial document production platform for prospectus printing and SEC filing coordination

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-status (err u103))

;; Data Variables
(define-data-var document-nonce uint u0)

;; Data Maps
(define-map documents
    { document-id: uint }
    {
        client: principal,
        document-type: (string-ascii 50),
        document-hash: (string-ascii 64),
        status: (string-ascii 20),
        filed-with-sec: bool,
        created-at: uint,
        updated-at: uint
    }
)

(define-map client-documents
    { client: principal }
    { document-count: uint }
)

(define-map print-jobs
    { document-id: uint }
    {
        quantity: uint,
        print-status: (string-ascii 20),
        completed-at: (optional uint)
    }
)

;; Public Functions

(define-public (create-document (client principal) (document-type (string-ascii 50)) (document-hash (string-ascii 64)))
    (let
        (
            (document-id (var-get document-nonce))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set documents
            { document-id: document-id }
            {
                client: client,
                document-type: document-type,
                document-hash: document-hash,
                status: "draft",
                filed-with-sec: false,
                created-at: burn-block-height,
                updated-at: burn-block-height
            }
        )
        (let
            (
                (client-stats (default-to 
                    { document-count: u0 }
                    (map-get? client-documents { client: client })
                ))
            )
            (map-set client-documents
                { client: client }
                { document-count: (+ (get document-count client-stats) u1) }
            )
        )
        (var-set document-nonce (+ document-id u1))
        (ok document-id)
    )
)

(define-public (update-document-status (document-id uint) (new-status (string-ascii 20)))
    (let
        (
            (document (unwrap! (map-get? documents { document-id: document-id }) err-not-found))
        )
        (asserts! (or (is-eq tx-sender contract-owner) (is-eq tx-sender (get client document))) err-unauthorized)
        (map-set documents
            { document-id: document-id }
            (merge document { status: new-status, updated-at: burn-block-height })
        )
        (ok true)
    )
)

(define-public (file-with-sec (document-id uint))
    (let
        (
            (document (unwrap! (map-get? documents { document-id: document-id }) err-not-found))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (is-eq (get status document) "approved") err-invalid-status)
        (map-set documents
            { document-id: document-id }
            (merge document { filed-with-sec: true, updated-at: burn-block-height })
        )
        (ok true)
    )
)

(define-public (create-print-job (document-id uint) (quantity uint))
    (let
        (
            (document (unwrap! (map-get? documents { document-id: document-id }) err-not-found))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set print-jobs
            { document-id: document-id }
            {
                quantity: quantity,
                print-status: "pending",
                completed-at: none
            }
        )
        (ok true)
    )
)

(define-public (complete-print-job (document-id uint))
    (let
        (
            (print-job (unwrap! (map-get? print-jobs { document-id: document-id }) err-not-found))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set print-jobs
            { document-id: document-id }
            (merge print-job {
                print-status: "completed",
                completed-at: (some burn-block-height)
            })
        )
        (ok true)
    )
)

;; Read-only Functions

(define-read-only (get-document (document-id uint))
    (ok (map-get? documents { document-id: document-id }))
)

(define-read-only (get-print-job (document-id uint))
    (ok (map-get? print-jobs { document-id: document-id }))
)

(define-read-only (get-client-stats (client principal))
    (ok (map-get? client-documents { client: client }))
)

(define-read-only (get-total-documents)
    (ok (var-get document-nonce))
)

