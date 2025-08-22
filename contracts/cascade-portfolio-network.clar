;; cascade-portfolio-network - Emphasizes flowing organization of creative portfolios

;; ============================================================
;; Global Protocol State Management
;; ============================================================
(define-data-var compilation-sequence-number uint u0)
(define-data-var resource-tracking-index uint u0)


;; ============================================================
;; Protocol Error Codes and System Constants
;; ============================================================
(define-constant VAULT-ADMINISTRATOR tx-sender)
(define-constant ERROR-RESOURCE-NOT-LOCATED (err u301))
(define-constant ERROR-RESOURCE-ALREADY-EXISTS (err u302))
(define-constant ERROR-INVALID-DATA-FORMAT (err u303))
(define-constant ERROR-PARAMETER-OUT-OF_RANGE (err u304))
(define-constant ERROR-AUTHENTICATION-FAILURE (err u305))
(define-constant ERROR-UNAUTHORIZED-ACCESS (err u306))
(define-constant ERROR-INSUFFICIENT-PRIVILEGES (err u307))
(define-constant ERROR-OPERATION-FORBIDDEN (err u308))


;; ============================================================
;; Core Data Architecture Definitions
;; ============================================================

;; Primary resource metadata storage mapping
(define-map resource-metadata-vault
    {resource-identifier: uint}
    {
        resource-label: (string-ascii 64),
        original-author: (string-ascii 32),
        current-custodian: principal,
        temporal-measurement: uint,
        origination-block-height: uint,
        category-designation: (string-ascii 32),
        descriptive-markers: (list 8 (string-ascii 24))
    }
)

;; Access authorization management system
(define-map access-authorization-matrix
    {target-resource: uint, authorized-entity: principal}
    {authorization-status: bool}
)

;; Curated compilation registry structure
(define-map compilation-metadata-registry
    {compilation-identifier: uint}
    {
        compilation-title: (string-ascii 64),
        compilation-summary: (string-ascii 256),
        compilation-organizer: principal,
        thematic-focus: (string-ascii 32),
        establishment-block: uint,
        modification-block: uint,
        included-resource-count: uint,
        external-contribution-allowed: bool
    }
)

;; Compilation participant tracking system
(define-map compilation-contributor-registry
    {compilation-ref: uint, contributor-entity: principal}
    {
        participation-status: bool,
        enrollment-block-height: uint,
        organizer-privilege: bool
    }
)

;; Resource inclusion within compilations mapping
(define-map compilation-resource-associations
    {compilation-ref: uint, resource-ref: uint}
    {
        inclusion-contributor: principal,
        inclusion-block-height: uint
    }
)

;; Individual portfolio management structure
(define-map individual-portfolio-registry
    {portfolio-owner: principal, portfolio-sequence: uint}
    {
        portfolio-designation: (string-ascii 64),
        portfolio-narrative: (string-ascii 128),
        genesis-block-height: uint,
        modification-block-height: uint,
        portfolio-resource-count: uint,
        visibility-configuration: bool
    }
)

;; Portfolio resource membership tracking
(define-map portfolio-resource-membership
    {portfolio-curator: principal, portfolio-sequence: uint, resource-ref: uint}
    {
        inclusion-block-height: uint,
        sequence-position: uint
    }
)

;; Portfolio sequence counter management
(define-map portfolio-sequence-trackers
    {portfolio-curator: principal}
    {subsequent-portfolio-identifier: uint}
)

;; Authorization transaction history ledger
(define-map authorization-transaction-ledger
    {resource-ref: uint, authorization-grantor: principal, authorization-recipient: principal}
    {
        authorization-block-height: uint,
        revocation-block-height: uint,
        current-authorization-status: bool
    }
)

;; Resource evaluation and feedback system
(define-map resource-evaluation-registry
    {resource-ref: uint, evaluating-entity: principal}
    {
        evaluation-score: uint,
        evaluation-commentary: (optional (string-ascii 256)),
        most-recent-update: uint,
        initial-evaluation-block: uint
    }
)

;; Aggregated evaluation metrics tracking
(define-map evaluation-statistics-aggregation
    {resource-ref: uint}
    {
        total-evaluation-count: uint,
        most-recent-evaluation-block: uint
    }
)

;; ============================================================
;; Internal Utility Function Library
;; ============================================================

;; Validates resource presence in the vault system
(define-private (confirm-resource-existence (resource-ref uint))
    (is-some (map-get? resource-metadata-vault {resource-identifier: resource-ref}))
)

;; Retrieves temporal measurement for specified resource
(define-private (extract-resource-duration (resource-ref uint))
    (default-to u0 
        (get temporal-measurement 
            (map-get? resource-metadata-vault {resource-identifier: resource-ref})
        )
    )
)

;; Validates individual marker format compliance
(define-private (validate-individual-marker (marker (string-ascii 24)))
    (and 
        (> (len marker) u0)
        (< (len marker) u25)
    )
)

;; Validates complete marker collection format compliance
(define-private (validate-marker-collection (markers (list 8 (string-ascii 24))))
    (and
        (> (len markers) u0)
        (<= (len markers) u8)
        (is-eq (len (filter validate-individual-marker markers)) (len markers))
    )
)

;; Confirms custodial authority for specified resource
(define-private (authenticate-custodial-authority (resource-ref uint) (claimed-custodian principal))
    (match (map-get? resource-metadata-vault {resource-identifier: resource-ref})
        resource-metadata (is-eq (get current-custodian resource-metadata) claimed-custodian)
        false
    )
)

;; Determines subsequent available portfolio identifier
(define-private (determine-next-portfolio-identifier (curator-entity principal))
    (get subsequent-portfolio-identifier (default-to {subsequent-portfolio-identifier: u0} 
        (map-get? portfolio-sequence-trackers {portfolio-curator: curator-entity})))
)

;; ============================================================
;; Primary Public Interface Functions
;; ============================================================

;; Establishes new resource within the vault system
(define-public (establish-vault-resource 
        (resource-label (string-ascii 64))
        (original-author (string-ascii 32))
        (temporal-measurement uint)
        (category-designation (string-ascii 32))
        (descriptive-markers (list 8 (string-ascii 24)))
    )
    (let
        ((fresh-resource-identifier (+ (var-get resource-tracking-index) u1)))

        ;; Data integrity validation procedures
        (asserts! (and (> (len resource-label) u0) (< (len resource-label) u65)) ERROR-INVALID-DATA-FORMAT)
        (asserts! (and (> (len original-author) u0) (< (len original-author) u33)) ERROR-INVALID-DATA-FORMAT)
        (asserts! (and (> temporal-measurement u0) (< temporal-measurement u10000)) ERROR-PARAMETER-OUT-OF_RANGE)
        (asserts! (and (> (len category-designation) u0) (< (len category-designation) u33)) ERROR-INVALID-DATA-FORMAT)
        (asserts! (validate-marker-collection descriptive-markers) ERROR-INVALID-DATA-FORMAT)

        ;; Establish resource metadata record
        (map-insert resource-metadata-vault
            {resource-identifier: fresh-resource-identifier}
            {
                resource-label: resource-label,
                original-author: original-author,
                current-custodian: tx-sender,
                temporal-measurement: temporal-measurement,
                origination-block-height: block-height,
                category-designation: category-designation,
                descriptive-markers: descriptive-markers
            }
        )

        ;; Initialize authorization for resource creator
        (map-insert access-authorization-matrix
            {target-resource: fresh-resource-identifier, authorized-entity: tx-sender}
            {authorization-status: true}
        )

        ;; Increment global tracking index
        (var-set resource-tracking-index fresh-resource-identifier)
        (ok fresh-resource-identifier)
    )
)

;; Eliminates resource from vault system
(define-public (eliminate-vault-resource (resource-ref uint))
    (let
        ((resource-metadata (unwrap! (map-get? resource-metadata-vault {resource-identifier: resource-ref}) ERROR-RESOURCE-NOT-LOCATED)))

        ;; Authority validation procedures
        (asserts! (confirm-resource-existence resource-ref) ERROR-RESOURCE-NOT-LOCATED)
        (asserts! (is-eq (get current-custodian resource-metadata) tx-sender) ERROR-AUTHENTICATION-FAILURE)

        ;; Execute resource elimination
        (map-delete resource-metadata-vault {resource-identifier: resource-ref})
        (map-delete access-authorization-matrix {target-resource: resource-ref, authorized-entity: tx-sender})
        (ok true)
    )
)

;; Transfers custodial responsibility to different entity
(define-public (transfer-custodial-responsibility (resource-ref uint) (successor-custodian principal))
    (let
        ((resource-metadata (unwrap! (map-get? resource-metadata-vault {resource-identifier: resource-ref}) ERROR-RESOURCE-NOT-LOCATED)))

        ;; Authority validation procedures
        (asserts! (confirm-resource-existence resource-ref) ERROR-RESOURCE-NOT-LOCATED)
        (asserts! (is-eq (get current-custodian resource-metadata) tx-sender) ERROR-AUTHENTICATION-FAILURE)

        ;; Execute custodial transfer
        (map-set resource-metadata-vault
            {resource-identifier: resource-ref}
            (merge resource-metadata {current-custodian: successor-custodian})
        )
        (ok true)
    )
)

;; Modifies existing resource metadata attributes
(define-public (modify-resource-attributes 
        (resource-ref uint) 
        (updated-label (string-ascii 64)) 
        (updated-duration uint) 
        (updated-category (string-ascii 32)) 
        (updated-markers (list 8 (string-ascii 24)))
    )
    (let
        ((resource-metadata (unwrap! (map-get? resource-metadata-vault {resource-identifier: resource-ref}) ERROR-RESOURCE-NOT-LOCATED)))

        ;; Authority and data validation procedures
        (asserts! (confirm-resource-existence resource-ref) ERROR-RESOURCE-NOT-LOCATED)
        (asserts! (is-eq (get current-custodian resource-metadata) tx-sender) ERROR-AUTHENTICATION-FAILURE)
        (asserts! (and (> (len updated-label) u0) (< (len updated-label) u65)) ERROR-INVALID-DATA-FORMAT)
        (asserts! (and (> updated-duration u0) (< updated-duration u10000)) ERROR-PARAMETER-OUT-OF_RANGE)
        (asserts! (and (> (len updated-category) u0) (< (len updated-category) u33)) ERROR-INVALID-DATA-FORMAT)
        (asserts! (validate-marker-collection updated-markers) ERROR-INVALID-DATA-FORMAT)

        ;; Execute metadata modification
        (map-set resource-metadata-vault
            {resource-identifier: resource-ref}
            (merge resource-metadata {
                resource-label: updated-label,
                temporal-measurement: updated-duration,
                category-designation: updated-category,
                descriptive-markers: updated-markers
            })
        )
        (ok true)
    )
)

;; Incorporates resource into individual portfolio collection
(define-public (incorporate-into-portfolio 
        (portfolio-sequence uint)
        (resource-ref uint)
    )
    (let
        ((portfolio-metadata (unwrap! (map-get? individual-portfolio-registry {portfolio-owner: tx-sender, portfolio-sequence: portfolio-sequence}) ERROR-RESOURCE-NOT-LOCATED))
         (resource-metadata (unwrap! (map-get? resource-metadata-vault {resource-identifier: resource-ref}) ERROR-RESOURCE-NOT-LOCATED))
         (authorization-status (default-to {authorization-status: false} (map-get? access-authorization-matrix {target-resource: resource-ref, authorized-entity: tx-sender}))))

        ;; Authority and existence validation procedures
        (asserts! (confirm-resource-existence resource-ref) ERROR-RESOURCE-NOT-LOCATED)
        (asserts! (or 
                    (is-eq (get current-custodian resource-metadata) tx-sender)
                    (get authorization-status authorization-status)
                  ) 
                ERROR-UNAUTHORIZED-ACCESS)

        ;; Prevent duplicate inclusions
        (asserts! (is-none (map-get? portfolio-resource-membership {portfolio-curator: tx-sender, portfolio-sequence: portfolio-sequence, resource-ref: resource-ref})) 
                 ERROR-RESOURCE-ALREADY-EXISTS)

        (ok true)
    )
)

;; Establishes access authorization for resource utilization
(define-public (establish-access-authorization 
        (resource-ref uint)
        (authorization-recipient principal)
    )
    (let
        ((resource-metadata (unwrap! (map-get? resource-metadata-vault {resource-identifier: resource-ref}) ERROR-RESOURCE-NOT-LOCATED)))

        ;; Authority validation procedures
        (asserts! (confirm-resource-existence resource-ref) ERROR-RESOURCE-NOT-LOCATED)
        (asserts! (is-eq (get current-custodian resource-metadata) tx-sender) ERROR-AUTHENTICATION-FAILURE)
        (asserts! (not (is-eq tx-sender authorization-recipient)) ERROR-INVALID-DATA-FORMAT)

        ;; Verify authorization does not already exist
        (asserts! (is-none (map-get? access-authorization-matrix {target-resource: resource-ref, authorized-entity: authorization-recipient})) 
                 ERROR-RESOURCE-ALREADY-EXISTS)

        ;; Create authorization record
        (map-insert access-authorization-matrix
            {target-resource: resource-ref, authorized-entity: authorization-recipient}
            {authorization-status: true}
        )

        ;; Document in transaction ledger
        (map-insert authorization-transaction-ledger
            {resource-ref: resource-ref, authorization-grantor: tx-sender, authorization-recipient: authorization-recipient}
            {
                authorization-block-height: block-height,
                revocation-block-height: u0,
                current-authorization-status: true
            }
        )

        (ok true)
    )
)

;; Terminates previously established access authorization
(define-public (terminate-access-authorization 
        (resource-ref uint)
        (authorization-recipient principal)
    )
    (let
        ((resource-metadata (unwrap! (map-get? resource-metadata-vault {resource-identifier: resource-ref}) ERROR-RESOURCE-NOT-LOCATED))
         (authorization-record (unwrap! (map-get? authorization-transaction-ledger {resource-ref: resource-ref, authorization-grantor: tx-sender, authorization-recipient: authorization-recipient}) ERROR-RESOURCE-NOT-LOCATED)))

        ;; Authority validation procedures
        (asserts! (confirm-resource-existence resource-ref) ERROR-RESOURCE-NOT-LOCATED)
        (asserts! (is-eq (get current-custodian resource-metadata) tx-sender) ERROR-AUTHENTICATION-FAILURE)
        (asserts! (get current-authorization-status authorization-record) ERROR-UNAUTHORIZED-ACCESS)

        (ok true)
    )
)

;; Records evaluation feedback for specified resource
(define-public (record-resource-evaluation 
        (resource-ref uint)
        (evaluation-score uint)
        (evaluation-commentary (optional (string-ascii 256)))
    )
    (let
        ((resource-metadata (unwrap! (map-get? resource-metadata-vault {resource-identifier: resource-ref}) ERROR-RESOURCE-NOT-LOCATED))
         (authorization-status (default-to {authorization-status: false} (map-get? access-authorization-matrix {target-resource: resource-ref, authorized-entity: tx-sender})))
         (existing-evaluation (map-get? resource-evaluation-registry {resource-ref: resource-ref, evaluating-entity: tx-sender})))

        ;; Authority and data validation procedures
        (asserts! (confirm-resource-existence resource-ref) ERROR-RESOURCE-NOT-LOCATED)
        (asserts! (or 
                    (is-eq (get current-custodian resource-metadata) tx-sender)
                    (get authorization-status authorization-status)
                  ) 
                ERROR-UNAUTHORIZED-ACCESS)
        (asserts! (and (>= evaluation-score u1) (<= evaluation-score u5)) ERROR-INVALID-DATA-FORMAT)

        ;; Validate commentary length constraints if provided
        (if (is-some evaluation-commentary)
            (asserts! (and 
                        (> (len (default-to "" evaluation-commentary)) u0) 
                        (< (len (default-to "" evaluation-commentary)) u257)
                      ) 
                    ERROR-INVALID-DATA-FORMAT)
            true
        )

        ;; Process evaluation record
        (if (is-some existing-evaluation)
            ;; Update existing evaluation record
            (map-set resource-evaluation-registry
                {resource-ref: resource-ref, evaluating-entity: tx-sender}
                {
                    evaluation-score: evaluation-score,
                    evaluation-commentary: evaluation-commentary,
                    most-recent-update: block-height,
                    initial-evaluation-block: (get initial-evaluation-block (unwrap! existing-evaluation ERROR-RESOURCE-NOT-LOCATED))
                }
            )
            ;; Establish new evaluation record
            (map-insert resource-evaluation-registry
                {resource-ref: resource-ref, evaluating-entity: tx-sender}
                {
                    evaluation-score: evaluation-score,
                    evaluation-commentary: evaluation-commentary,
                    most-recent-update: block-height,
                    initial-evaluation-block: block-height
                }
            )
        )

        ;; Update aggregated statistics
        (match (map-get? evaluation-statistics-aggregation {resource-ref: resource-ref})
            existing-statistics (map-set evaluation-statistics-aggregation
                {resource-ref: resource-ref}
                (merge existing-statistics {
                    total-evaluation-count: (if (is-some existing-evaluation) 
                                          (get total-evaluation-count existing-statistics) 
                                          (+ (get total-evaluation-count existing-statistics) u1)),
                    most-recent-evaluation-block: block-height
                })
            )
            (map-insert evaluation-statistics-aggregation
                {resource-ref: resource-ref}
                {
                    total-evaluation-count: u1,
                    most-recent-evaluation-block: block-height
                }
            )
        )

        (ok true)
    )
)

