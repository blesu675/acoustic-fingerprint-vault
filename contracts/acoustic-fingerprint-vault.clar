;; Acoustic Fingerprint Vault: Distributed Sound Pattern Management Framework
;;
;; This protocol enables decentralized administration of audio pattern assets
;; Participants may catalog sound sequences, delegate ownership privileges, and organize custom archives
;; Implemented using Clarity for secure and verifiable audio asset operations

;; ------------------------------------------------------------
;; Primary Error Response Definitions
;; ------------------------------------------------------------
(define-constant RESPONSE-INVALID-DURATION (err u304))
(define-constant RESPONSE-UNAUTHORIZED-OPERATION (err u305))
(define-constant RESPONSE-ACCESS-DENIED (err u306))
(define-constant RESPONSE-ADMIN-PRIVILEGE-REQUIRED (err u307))
(define-constant RESPONSE-FORBIDDEN-ACTION (err u308))
(define-constant RESPONSE-PATTERN-NOT-FOUND (err u301))
(define-constant RESPONSE-PATTERN-ALREADY-EXISTS (err u302))
(define-constant RESPONSE-INVALID-IDENTIFIER (err u303))

;; ------------------------------------------------------------
;; System Configuration Constants
;; ------------------------------------------------------------
(define-constant HUB-CONTROLLER tx-sender)

;; ------------------------------------------------------------
;; Global State Tracking Variables
;; ------------------------------------------------------------
(define-data-var total-pattern-count uint u0)
(define-data-var total-cluster-count uint u0)

;; ------------------------------------------------------------
;; Core Data Structure Maps
;; ------------------------------------------------------------

;; Primary sound pattern repository
(define-map pattern-vault
    {pattern-key: uint}
    {
        title: (string-ascii 64),
        creator-name: (string-ascii 32),
        ownership-authority: principal,
        duration-value: uint,
        catalog-block: uint,
        genre-classification: (string-ascii 32),
        metadata-tags: (list 8 (string-ascii 24))
    }
)

;; Pattern access control matrix
(define-map listening-permissions
    {pattern-key: uint, user-principal: principal}
    {permission-status: bool}
)

;; User archive organization system
(define-map user-archive-metadata
    {archive-owner: principal, archive-index: uint}
    {
        archive-name: (string-ascii 64),
        archive-notes: (string-ascii 128),
        establishment-block: uint,
        last-update-block: uint,
        pattern-quantity: uint,
        public-visibility: bool
    }
)

;; Archive content tracking
(define-map archive-pattern-links
    {archive-owner: principal, archive-index: uint, pattern-key: uint}
    {
        insertion-block: uint,
        ordering-index: uint
    }
)

;; User archive counter management
(define-map owner-archive-counters
    {owner-principal: principal}
    {highest-archive-index: uint}
)

;; User rating and review system
(define-map pattern-evaluations
    {pattern-key: uint, reviewer: principal}
    {
        rating-value: uint,
        review-text: (optional (string-ascii 256)),
        modification-block: uint,
        original-submission-block: uint
    }
)

;; Aggregated evaluation metrics
(define-map evaluation-summaries
    {pattern-key: uint}
    {
        total-reviews: uint,
        recent-activity-block: uint
    }
)

;; Permission grant audit trail
(define-map access-grant-records
    {pattern-key: uint, granting-party: principal, receiving-party: principal}
    {
        authorization-block: uint,
        termination-block: uint,
        currently-active: bool
    }
)

;; Collaborative cluster framework
(define-map cluster-repository
    {cluster-key: uint}
    {
        cluster-title: (string-ascii 64),
        cluster-description: (string-ascii 256),
        cluster-initiator: principal,
        cluster-theme: (string-ascii 32),
        genesis-block: uint,
        update-block: uint,
        included-patterns: uint,
        open-collaboration: bool
    }
)

;; Cluster participation tracking
(define-map cluster-participants
    {cluster-key: uint, participant: principal}
    {
        participation-active: bool,
        enrollment-block: uint,
        initiator-role: bool
    }
)

;; Cluster pattern associations
(define-map cluster-pattern-registry
    {cluster-key: uint, pattern-key: uint}
    {
        adding-participant: principal,
        association-block: uint
    }
)

;; ------------------------------------------------------------
;; Internal Verification Functions
;; ------------------------------------------------------------

;; Confirms pattern existence in vault
(define-private (verify-pattern-exists (pattern-id uint))
    (is-some (map-get? pattern-vault {pattern-key: pattern-id}))
)

;; Validates ownership authority for pattern
(define-private (verify-ownership-rights (pattern-id uint) (candidate principal))
    (match (map-get? pattern-vault {pattern-key: pattern-id})
        pattern-info (is-eq (get ownership-authority pattern-info) candidate)
        false
    )
)

;; Extracts pattern duration data
(define-private (extract-pattern-duration (pattern-id uint))
    (default-to u0 
        (get duration-value 
            (map-get? pattern-vault {pattern-key: pattern-id})
        )
    )
)

;; Validates individual metadata tag format
(define-private (validate-metadata-tag (tag (string-ascii 24)))
    (and 
        (> (len tag) u0)
        (< (len tag) u25)
    )
)

;; Validates complete metadata tag collection
(define-private (validate-metadata-collection (tag-list (list 8 (string-ascii 24))))
    (and
        (> (len tag-list) u0)
        (<= (len tag-list) u8)
        (is-eq (len (filter validate-metadata-tag tag-list)) (len tag-list))
    )
)

;; Retrieves current archive index for owner
(define-private (fetch-current-archive-index (owner principal))
    (get highest-archive-index (default-to {highest-archive-index: u0} 
        (map-get? owner-archive-counters {owner-principal: owner})))
)

;; Formats pattern identifier for bulk processing
(define-private (format-pattern-reference (pattern-id uint))
    {pattern-key: pattern-id}
)

;; Integrates pattern into cluster during bulk operations
(define-private (integrate-pattern-into-cluster (pattern-reference {pattern-key: uint}))
    (let
        ((target-pattern-id (get pattern-key pattern-reference)))
        (and 
            (verify-pattern-exists target-pattern-id)
            (map-insert cluster-pattern-registry
                {cluster-key: (var-get total-cluster-count), pattern-key: target-pattern-id}
                {
                    adding-participant: tx-sender,
                    association-block: block-height
                }
            )
        )
    )
)

;; ------------------------------------------------------------
;; Public Interface Functions
;; ------------------------------------------------------------

;; Catalogs new sound pattern into the system
(define-public (catalog-sound-pattern 
        (pattern-title (string-ascii 64))
        (creator-identity (string-ascii 32))
        (duration-seconds uint)
        (genre-type (string-ascii 32))
        (metadata-descriptors (list 8 (string-ascii 24)))
    )
    (let
        ((next-pattern-id (+ (var-get total-pattern-count) u1)))

        ;; Parameter validation checks
        (asserts! (and (> (len pattern-title) u0) (< (len pattern-title) u65)) RESPONSE-INVALID-IDENTIFIER)
        (asserts! (and (> (len creator-identity) u0) (< (len creator-identity) u33)) RESPONSE-INVALID-IDENTIFIER)
        (asserts! (and (> duration-seconds u0) (< duration-seconds u10000)) RESPONSE-INVALID-DURATION)
        (asserts! (and (> (len genre-type) u0) (< (len genre-type) u33)) RESPONSE-INVALID-IDENTIFIER)
        (asserts! (validate-metadata-collection metadata-descriptors) RESPONSE-INVALID-IDENTIFIER)

        ;; Register pattern in primary vault
        (map-insert pattern-vault
            {pattern-key: next-pattern-id}
            {
                title: pattern-title,
                creator-name: creator-identity,
                ownership-authority: tx-sender,
                duration-value: duration-seconds,
                catalog-block: block-height,
                genre-classification: genre-type,
                metadata-tags: metadata-descriptors
            }
        )

        ;; Initialize creator access permissions
        (map-insert listening-permissions
            {pattern-key: next-pattern-id, user-principal: tx-sender}
            {permission-status: true}
        )

        ;; Increment global pattern counter
        (var-set total-pattern-count next-pattern-id)
        (ok next-pattern-id)
    )
)

;; Removes pattern from system registry
(define-public (remove-cataloged-pattern (target-pattern-id uint))
    (let
        ((pattern-info (unwrap! (map-get? pattern-vault {pattern-key: target-pattern-id}) RESPONSE-PATTERN-NOT-FOUND)))

        ;; Authorization verification
        (asserts! (verify-pattern-exists target-pattern-id) RESPONSE-PATTERN-NOT-FOUND)
        (asserts! (is-eq (get ownership-authority pattern-info) tx-sender) RESPONSE-UNAUTHORIZED-OPERATION)

        ;; Execute pattern removal
        (map-delete pattern-vault {pattern-key: target-pattern-id})
        (map-delete listening-permissions {pattern-key: target-pattern-id, user-principal: tx-sender})
        (ok true)
    )
)

;; Delegates ownership authority to new principal
(define-public (delegate-pattern-ownership (target-pattern-id uint) (successor-principal principal))
    (let
        ((pattern-info (unwrap! (map-get? pattern-vault {pattern-key: target-pattern-id}) RESPONSE-PATTERN-NOT-FOUND)))

        ;; Authorization and existence verification
        (asserts! (verify-pattern-exists target-pattern-id) RESPONSE-PATTERN-NOT-FOUND)
        (asserts! (is-eq (get ownership-authority pattern-info) tx-sender) RESPONSE-UNAUTHORIZED-OPERATION)

        ;; Execute ownership transfer
        (map-set pattern-vault
            {pattern-key: target-pattern-id}
            (merge pattern-info {ownership-authority: successor-principal})
        )
        (ok true)
    )
)

;; Modifies existing pattern metadata
(define-public (modify-pattern-metadata 
        (target-pattern-id uint) 
        (updated-title (string-ascii 64)) 
        (updated-duration uint) 
        (updated-genre (string-ascii 32)) 
        (updated-metadata (list 8 (string-ascii 24)))
    )
    (let
        ((pattern-info (unwrap! (map-get? pattern-vault {pattern-key: target-pattern-id}) RESPONSE-PATTERN-NOT-FOUND)))

        ;; Authorization and validation checks
        (asserts! (verify-pattern-exists target-pattern-id) RESPONSE-PATTERN-NOT-FOUND)
        (asserts! (is-eq (get ownership-authority pattern-info) tx-sender) RESPONSE-UNAUTHORIZED-OPERATION)
        (asserts! (and (> (len updated-title) u0) (< (len updated-title) u65)) RESPONSE-INVALID-IDENTIFIER)
        (asserts! (and (> updated-duration u0) (< updated-duration u10000)) RESPONSE-INVALID-DURATION)
        (asserts! (and (> (len updated-genre) u0) (< (len updated-genre) u33)) RESPONSE-INVALID-IDENTIFIER)
        (asserts! (validate-metadata-collection updated-metadata) RESPONSE-INVALID-IDENTIFIER)

        ;; Apply metadata modifications
        (map-set pattern-vault
            {pattern-key: target-pattern-id}
            (merge pattern-info {
                title: updated-title,
                duration-value: updated-duration,
                genre-classification: updated-genre,
                metadata-tags: updated-metadata
            })
        )
        (ok true)
    )
)

;; Authorizes listening access to specific pattern
(define-public (authorize-pattern-access 
        (target-pattern-id uint)
        (beneficiary-principal principal)
    )
    (let
        ((pattern-info (unwrap! (map-get? pattern-vault {pattern-key: target-pattern-id}) RESPONSE-PATTERN-NOT-FOUND)))

        ;; Permission and duplication checks
        (asserts! (verify-pattern-exists target-pattern-id) RESPONSE-PATTERN-NOT-FOUND)
        (asserts! (is-eq (get ownership-authority pattern-info) tx-sender) RESPONSE-UNAUTHORIZED-OPERATION)
        (asserts! (not (is-eq tx-sender beneficiary-principal)) RESPONSE-INVALID-IDENTIFIER)

        ;; Prevent duplicate authorization
        (asserts! (is-none (map-get? listening-permissions {pattern-key: target-pattern-id, user-principal: beneficiary-principal})) 
                 RESPONSE-PATTERN-ALREADY-EXISTS)

        ;; Execute access authorization
        (map-insert listening-permissions
            {pattern-key: target-pattern-id, user-principal: beneficiary-principal}
            {permission-status: true}
        )

        ;; Document authorization transaction
        (map-insert access-grant-records
            {pattern-key: target-pattern-id, granting-party: tx-sender, receiving-party: beneficiary-principal}
            {
                authorization-block: block-height,
                termination-block: u0,
                currently-active: true
            }
        )

        (ok true)
    )
)

;; Terminates previously granted access authorization
(define-public (terminate-pattern-access 
        (target-pattern-id uint)
        (target-principal principal)
    )
    (let
        ((pattern-info (unwrap! (map-get? pattern-vault {pattern-key: target-pattern-id}) RESPONSE-PATTERN-NOT-FOUND))
         (grant-record (unwrap! (map-get? access-grant-records {pattern-key: target-pattern-id, granting-party: tx-sender, receiving-party: target-principal}) RESPONSE-PATTERN-NOT-FOUND)))

        ;; Authorization and status verification
        (asserts! (verify-pattern-exists target-pattern-id) RESPONSE-PATTERN-NOT-FOUND)
        (asserts! (is-eq (get ownership-authority pattern-info) tx-sender) RESPONSE-UNAUTHORIZED-OPERATION)
        (asserts! (get currently-active grant-record) RESPONSE-ACCESS-DENIED)

        (ok true)
    )
)

;; Records user evaluation for sound pattern
(define-public (record-pattern-evaluation 
        (target-pattern-id uint)
        (rating-score uint)
        (review-commentary (optional (string-ascii 256)))
    )
    (let
        ((pattern-info (unwrap! (map-get? pattern-vault {pattern-key: target-pattern-id}) RESPONSE-PATTERN-NOT-FOUND))
         (user-permissions (default-to {permission-status: false} (map-get? listening-permissions {pattern-key: target-pattern-id, user-principal: tx-sender})))
         (prior-evaluation (map-get? pattern-evaluations {pattern-key: target-pattern-id, reviewer: tx-sender})))

        ;; Access and rating validation
        (asserts! (verify-pattern-exists target-pattern-id) RESPONSE-PATTERN-NOT-FOUND)
        (asserts! (or 
                    (is-eq (get ownership-authority pattern-info) tx-sender)
                    (get permission-status user-permissions)
                  ) 
                RESPONSE-ACCESS-DENIED)
        (asserts! (and (>= rating-score u1) (<= rating-score u5)) RESPONSE-INVALID-IDENTIFIER)

        ;; Commentary length validation when provided
        (if (is-some review-commentary)
            (asserts! (and 
                        (> (len (default-to "" review-commentary)) u0) 
                        (< (len (default-to "" review-commentary)) u257)
                      ) 
                    RESPONSE-INVALID-IDENTIFIER)
            true
        )

        ;; Store or update evaluation data
        (if (is-some prior-evaluation)
            ;; Modify existing evaluation
            (map-set pattern-evaluations
                {pattern-key: target-pattern-id, reviewer: tx-sender}
                {
                    rating-value: rating-score,
                    review-text: review-commentary,
                    modification-block: block-height,
                    original-submission-block: (get original-submission-block (unwrap! prior-evaluation RESPONSE-PATTERN-NOT-FOUND))
                }
            )
            ;; Create new evaluation entry
            (map-insert pattern-evaluations
                {pattern-key: target-pattern-id, reviewer: tx-sender}
                {
                    rating-value: rating-score,
                    review-text: review-commentary,
                    modification-block: block-height,
                    original-submission-block: block-height
                }
            )
        )

        ;; Update evaluation summary statistics
        (match (map-get? evaluation-summaries {pattern-key: target-pattern-id})
            current-summary (map-set evaluation-summaries
                {pattern-key: target-pattern-id}
                (merge current-summary {
                    total-reviews: (if (is-some prior-evaluation) 
                                      (get total-reviews current-summary) 
                                      (+ (get total-reviews current-summary) u1)),
                    recent-activity-block: block-height
                })
            )
            (map-insert evaluation-summaries
                {pattern-key: target-pattern-id}
                {
                    total-reviews: u1,
                    recent-activity-block: block-height
                }
            )
        )

        (ok true)
    )
)

;; Inserts pattern into personal archive
(define-public (insert-into-personal-archive 
        (target-archive-index uint)
        (target-pattern-id uint)
    )
    (let
        ((archive-info (unwrap! (map-get? user-archive-metadata {archive-owner: tx-sender, archive-index: target-archive-index}) RESPONSE-PATTERN-NOT-FOUND))
         (pattern-info (unwrap! (map-get? pattern-vault {pattern-key: target-pattern-id}) RESPONSE-PATTERN-NOT-FOUND))
         (access-status (default-to {permission-status: false} (map-get? listening-permissions {pattern-key: target-pattern-id, user-principal: tx-sender}))))

        ;; Existence and access validation
        (asserts! (verify-pattern-exists target-pattern-id) RESPONSE-PATTERN-NOT-FOUND)
        (asserts! (or 
                    (is-eq (get ownership-authority pattern-info) tx-sender)
                    (get permission-status access-status)
                  ) 
                RESPONSE-ACCESS-DENIED)

        ;; Prevent duplicate entries
        (asserts! (is-none (map-get? archive-pattern-links {archive-owner: tx-sender, archive-index: target-archive-index, pattern-key: target-pattern-id})) 
                 RESPONSE-PATTERN-ALREADY-EXISTS)

        (ok true)
    )
)

;; Establishes collaborative pattern cluster
(define-public (establish-pattern-cluster
        (cluster-name (string-ascii 64))
        (cluster-notes (string-ascii 256))
        (thematic-style (string-ascii 32))
        (founding-patterns (list 20 uint))
        (collaboration-enabled bool)
    )
    (let
        ((next-cluster-id (+ (var-get total-cluster-count) u1))
         (verified-patterns (filter verify-pattern-exists founding-patterns)))

        ;; Input parameter validation
        (asserts! (and (> (len cluster-name) u0) (< (len cluster-name) u65)) RESPONSE-INVALID-IDENTIFIER)
        (asserts! (and (> (len cluster-notes) u0) (< (len cluster-notes) u257)) RESPONSE-INVALID-IDENTIFIER)
        (asserts! (and (> (len thematic-style) u0) (< (len thematic-style) u33)) RESPONSE-INVALID-IDENTIFIER)

        ;; Establish initiator participation record
        (map-insert cluster-participants
            {cluster-key: next-cluster-id, participant: tx-sender}
            {
                participation-active: true,
                enrollment-block: block-height,
                initiator-role: true
            }
        )

        ;; Integrate verified patterns into cluster
        (map integrate-pattern-into-cluster (map format-pattern-reference verified-patterns))

        ;; Update global cluster counter
        (var-set total-cluster-count next-cluster-id)

        (ok next-cluster-id)
    )
)

