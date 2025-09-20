;; TechHive-Orchestrator
;; Enables secure ownership tracking, collaborative collections, and decentralized asset distribution
;; Built on Clarity blockchain for immutable record-keeping and transparent operations

;; ------------------------------------------------------------
;; Protocol Configuration and Global State Management
;; ------------------------------------------------------------

;; Global state variables for tracking system-wide counters
(define-data-var vault-asset-sequence uint u0)
(define-data-var collaborative-group-sequence uint u0)

;; System access control and validation constants
(define-constant PROTOCOL-ADMINISTRATOR tx-sender)
(define-constant INVALID-AUTHORIZATION-ERROR (err u306))
(define-constant ADMINISTRATIVE-PRIVILEGE-ERROR (err u307))
(define-constant OPERATION-FORBIDDEN-ERROR (err u308))
(define-constant RESOURCE-NOT-LOCATED-ERROR (err u301))
(define-constant PARAMETER-VALIDATION-ERROR (err u304))
(define-constant AUTHENTICATION-FAILURE-ERROR (err u305))
(define-constant DUPLICATE-RESOURCE-ERROR (err u302))
(define-constant IDENTIFIER-FORMAT-ERROR (err u303))

;; ------------------------------------------------------------
;; Data Structure Schemas for Asset Management
;; ------------------------------------------------------------

;; Core asset registry for all creative works in the vault
(define-map vault-asset-registry
    {asset-identifier: uint}
    {
        work-title: (string-ascii 64),
        artist-attribution: (string-ascii 32),
        ownership-principal: principal,
        content-duration: uint,
        creation-block-height: uint,
        content-category: (string-ascii 32),
        descriptive-metadata: (list 8 (string-ascii 24))
    }
)

;; Collaborative group management system
(define-map collaborative-group-index
    {group-identifier: uint}
    {
        group-designation: (string-ascii 64),
        group-overview: (string-ascii 256),
        founding-member: principal,
        thematic-category: (string-ascii 32),
        establishment-block: uint,
        modification-block: uint,
        asset-quantity: uint,
        open-collaboration: bool
    }
)

;; Individual curator library tracking mechanism
(define-map curator-collection-registry
    {collection-owner: principal, collection-sequence: uint}
    {
        collection-title: (string-ascii 64),
        collection-synopsis: (string-ascii 128),
        creation-block-timestamp: uint,
        update-block-timestamp: uint,
        contained-assets: uint,
        public-visibility: bool
    }
)

;; Asset access control and permission management
(define-map asset-access-privileges
    {asset-identifier: uint, authorized-viewer: principal}
    {access-permission-status: bool}
)

;; User engagement and rating system
(define-map community-asset-reviews
    {asset-identifier: uint, reviewing-user: principal}
    {
        quality-rating: uint,
        written-commentary: (optional (string-ascii 256)),
        review-update-block: uint,
        initial-review-block: uint
    }
)

;; Aggregated feedback analytics storage
(define-map asset-feedback-analytics
    {asset-identifier: uint}
    {
        total-review-count: uint,
        most-recent-review-block: uint
    }
)

;; Group membership tracking and administration
(define-map group-membership-records
    {group-identifier: uint, member-principal: principal}
    {
        membership-active: bool,
        join-block-height: uint,
        founder-designation: bool
    }
)

;; Asset-group relationship mapping
(define-map group-asset-associations
    {group-identifier: uint, asset-identifier: uint}
    {
        contributing-member: principal,
        addition-block-height: uint
    }
)

;; Library asset organization system
(define-map library-asset-catalog
    {library-owner: principal, library-sequence: uint, asset-identifier: uint}
    {
        cataloging-block: uint,
        presentation-order: uint
    }
)

;; Permission grant/revoke audit trail
(define-map access-permission-log
    {asset-identifier: uint, permission-grantor: principal, permission-recipient: principal}
    {
        authorization-block: uint,
        revocation-block: uint,
        current-status: bool
    }
)

;; Curator library counter management
(define-map curator-sequence-tracker
    {curator-principal: principal}
    {current-library-sequence: uint}
)

;; ------------------------------------------------------------
;; Internal Validation and Utility Functions
;; ------------------------------------------------------------

;; Validates asset existence in the vault registry
(define-private (validate-asset-existence (asset-id uint))
    (is-some (map-get? vault-asset-registry {asset-identifier: asset-id}))
)

;; Confirms ownership rights for specified asset
(define-private (confirm-asset-ownership (asset-id uint) (potential-owner principal))
    (match (map-get? vault-asset-registry {asset-identifier: asset-id})
        asset-record (is-eq (get ownership-principal asset-record) potential-owner)
        false
    )
)

;; Retrieves asset duration for calculations
(define-private (extract-asset-duration (asset-id uint))
    (default-to u0 
        (get content-duration 
            (map-get? vault-asset-registry {asset-identifier: asset-id})
        )
    )
)

;; Validates individual metadata tag formatting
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

;; Retrieves current library sequence for curator
(define-private (get-curator-library-sequence (curator-address principal))
    (get current-library-sequence (default-to {current-library-sequence: u0} 
        (map-get? curator-sequence-tracker {curator-principal: curator-address})))
)

;; Transforms asset identifier for batch processing
(define-private (transform-asset-identifier (asset-id uint))
    {asset-identifier: asset-id}
)

;; Processes asset addition to collaborative groups
(define-private (process-group-asset-addition (asset-data {asset-identifier: uint}))
    (let
        ((target-asset-id (get asset-identifier asset-data)))
        (and 
            (validate-asset-existence target-asset-id)
            (map-insert group-asset-associations
                {group-identifier: (var-get collaborative-group-sequence), asset-identifier: target-asset-id}
                {
                    contributing-member: tx-sender,
                    addition-block-height: block-height
                }
            )
        )
    )
)

;; ------------------------------------------------------------
;; Primary Asset Management Functions
;; ------------------------------------------------------------

;; Establishes new creative asset in vault registry
(define-public (establish-creative-asset 
        (work-title (string-ascii 64))
        (artist-name (string-ascii 32))
        (content-length uint)
        (category-type (string-ascii 32))
        (metadata-tags (list 8 (string-ascii 24)))
    )
    (let
        ((next-asset-identifier (+ (var-get vault-asset-sequence) u1)))

        ;; Comprehensive input validation protocol
        (asserts! (and (> (len work-title) u0) (< (len work-title) u65)) IDENTIFIER-FORMAT-ERROR)
        (asserts! (and (> (len artist-name) u0) (< (len artist-name) u33)) IDENTIFIER-FORMAT-ERROR)
        (asserts! (and (> content-length u0) (< content-length u10000)) PARAMETER-VALIDATION-ERROR)
        (asserts! (and (> (len category-type) u0) (< (len category-type) u33)) IDENTIFIER-FORMAT-ERROR)
        (asserts! (validate-metadata-collection metadata-tags) IDENTIFIER-FORMAT-ERROR)

        ;; Register asset in primary vault registry
        (map-insert vault-asset-registry
            {asset-identifier: next-asset-identifier}
            {
                work-title: work-title,
                artist-attribution: artist-name,
                ownership-principal: tx-sender,
                content-duration: content-length,
                creation-block-height: block-height,
                content-category: category-type,
                descriptive-metadata: metadata-tags
            }
        )

        ;; Initialize default access permissions for creator
        (map-insert asset-access-privileges
            {asset-identifier: next-asset-identifier, authorized-viewer: tx-sender}
            {access-permission-status: true}
        )

        ;; Update global asset counter and return identifier
        (var-set vault-asset-sequence next-asset-identifier)
        (ok next-asset-identifier)
    )
)

;; Permanently removes asset from vault registry
(define-public (eliminate-vault-asset (target-asset-id uint))
    (let
        ((asset-record (unwrap! (map-get? vault-asset-registry {asset-identifier: target-asset-id}) RESOURCE-NOT-LOCATED-ERROR)))

        ;; Validate asset existence and ownership
        (asserts! (validate-asset-existence target-asset-id) RESOURCE-NOT-LOCATED-ERROR)
        (asserts! (is-eq (get ownership-principal asset-record) tx-sender) AUTHENTICATION-FAILURE-ERROR)

        ;; Execute asset removal from all mappings
        (map-delete vault-asset-registry {asset-identifier: target-asset-id})
        (map-delete asset-access-privileges {asset-identifier: target-asset-id, authorized-viewer: tx-sender})
        (ok true)
    )
)

;; Modifies comprehensive asset information
(define-public (modify-asset-properties 
        (target-asset-id uint) 
        (updated-title (string-ascii 64)) 
        (updated-duration uint) 
        (updated-category (string-ascii 32)) 
        (updated-metadata (list 8 (string-ascii 24)))
    )
    (let
        ((asset-record (unwrap! (map-get? vault-asset-registry {asset-identifier: target-asset-id}) RESOURCE-NOT-LOCATED-ERROR)))

        ;; Comprehensive validation checks
        (asserts! (validate-asset-existence target-asset-id) RESOURCE-NOT-LOCATED-ERROR)
        (asserts! (is-eq (get ownership-principal asset-record) tx-sender) AUTHENTICATION-FAILURE-ERROR)
        (asserts! (and (> (len updated-title) u0) (< (len updated-title) u65)) IDENTIFIER-FORMAT-ERROR)
        (asserts! (and (> updated-duration u0) (< updated-duration u10000)) PARAMETER-VALIDATION-ERROR)
        (asserts! (and (> (len updated-category) u0) (< (len updated-category) u33)) IDENTIFIER-FORMAT-ERROR)
        (asserts! (validate-metadata-collection updated-metadata) IDENTIFIER-FORMAT-ERROR)

        ;; Apply comprehensive asset updates
        (map-set vault-asset-registry
            {asset-identifier: target-asset-id}
            (merge asset-record {
                work-title: updated-title,
                content-duration: updated-duration,
                content-category: updated-category,
                descriptive-metadata: updated-metadata
            })
        )
        (ok true)
    )
)

;; Transfers complete asset ownership rights
(define-public (execute-ownership-transfer (target-asset-id uint) (destination-owner principal))
    (let
        ((asset-record (unwrap! (map-get? vault-asset-registry {asset-identifier: target-asset-id}) RESOURCE-NOT-LOCATED-ERROR)))

        ;; Validate transfer prerequisites
        (asserts! (validate-asset-existence target-asset-id) RESOURCE-NOT-LOCATED-ERROR)
        (asserts! (is-eq (get ownership-principal asset-record) tx-sender) AUTHENTICATION-FAILURE-ERROR)

        ;; Execute ownership transfer operation
        (map-set vault-asset-registry
            {asset-identifier: target-asset-id}
            (merge asset-record {ownership-principal: destination-owner})
        )
        (ok true)
    )
)

;; Authorizes asset access for external users
(define-public (authorize-asset-access 
        (target-asset-id uint)
        (authorized-user principal)
    )
    (let
        ((asset-record (unwrap! (map-get? vault-asset-registry {asset-identifier: target-asset-id}) RESOURCE-NOT-LOCATED-ERROR)))

        ;; Validate authorization prerequisites
        (asserts! (validate-asset-existence target-asset-id) RESOURCE-NOT-LOCATED-ERROR)
        (asserts! (is-eq (get ownership-principal asset-record) tx-sender) AUTHENTICATION-FAILURE-ERROR)
        (asserts! (not (is-eq tx-sender authorized-user)) IDENTIFIER-FORMAT-ERROR)

        ;; Prevent duplicate authorization entries
        (asserts! (is-none (map-get? asset-access-privileges {asset-identifier: target-asset-id, authorized-viewer: authorized-user})) 
                 DUPLICATE-RESOURCE-ERROR)

        ;; Grant access permission
        (map-insert asset-access-privileges
            {asset-identifier: target-asset-id, authorized-viewer: authorized-user}
            {access-permission-status: true}
        )

        ;; Document permission grant in audit log
        (map-insert access-permission-log
            {asset-identifier: target-asset-id, permission-grantor: tx-sender, permission-recipient: authorized-user}
            {
                authorization-block: block-height,
                revocation-block: u0,
                current-status: true
            }
        )

        (ok true)
    )
)

;; Revokes previously granted asset access
(define-public (revoke-asset-authorization 
        (target-asset-id uint)
        (target-user principal)
    )
    (let
        ((asset-record (unwrap! (map-get? vault-asset-registry {asset-identifier: target-asset-id}) RESOURCE-NOT-LOCATED-ERROR))
         (permission-record (unwrap! (map-get? access-permission-log {asset-identifier: target-asset-id, permission-grantor: tx-sender, permission-recipient: target-user}) RESOURCE-NOT-LOCATED-ERROR)))

        ;; Validate revocation prerequisites
        (asserts! (validate-asset-existence target-asset-id) RESOURCE-NOT-LOCATED-ERROR)
        (asserts! (is-eq (get ownership-principal asset-record) tx-sender) AUTHENTICATION-FAILURE-ERROR)
        (asserts! (get current-status permission-record) INVALID-AUTHORIZATION-ERROR)

        (ok true)
    )
)

;; Integrates asset into personal curator library
(define-public (integrate-library-asset 
        (target-library-id uint)
        (target-asset-id uint)
    )
    (let
        ((library-record (unwrap! (map-get? curator-collection-registry {collection-owner: tx-sender, collection-sequence: target-library-id}) RESOURCE-NOT-LOCATED-ERROR))
         (asset-record (unwrap! (map-get? vault-asset-registry {asset-identifier: target-asset-id}) RESOURCE-NOT-LOCATED-ERROR))
         (access-status (default-to {access-permission-status: false} (map-get? asset-access-privileges {asset-identifier: target-asset-id, authorized-viewer: tx-sender}))))

        ;; Validate integration prerequisites
        (asserts! (validate-asset-existence target-asset-id) RESOURCE-NOT-LOCATED-ERROR)
        (asserts! (or 
                    (is-eq (get ownership-principal asset-record) tx-sender)
                    (get access-permission-status access-status)
                  ) 
                INVALID-AUTHORIZATION-ERROR)

        ;; Prevent duplicate library entries
        (asserts! (is-none (map-get? library-asset-catalog {library-owner: tx-sender, library-sequence: target-library-id, asset-identifier: target-asset-id})) 
                 DUPLICATE-RESOURCE-ERROR)

        (ok true)
    )
)

;; Records comprehensive user feedback for assets
(define-public (record-asset-evaluation 
        (target-asset-id uint)
        (quality-score uint)
        (evaluation-notes (optional (string-ascii 256)))
    )
    (let
        ((asset-record (unwrap! (map-get? vault-asset-registry {asset-identifier: target-asset-id}) RESOURCE-NOT-LOCATED-ERROR))
         (access-status (default-to {access-permission-status: false} (map-get? asset-access-privileges {asset-identifier: target-asset-id, authorized-viewer: tx-sender})))
         (existing-review (map-get? community-asset-reviews {asset-identifier: target-asset-id, reviewing-user: tx-sender})))

        ;; Validate evaluation prerequisites
        (asserts! (validate-asset-existence target-asset-id) RESOURCE-NOT-LOCATED-ERROR)
        (asserts! (or 
                    (is-eq (get ownership-principal asset-record) tx-sender)
                    (get access-permission-status access-status)
                  ) 
                INVALID-AUTHORIZATION-ERROR)
        (asserts! (and (>= quality-score u1) (<= quality-score u5)) IDENTIFIER-FORMAT-ERROR)

        ;; Validate optional commentary length
        (if (is-some evaluation-notes)
            (asserts! (and 
                        (> (len (default-to "" evaluation-notes)) u0) 
                        (< (len (default-to "" evaluation-notes)) u257)
                      ) 
                    IDENTIFIER-FORMAT-ERROR)
            true
        )

        ;; Process review submission or update
        (if (is-some existing-review)
            ;; Update existing evaluation
            (map-set community-asset-reviews
                {asset-identifier: target-asset-id, reviewing-user: tx-sender}
                {
                    quality-rating: quality-score,
                    written-commentary: evaluation-notes,
                    review-update-block: block-height,
                    initial-review-block: (get initial-review-block (unwrap! existing-review RESOURCE-NOT-LOCATED-ERROR))
                }
            )
            ;; Create new evaluation entry
            (map-insert community-asset-reviews
                {asset-identifier: target-asset-id, reviewing-user: tx-sender}
                {
                    quality-rating: quality-score,
                    written-commentary: evaluation-notes,
                    review-update-block: block-height,
                    initial-review-block: block-height
                }
            )
        )

        ;; Update aggregated feedback analytics
        (match (map-get? asset-feedback-analytics {asset-identifier: target-asset-id})
            existing-analytics (map-set asset-feedback-analytics
                {asset-identifier: target-asset-id}
                (merge existing-analytics {
                    total-review-count: (if (is-some existing-review) 
                                          (get total-review-count existing-analytics) 
                                          (+ (get total-review-count existing-analytics) u1)),
                    most-recent-review-block: block-height
                })
            )
            (map-insert asset-feedback-analytics
                {asset-identifier: target-asset-id}
                {
                    total-review-count: u1,
                    most-recent-review-block: block-height
                }
            )
        )

        (ok true)
    )
)

;; Establishes thematic collaborative asset groups
(define-public (establish-collaborative-group
        (group-name (string-ascii 64))
        (group-description (string-ascii 256))
        (thematic-genre (string-ascii 32))
        (founding-assets (list 20 uint))
        (collaboration-enabled bool)
    )
    (let
        ((new-group-identifier (+ (var-get collaborative-group-sequence) u1))
         (verified-assets (filter validate-asset-existence founding-assets)))

        ;; Validate group creation parameters
        (asserts! (and (> (len group-name) u0) (< (len group-name) u65)) IDENTIFIER-FORMAT-ERROR)
        (asserts! (and (> (len group-description) u0) (< (len group-description) u257)) IDENTIFIER-FORMAT-ERROR)
        (asserts! (and (> (len thematic-genre) u0) (< (len thematic-genre) u33)) IDENTIFIER-FORMAT-ERROR)

        ;; Register founding member in group membership
        (map-insert group-membership-records
            {group-identifier: new-group-identifier, member-principal: tx-sender}
            {
                membership-active: true,
                join-block-height: block-height,
                founder-designation: true
            }
        )

        ;; Process verified assets for group inclusion
        (map process-group-asset-addition (map transform-asset-identifier verified-assets))

        ;; Update global group counter
        (var-set collaborative-group-sequence new-group-identifier)

        (ok new-group-identifier)
    )
)

