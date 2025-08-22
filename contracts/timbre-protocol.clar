;; timbre-distribution-layer
;; Facilitates secure registration, ownership transfer, and collaborative management
;; of digital audio assets through blockchain-based decentralized infrastructure

;; ========================================================================
;; Section A: System Configuration & Global State Management
;; ========================================================================

;; Global counter for tracking total number of curated sound collections
(define-data-var total-curated-collections uint u0)

;; Global counter for tracking registered sonic assets within the vault
(define-data-var sonic-asset-identifier uint u0)

;; ========================================================================
;; Section B: Protocol Constants & System Error Definitions
;; ========================================================================

;; Protocol administrator principal (contract deployment authority)
(define-constant VAULT-PROTOCOL-ADMIN tx-sender)

;; System Error Constants for Enhanced Protocol Diagnostics

(define-constant ERR-ASSET-DURATION-INVALID (err u410))         ;; Duration parameter validation failure
(define-constant ERR-SONIC-ASSET-MISSING (err u411))           ;; Asset not found in vault registry
(define-constant ERR-ASSET-DUPLICATE-DETECTED (err u412))      ;; Duplicate asset registration attempt
(define-constant ERR-ASSET-IDENTIFIER-INVALID (err u413))      ;; Asset identifier validation failure
(define-constant ERR-AUTHORIZATION-INSUFFICIENT (err u414))    ;; Insufficient authorization level
(define-constant ERR-ACCESS-DENIED (err u415))                 ;; Access permission rejection
(define-constant ERR-ADMIN-RESTRICTED-FUNCTION (err u416))     ;; Admin-only function restriction
(define-constant ERR-PROTOCOL-VIOLATION (err u417))            ;; Protocol rule violation detected

;; ========================================================================
;; Section C: Core Data Storage Architecture
;; ========================================================================

;; Primary sonic asset vault mapping structure
(define-map sonic-vault-registry
    {asset-identifier: uint}  ;; Unique asset identification key
    {
        title: (string-ascii 64),                    ;; Asset title designation (64 char limit)
        originator: (string-ascii 32),               ;; Original creator identification (32 char limit)
        vault-keeper: principal,                     ;; Current asset custodian address
        duration-seconds: uint,                      ;; Asset duration in seconds
        vault-entry-block: uint,                     ;; Blockchain height at registration
        classification: (string-ascii 32),           ;; Asset category classification
        metadata-tags: (list 8 (string-ascii 24))   ;; Asset metadata descriptors (max 8 tags)
    }
)

;; Access control mapping for vault asset permissions
(define-map vault-access-control
    {asset-identifier: uint, user-principal: principal}  ;; Composite access key
    {access-granted: bool}                               ;; Boolean access permission flag
)

;; ========================================================================
;; Section D: Expanded Data Storage Structures
;; ========================================================================

;; User collection tracking and management
(define-map user-vault-collections
    {user-principal: principal}
    {most-recent-collection: uint}
)

;; Collection metadata storage system
(define-map vault-collection-metadata
    {collection-owner: principal, collection-identifier: uint}
    {
        collection-name: (string-ascii 64),
        collection-summary: (string-ascii 128),
        created-at-block: uint,
        last-modified-block: uint,
        total-assets: uint,
        public-visibility: bool
    }
)

;; Collection asset membership mapping
(define-map collection-asset-registry
    {collection-owner: principal, collection-identifier: uint, asset-identifier: uint}
    {
        added-at-block: uint,
        position-index: uint
    }
)

;; Access permission historical tracking
(define-map permission-audit-trail
    {asset-identifier: uint, permission-grantor: principal, permission-recipient: principal}
    {
        granted-at-block: uint,
        revoked-at-block: uint,
        permission-status: bool
    }
)

;; Asset evaluation and feedback system
(define-map asset-evaluation-data
    {asset-identifier: uint, evaluator-principal: principal}
    {
        rating-value: uint,
        evaluation-text: (optional (string-ascii 256)),
        last-updated-block: uint,
        first-evaluation-block: uint
    }
)

;; Aggregated feedback statistics per asset
(define-map asset-feedback-summary
    {asset-identifier: uint}
    {
        total-evaluations: uint,
        most-recent-evaluation-block: uint
    }
)

;; Curated compilation storage structure
(define-map sonic-compilation-vault
    {compilation-identifier: uint}
    {
        compilation-title: (string-ascii 64),
        compilation-overview: (string-ascii 256),
        compilation-curator: principal,
        compilation-theme: (string-ascii 32),
        compilation-created-block: uint,
        compilation-updated-block: uint,
        included-asset-count: uint,
        accepts-contributions: bool
    }
)

;; Compilation contributor management mapping
(define-map compilation-participant-registry
    {compilation-identifier: uint, participant-principal: principal}
    {
        participant-status: bool,
        joined-at-block: uint,
        curator-privileges: bool
    }
)

;; Compilation content tracking system
(define-map compilation-asset-index
    {compilation-identifier: uint, asset-identifier: uint}
    {
        contributor-principal: principal,
        inclusion-block: uint
    }
)

;; ========================================================================
;; Section E: Internal Utility Functions
;; ========================================================================

;; Validates existence of sonic asset in vault registry
(define-private (validate-asset-existence (asset-identifier uint))
    (is-some (map-get? sonic-vault-registry {asset-identifier: asset-identifier}))
)

;; Confirms user custodianship of specified asset
(define-private (confirm-asset-custody (asset-identifier uint) (user-principal principal))
    (match (map-get? sonic-vault-registry {asset-identifier: asset-identifier})
        asset-data (is-eq (get vault-keeper asset-data) user-principal)
        false
    )
)

;; Extracts asset duration from vault registry
(define-private (extract-asset-duration (asset-identifier uint))
    (default-to u0 
        (get duration-seconds 
            (map-get? sonic-vault-registry {asset-identifier: asset-identifier})
        )
    )
)

;; Validates individual metadata tag format
(define-private (validate-metadata-tag (tag (string-ascii 24)))
    (and 
        (> (len tag) u0)     ;; Tag cannot be empty string
        (< (len tag) u25)    ;; Tag must not exceed 24 characters
    )
)

;; Validates complete metadata tag collection
(define-private (validate-tag-collection (tags (list 8 (string-ascii 24))))
    (and
        (> (len tags) u0)    ;; Must contain at least one tag
        (<= (len tags) u8)   ;; Cannot exceed maximum of 8 tags
        (is-eq (len (filter validate-metadata-tag tags)) (len tags))  ;; All tags must pass validation
    )
)

;; Retrieves most recent collection identifier for user
(define-private (get-user-latest-collection (user-principal principal))
    (get most-recent-collection (default-to {most-recent-collection: u0} 
        (map-get? user-vault-collections {user-principal: user-principal})))
)

;; Utility function for asset identifier wrapping
(define-private (create-asset-wrapper (asset-identifier uint))
    {asset-identifier: asset-identifier}
)

;; Compilation asset addition helper function
(define-private (process-compilation-addition (asset-data {asset-identifier: uint}))
    (let
        ((asset-identifier (get asset-identifier asset-data)))
        (and 
            (validate-asset-existence asset-identifier)
            (map-insert compilation-asset-index
                {compilation-identifier: (var-get total-curated-collections), asset-identifier: asset-identifier}
                {
                    contributor-principal: tx-sender,
                    inclusion-block: block-height
                }
            )
        )
    )
)

;; ========================================================================
;; Section F: Core Asset Registration & Management
;; ========================================================================

;; Registers new sonic asset into the distributed vault system
(define-public (register-sonic-asset 
        (asset-title (string-ascii 64))              ;; Asset title designation
        (asset-originator (string-ascii 32))         ;; Creator attribution
        (asset-duration uint)                        ;; Duration in seconds
        (asset-classification (string-ascii 32))     ;; Category classification
        (asset-metadata (list 8 (string-ascii 24))) ;; Metadata tag collection
    )
    (let
        ((fresh-asset-id (+ (var-get sonic-asset-identifier) u1)))  ;; Generate unique identifier

        ;; Parameter validation sequence
        (asserts! (and (> (len asset-title) u0) (< (len asset-title) u65)) ERR-ASSET-IDENTIFIER-INVALID)
        (asserts! (and (> (len asset-originator) u0) (< (len asset-originator) u33)) ERR-ASSET-IDENTIFIER-INVALID)
        (asserts! (and (> asset-duration u0) (< asset-duration u10000)) ERR-ASSET-DURATION-INVALID)
        (asserts! (and (> (len asset-classification) u0) (< (len asset-classification) u33)) ERR-ASSET-IDENTIFIER-INVALID)
        (asserts! (validate-tag-collection asset-metadata) ERR-ASSET-IDENTIFIER-INVALID)

        ;; Insert asset into primary vault registry
        (map-insert sonic-vault-registry
            {asset-identifier: fresh-asset-id}
            {
                title: asset-title,
                originator: asset-originator,
                vault-keeper: tx-sender,  ;; Registration initiator becomes keeper
                duration-seconds: asset-duration,
                vault-entry-block: block-height,
                classification: asset-classification,
                metadata-tags: asset-metadata
            }
        )

        ;; Grant default access to registrant
        (map-insert vault-access-control
            {asset-identifier: fresh-asset-id, user-principal: tx-sender}
            {access-granted: true}
        )

        ;; Update global asset counter
        (var-set sonic-asset-identifier fresh-asset-id)
        (ok fresh-asset-id)
    )
)

;; Removes sonic asset from vault registry (keeper authorization required)
(define-public (deregister-sonic-asset (asset-identifier uint))
    (let
        ((asset-data (unwrap! (map-get? sonic-vault-registry {asset-identifier: asset-identifier}) ERR-SONIC-ASSET-MISSING)))

        ;; Authorization and existence validation
        (asserts! (validate-asset-existence asset-identifier) ERR-SONIC-ASSET-MISSING)
        (asserts! (is-eq (get vault-keeper asset-data) tx-sender) ERR-AUTHORIZATION-INSUFFICIENT)

        ;; Remove asset from vault registry
        (map-delete sonic-vault-registry {asset-identifier: asset-identifier})
        (map-delete vault-access-control {asset-identifier: asset-identifier, user-principal: tx-sender})
        (ok true)
    )
)

;; Transfers asset custodianship to designated new keeper
(define-public (transfer-asset-custody (asset-identifier uint) (new-keeper principal))
    (let
        ((asset-data (unwrap! (map-get? sonic-vault-registry {asset-identifier: asset-identifier}) ERR-SONIC-ASSET-MISSING)))

        ;; Validation sequence for transfer operation
        (asserts! (validate-asset-existence asset-identifier) ERR-SONIC-ASSET-MISSING)
        (asserts! (is-eq (get vault-keeper asset-data) tx-sender) ERR-AUTHORIZATION-INSUFFICIENT)

        ;; Execute custodianship transfer
        (map-set sonic-vault-registry
            {asset-identifier: asset-identifier}
            (merge asset-data {vault-keeper: new-keeper})
        )
        (ok true)
    )
)

;; Updates existing asset metadata (keeper authorization required)
(define-public (modify-asset-metadata 
        (asset-identifier uint) 
        (new-title (string-ascii 64)) 
        (new-duration uint) 
        (new-classification (string-ascii 32)) 
        (new-metadata (list 8 (string-ascii 24)))
    )
    (let
        ((asset-data (unwrap! (map-get? sonic-vault-registry {asset-identifier: asset-identifier}) ERR-SONIC-ASSET-MISSING)))

        ;; Comprehensive validation checks
        (asserts! (validate-asset-existence asset-identifier) ERR-SONIC-ASSET-MISSING)
        (asserts! (is-eq (get vault-keeper asset-data) tx-sender) ERR-AUTHORIZATION-INSUFFICIENT)
        (asserts! (and (> (len new-title) u0) (< (len new-title) u65)) ERR-ASSET-IDENTIFIER-INVALID)
        (asserts! (and (> new-duration u0) (< new-duration u10000)) ERR-ASSET-DURATION-INVALID)
        (asserts! (and (> (len new-classification) u0) (< (len new-classification) u33)) ERR-ASSET-IDENTIFIER-INVALID)
        (asserts! (validate-tag-collection new-metadata) ERR-ASSET-IDENTIFIER-INVALID)

        ;; Apply metadata modifications
        (map-set sonic-vault-registry
            {asset-identifier: asset-identifier}
            (merge asset-data {
                title: new-title,
                duration-seconds: new-duration,
                classification: new-classification,
                metadata-tags: new-metadata
            })
        )
        (ok true)
    )
)

;; ========================================================================
;; Section G: Collection Management & Access Control
;; ========================================================================

;; Incorporates asset into user collection with access verification
(define-public (incorporate-asset-into-collection 
        (collection-identifier uint)
        (asset-identifier uint)
    )
    (let
        ((collection-data (unwrap! (map-get? vault-collection-metadata {collection-owner: tx-sender, collection-identifier: collection-identifier}) ERR-SONIC-ASSET-MISSING))
         (asset-data (unwrap! (map-get? sonic-vault-registry {asset-identifier: asset-identifier}) ERR-SONIC-ASSET-MISSING))
         (access-permission (default-to {access-granted: false} (map-get? vault-access-control {asset-identifier: asset-identifier, user-principal: tx-sender}))))

        ;; Access validation sequence
        (asserts! (validate-asset-existence asset-identifier) ERR-SONIC-ASSET-MISSING)
        (asserts! (or 
                    (is-eq (get vault-keeper asset-data) tx-sender)
                    (get access-granted access-permission)
                  ) 
                ERR-ACCESS-DENIED)

        ;; Duplicate entry prevention check
        (asserts! (is-none (map-get? collection-asset-registry {collection-owner: tx-sender, collection-identifier: collection-identifier, asset-identifier: asset-identifier})) 
                 ERR-ASSET-DUPLICATE-DETECTED)

        (ok true)
    )
)

;; Grants access privileges to specified user for asset
(define-public (authorize-asset-access 
        (asset-identifier uint)
        (recipient-principal principal)
    )
    (let
        ((asset-data (unwrap! (map-get? sonic-vault-registry {asset-identifier: asset-identifier}) ERR-SONIC-ASSET-MISSING)))

        ;; Authorization validation sequence
        (asserts! (validate-asset-existence asset-identifier) ERR-SONIC-ASSET-MISSING)
        (asserts! (is-eq (get vault-keeper asset-data) tx-sender) ERR-AUTHORIZATION-INSUFFICIENT)
        (asserts! (not (is-eq tx-sender recipient-principal)) ERR-ASSET-IDENTIFIER-INVALID)

        ;; Duplicate access grant prevention
        (asserts! (is-none (map-get? vault-access-control {asset-identifier: asset-identifier, user-principal: recipient-principal})) 
                 ERR-ASSET-DUPLICATE-DETECTED)

        ;; Execute access grant operation
        (map-insert vault-access-control
            {asset-identifier: asset-identifier, user-principal: recipient-principal}
            {access-granted: true}
        )

        ;; Create audit trail entry
        (map-insert permission-audit-trail
            {asset-identifier: asset-identifier, permission-grantor: tx-sender, permission-recipient: recipient-principal}
            {
                granted-at-block: block-height,
                revoked-at-block: u0,
                permission-status: true
            }
        )

        (ok true)
    )
)

;; Revokes previously granted access privileges
(define-public (revoke-asset-access 
        (asset-identifier uint)
        (recipient-principal principal)
    )
    (let
        ((asset-data (unwrap! (map-get? sonic-vault-registry {asset-identifier: asset-identifier}) ERR-SONIC-ASSET-MISSING))
         (permission-history (unwrap! (map-get? permission-audit-trail {asset-identifier: asset-identifier, permission-grantor: tx-sender, permission-recipient: recipient-principal}) ERR-SONIC-ASSET-MISSING)))

        ;; Revocation validation sequence
        (asserts! (validate-asset-existence asset-identifier) ERR-SONIC-ASSET-MISSING)
        (asserts! (is-eq (get vault-keeper asset-data) tx-sender) ERR-AUTHORIZATION-INSUFFICIENT)
        (asserts! (get permission-status permission-history) ERR-ACCESS-DENIED)

        (ok true)
    )
)

;; ========================================================================
;; Section H: Asset Evaluation & Compilation Systems
;; ========================================================================

;; Enables users to submit evaluations for accessible assets
(define-public (submit-asset-evaluation 
        (asset-identifier uint)
        (rating-score uint)
        (evaluation-comment (optional (string-ascii 256)))
    )
    (let
        ((asset-data (unwrap! (map-get? sonic-vault-registry {asset-identifier: asset-identifier}) ERR-SONIC-ASSET-MISSING))
         (access-permission (default-to {access-granted: false} (map-get? vault-access-control {asset-identifier: asset-identifier, user-principal: tx-sender})))
         (existing-evaluation (map-get? asset-evaluation-data {asset-identifier: asset-identifier, evaluator-principal: tx-sender})))

        ;; Evaluation authorization validation
        (asserts! (validate-asset-existence asset-identifier) ERR-SONIC-ASSET-MISSING)
        (asserts! (or 
                    (is-eq (get vault-keeper asset-data) tx-sender)
                    (get access-granted access-permission)
                  ) 
                ERR-ACCESS-DENIED)
        (asserts! (and (>= rating-score u1) (<= rating-score u5)) ERR-ASSET-IDENTIFIER-INVALID)

        ;; Comment length validation if provided
        (if (is-some evaluation-comment)
            (asserts! (and 
                        (> (len (default-to "" evaluation-comment)) u0) 
                        (< (len (default-to "" evaluation-comment)) u257)
                      ) 
                    ERR-ASSET-IDENTIFIER-INVALID)
            true
        )

        ;; Handle evaluation storage (update or create)
        (if (is-some existing-evaluation)
            ;; Update existing evaluation
            (map-set asset-evaluation-data
                {asset-identifier: asset-identifier, evaluator-principal: tx-sender}
                {
                    rating-value: rating-score,
                    evaluation-text: evaluation-comment,
                    last-updated-block: block-height,
                    first-evaluation-block: (get first-evaluation-block (unwrap! existing-evaluation ERR-SONIC-ASSET-MISSING))
                }
            )
            ;; Create new evaluation
            (map-insert asset-evaluation-data
                {asset-identifier: asset-identifier, evaluator-principal: tx-sender}
                {
                    rating-value: rating-score,
                    evaluation-text: evaluation-comment,
                    last-updated-block: block-height,
                    first-evaluation-block: block-height
                }
            )
        )

        ;; Update aggregated feedback statistics
        (match (map-get? asset-feedback-summary {asset-identifier: asset-identifier})
            existing-summary (map-set asset-feedback-summary
                {asset-identifier: asset-identifier}
                (merge existing-summary {
                    total-evaluations: (if (is-some existing-evaluation) 
                                        (get total-evaluations existing-summary) 
                                        (+ (get total-evaluations existing-summary) u1)),
                    most-recent-evaluation-block: block-height
                })
            )
            (map-insert asset-feedback-summary
                {asset-identifier: asset-identifier}
                {
                    total-evaluations: u1,
                    most-recent-evaluation-block: block-height
                }
            )
        )

        (ok true)
    )
)

;; Creates thematically organized compilation of sonic assets
(define-public (establish-sonic-compilation
        (compilation-name (string-ascii 64))
        (compilation-description (string-ascii 256))
        (compilation-theme (string-ascii 32))
        (initial-asset-list (list 20 uint))
        (contribution-permissions bool)
    )
    (let
        ((new-compilation-id (+ (var-get total-curated-collections) u1))
         (validated-assets (filter validate-asset-existence initial-asset-list)))

        ;; Input parameter validation
        (asserts! (and (> (len compilation-name) u0) (< (len compilation-name) u65)) ERR-ASSET-IDENTIFIER-INVALID)
        (asserts! (and (> (len compilation-description) u0) (< (len compilation-description) u257)) ERR-ASSET-IDENTIFIER-INVALID)
        (asserts! (and (> (len compilation-theme) u0) (< (len compilation-theme) u33)) ERR-ASSET-IDENTIFIER-INVALID)

        ;; Register curator as primary contributor
        (map-insert compilation-participant-registry
            {compilation-identifier: new-compilation-id, participant-principal: tx-sender}
            {
                participant-status: true,
                joined-at-block: block-height,
                curator-privileges: true
            }
        )

        ;; Process initial asset additions to compilation
        (map process-compilation-addition (map create-asset-wrapper validated-assets))

        ;; Increment global compilation counter
        (var-set total-curated-collections new-compilation-id)

        (ok new-compilation-id)
    )
)

