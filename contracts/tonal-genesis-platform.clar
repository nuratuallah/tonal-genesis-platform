;; Tonal Genesis Platform
;; Collaborative platform for digital sound asset registration and exchange

(define-constant SONIC-LEDGER-AUTHORITY tx-sender)

(define-constant ERR-CONTENT-BOUNDS-VIOLATION (err u304))
(define-constant ERR-ASSET-REFERENCE-MISSING (err u301))
(define-constant ERR-DUPLICATE-ASSET-DETECTED (err u302))
(define-constant ERR-CONTENT-FORMAT-INVALID (err u303))
(define-constant ERR-ACCESS-LEVEL-INSUFFICIENT (err u305))
(define-constant ERR-AUTHORIZATION-DECLINED (err u306))
(define-constant ERR-RESTRICTED-AUTHORITY-FUNCTION (err u307))
(define-constant ERR-FORBIDDEN-OPERATION-ATTEMPT (err u308))

(define-data-var sound-collection-sequence uint u0)
(define-data-var sonic-asset-sequence uint u0)

;; Primary acoustical content repository
(define-map sonic-asset-repository
    {asset-ref: uint}
    {
        asset-title: (string-ascii 64),
        originator: (string-ascii 32),
        current-owner: principal,
        duration-metric: uint,
        genesis-height: uint,
        content-classification: (string-ascii 32),
        metadata-tags: (list 8 (string-ascii 24))
    }
)

;; User permissions mapping for content access
(define-map permission-ledger
    {asset-ref: uint, user-identity: principal}
    {authorized: bool}
)

;; Individual user content collections tracker
(define-map personal-collection-registry
    {user-identity: principal}
    {current-collection-ref: uint}
)

;; User-created compilation metadata storage
(define-map personal-sound-collections
    {collection-owner: principal, collection-ref: uint}
    {
        collection-name: (string-ascii 64),
        collection-summary: (string-ascii 128),
        birth-timestamp: uint,
        last-modified: uint,
        contained-assets: uint,
        open-access: bool
    }
)

;; Collection membership tracking
(define-map collection-membership
    {collection-owner: principal, collection-ref: uint, asset-ref: uint}
    {
        inclusion-timestamp: uint,
        ordering-position: uint
    }
)

;; Permission grant audit trail
(define-map authorization-chronology
    {asset-ref: uint, permission-grantor: principal, permission-recipient: principal}
    {
        authorization-timestamp: uint,
        termination-timestamp: uint,
        status-active: bool
    }
)

;; User evaluation and commentary system
(define-map content-evaluations
    {asset-ref: uint, evaluator: principal}
    {
        rating-value: uint,
        evaluation-text: (optional (string-ascii 256)),
        revision-timestamp: uint,
        original-timestamp: uint
    }
)

;; Evaluation statistics aggregation
(define-map evaluation-summaries
    {asset-ref: uint}
    {
        total-evaluations: uint,
        most-recent-evaluation: uint
    }
)

;; Curated thematic sound compilations
(define-map thematic-sound-compilations
    {compilation-identifier: uint}
    {
        compilation-label: (string-ascii 64),
        compilation-narrative: (string-ascii 256),
        compilation-architect: principal,
        thematic-focus: (string-ascii 32),
        inception-timestamp: uint,
        last-revision: uint,
        compilation-size: uint,
        accepts-additions: bool
    }
)

;; Compilation participation registry
(define-map compilation-participation
    {compilation-identifier: uint, user-identity: principal}
    {
        participant-status: bool,
        participation-timestamp: uint,
        architect-privileges: bool
    }
)

;; Compilation content mapping
(define-map compilation-inventory
    {compilation-identifier: uint, asset-ref: uint}
    {
        contributor: principal,
        contribution-timestamp: uint
    }
)

;; Metadata validation for descriptive tags
(define-private (validate-tag-format (tag (string-ascii 24)))
    (and 
        (> (len tag) u0)
        (< (len tag) u25)
    )
)

;; Collection validation for tag arrays
(define-private (validate-tag-array (tag-collection (list 8 (string-ascii 24))))
    (and
        (> (len tag-collection) u0)
        (<= (len tag-collection) u8)
        (is-eq (len (filter validate-tag-format tag-collection)) (len tag-collection))
    )
)

;; Asset existence verification helper
(define-private (verify-asset-presence (asset-ref uint))
    (is-some (map-get? sonic-asset-repository {asset-ref: asset-ref}))
)

;; Ownership verification utility
(define-private (confirm-asset-ownership (asset-ref uint) (user-identity principal))
    (match (map-get? sonic-asset-repository {asset-ref: asset-ref})
        asset-record (is-eq (get current-owner asset-record) user-identity)
        false
    )
)

;; Duration extraction helper function
(define-private (extract-asset-duration (asset-ref uint))
    (default-to u0 
        (get duration-metric 
            (map-get? sonic-asset-repository {asset-ref: asset-ref})
        )
    )
)

;; User collection sequence retrieval
(define-private (fetch-collection-sequence (user-identity principal))
    (get current-collection-ref (default-to {current-collection-ref: u0} 
        (map-get? personal-collection-registry {user-identity: user-identity})))
)

;; Asset reference wrapper for map operations
(define-private (create-asset-wrapper (asset-ref uint))
    {asset-ref: asset-ref}
)

;; Compilation addition helper function
(define-private (append-to-compilation (asset-data {asset-ref: uint}))
    (let
        ((target-asset (get asset-ref asset-data)))
        (and 
            (verify-asset-presence target-asset)
            (map-insert compilation-inventory
                {compilation-identifier: (var-get sound-collection-sequence), asset-ref: target-asset}
                {
                    contributor: tx-sender,
                    contribution-timestamp: block-height
                }
            )
        )
    )
)

;; Main asset registration function with comprehensive validation
(define-public (establish-sonic-asset 
        (asset-title (string-ascii 64))
        (originator (string-ascii 32))
        (duration-metric uint)
        (content-classification (string-ascii 32))
        (metadata-tags (list 8 (string-ascii 24)))
    )
    (let
        ((fresh-asset-id (+ (var-get sonic-asset-sequence) u1)))

        (asserts! (and (> (len asset-title) u0) (< (len asset-title) u65)) ERR-CONTENT-FORMAT-INVALID)
        (asserts! (and (> (len originator) u0) (< (len originator) u33)) ERR-CONTENT-FORMAT-INVALID)
        (asserts! (and (> duration-metric u0) (< duration-metric u10000)) ERR-CONTENT-BOUNDS-VIOLATION)
        (asserts! (and (> (len content-classification) u0) (< (len content-classification) u33)) ERR-CONTENT-FORMAT-INVALID)
        (asserts! (validate-tag-array metadata-tags) ERR-CONTENT-FORMAT-INVALID)

        (map-insert sonic-asset-repository
            {asset-ref: fresh-asset-id}
            {
                asset-title: asset-title,
                originator: originator,
                current-owner: tx-sender,
                duration-metric: duration-metric,
                genesis-height: block-height,
                content-classification: content-classification,
                metadata-tags: metadata-tags
            }
        )

        (map-insert permission-ledger
            {asset-ref: fresh-asset-id, user-identity: tx-sender}
            {authorized: true}
        )

        (var-set sonic-asset-sequence fresh-asset-id)
        (ok fresh-asset-id)
    )
)

;; Asset removal with ownership verification
(define-public (eliminate-sonic-asset (asset-ref uint))
    (let
        ((asset-record (unwrap! (map-get? sonic-asset-repository {asset-ref: asset-ref}) ERR-ASSET-REFERENCE-MISSING)))

        (asserts! (verify-asset-presence asset-ref) ERR-ASSET-REFERENCE-MISSING)
        (asserts! (is-eq (get current-owner asset-record) tx-sender) ERR-ACCESS-LEVEL-INSUFFICIENT)

        (map-delete sonic-asset-repository {asset-ref: asset-ref})
        (map-delete permission-ledger {asset-ref: asset-ref, user-identity: tx-sender})
        (ok true)
    )
)

;; Ownership transfer mechanism with validation
(define-public (migrate-asset-ownership (asset-ref uint) (recipient principal))
    (let
        ((asset-record (unwrap! (map-get? sonic-asset-repository {asset-ref: asset-ref}) ERR-ASSET-REFERENCE-MISSING)))

        (asserts! (verify-asset-presence asset-ref) ERR-ASSET-REFERENCE-MISSING)
        (asserts! (is-eq (get current-owner asset-record) tx-sender) ERR-ACCESS-LEVEL-INSUFFICIENT)

        (map-set sonic-asset-repository
            {asset-ref: asset-ref}
            (merge asset-record {current-owner: recipient})
        )
        (ok true)
    )
)

;; Comprehensive metadata modification function
(define-public (revise-asset-metadata 
        (asset-ref uint) 
        (revised-title (string-ascii 64)) 
        (revised-duration uint) 
        (revised-classification (string-ascii 32)) 
        (revised-tags (list 8 (string-ascii 24)))
    )
    (let
        ((asset-record (unwrap! (map-get? sonic-asset-repository {asset-ref: asset-ref}) ERR-ASSET-REFERENCE-MISSING)))

        (asserts! (verify-asset-presence asset-ref) ERR-ASSET-REFERENCE-MISSING)
        (asserts! (is-eq (get current-owner asset-record) tx-sender) ERR-ACCESS-LEVEL-INSUFFICIENT)
        (asserts! (and (> (len revised-title) u0) (< (len revised-title) u65)) ERR-CONTENT-FORMAT-INVALID)
        (asserts! (and (> revised-duration u0) (< revised-duration u10000)) ERR-CONTENT-BOUNDS-VIOLATION)
        (asserts! (and (> (len revised-classification) u0) (< (len revised-classification) u33)) ERR-CONTENT-FORMAT-INVALID)
        (asserts! (validate-tag-array revised-tags) ERR-CONTENT-FORMAT-INVALID)

        (map-set sonic-asset-repository
            {asset-ref: asset-ref}
            (merge asset-record {
                asset-title: revised-title,
                duration-metric: revised-duration,
                content-classification: revised-classification,
                metadata-tags: revised-tags
            })
        )
        (ok true)
    )
)

;; Collection asset inclusion with permission verification
(define-public (incorporate-collection-asset 
        (collection-ref uint)
        (asset-ref uint)
    )
    (let
        ((collection-record (unwrap! (map-get? personal-sound-collections {collection-owner: tx-sender, collection-ref: collection-ref}) ERR-ASSET-REFERENCE-MISSING))
         (asset-record (unwrap! (map-get? sonic-asset-repository {asset-ref: asset-ref}) ERR-ASSET-REFERENCE-MISSING))
         (access-status (default-to {authorized: false} (map-get? permission-ledger {asset-ref: asset-ref, user-identity: tx-sender}))))

        (asserts! (verify-asset-presence asset-ref) ERR-ASSET-REFERENCE-MISSING)
        (asserts! (or 
                    (is-eq (get current-owner asset-record) tx-sender)
                    (get authorized access-status)
                  ) 
                ERR-AUTHORIZATION-DECLINED)

        (asserts! (is-none (map-get? collection-membership {collection-owner: tx-sender, collection-ref: collection-ref, asset-ref: asset-ref})) 
                 ERR-DUPLICATE-ASSET-DETECTED)

        (ok true)
    )
)

;; Permission granting with comprehensive validation
(define-public (bestow-asset-access 
        (asset-ref uint)
        (beneficiary principal)
    )
    (let
        ((asset-record (unwrap! (map-get? sonic-asset-repository {asset-ref: asset-ref}) ERR-ASSET-REFERENCE-MISSING)))

        (asserts! (verify-asset-presence asset-ref) ERR-ASSET-REFERENCE-MISSING)
        (asserts! (is-eq (get current-owner asset-record) tx-sender) ERR-ACCESS-LEVEL-INSUFFICIENT)
        (asserts! (not (is-eq tx-sender beneficiary)) ERR-CONTENT-FORMAT-INVALID)

        (asserts! (is-none (map-get? permission-ledger {asset-ref: asset-ref, user-identity: beneficiary})) 
                 ERR-DUPLICATE-ASSET-DETECTED)

        (map-insert permission-ledger
            {asset-ref: asset-ref, user-identity: beneficiary}
            {authorized: true}
        )

        (map-insert authorization-chronology
            {asset-ref: asset-ref, permission-grantor: tx-sender, permission-recipient: beneficiary}
            {
                authorization-timestamp: block-height,
                termination-timestamp: u0,
                status-active: true
            }
        )

        (ok true)
    )
)

;; Permission revocation mechanism
(define-public (withdraw-asset-access 
        (asset-ref uint)
        (target-user principal)
    )
    (let
        ((asset-record (unwrap! (map-get? sonic-asset-repository {asset-ref: asset-ref}) ERR-ASSET-REFERENCE-MISSING))
         (authorization-record (unwrap! (map-get? authorization-chronology {asset-ref: asset-ref, permission-grantor: tx-sender, permission-recipient: target-user}) ERR-ASSET-REFERENCE-MISSING)))

        (asserts! (verify-asset-presence asset-ref) ERR-ASSET-REFERENCE-MISSING)
        (asserts! (is-eq (get current-owner asset-record) tx-sender) ERR-ACCESS-LEVEL-INSUFFICIENT)
        (asserts! (get status-active authorization-record) ERR-AUTHORIZATION-DECLINED)

        (ok true)
    )
)

;; User evaluation submission with validation
(define-public (contribute-asset-evaluation 
        (asset-ref uint)
        (rating-value uint)
        (evaluation-text (optional (string-ascii 256)))
    )
    (let
        ((asset-record (unwrap! (map-get? sonic-asset-repository {asset-ref: asset-ref}) ERR-ASSET-REFERENCE-MISSING))
         (access-status (default-to {authorized: false} (map-get? permission-ledger {asset-ref: asset-ref, user-identity: tx-sender})))
         (previous-evaluation (map-get? content-evaluations {asset-ref: asset-ref, evaluator: tx-sender})))

        (asserts! (verify-asset-presence asset-ref) ERR-ASSET-REFERENCE-MISSING)
        (asserts! (or 
                    (is-eq (get current-owner asset-record) tx-sender)
                    (get authorized access-status)
                  ) 
                ERR-AUTHORIZATION-DECLINED)
        (asserts! (and (>= rating-value u1) (<= rating-value u5)) ERR-CONTENT-FORMAT-INVALID)

        (if (is-some evaluation-text)
            (asserts! (and 
                        (> (len (default-to "" evaluation-text)) u0) 
                        (< (len (default-to "" evaluation-text)) u257)
                      ) 
                    ERR-CONTENT-FORMAT-INVALID)
            true
        )

        (if (is-some previous-evaluation)
            (map-set content-evaluations
                {asset-ref: asset-ref, evaluator: tx-sender}
                {
                    rating-value: rating-value,
                    evaluation-text: evaluation-text,
                    revision-timestamp: block-height,
                    original-timestamp: (get original-timestamp (unwrap! previous-evaluation ERR-ASSET-REFERENCE-MISSING))
                }
            )
            (map-insert content-evaluations
                {asset-ref: asset-ref, evaluator: tx-sender}
                {
                    rating-value: rating-value,
                    evaluation-text: evaluation-text,
                    revision-timestamp: block-height,
                    original-timestamp: block-height
                }
            )
        )

        (match (map-get? evaluation-summaries {asset-ref: asset-ref})
            current-stats (map-set evaluation-summaries
                {asset-ref: asset-ref}
                (merge current-stats {
                    total-evaluations: (if (is-some previous-evaluation) 
                                      (get total-evaluations current-stats) 
                                      (+ (get total-evaluations current-stats) u1)),
                    most-recent-evaluation: block-height
                })
            )
            (map-insert evaluation-summaries
                {asset-ref: asset-ref}
                {
                    total-evaluations: u1,
                    most-recent-evaluation: block-height
                }
            )
        )

        (ok true)
    )
)

;; Thematic compilation creation with validation
(define-public (construct-thematic-compilation
        (compilation-label (string-ascii 64))
        (compilation-narrative (string-ascii 256))
        (thematic-focus (string-ascii 32))
        (seed-assets (list 20 uint))
        (accepts-additions bool)
    )
    (let
        ((fresh-compilation-id (+ (var-get sound-collection-sequence) u1))
         (verified-assets (filter verify-asset-presence seed-assets)))

        (asserts! (and (> (len compilation-label) u0) (< (len compilation-label) u65)) ERR-CONTENT-FORMAT-INVALID)
        (asserts! (and (> (len compilation-narrative) u0) (< (len compilation-narrative) u257)) ERR-CONTENT-FORMAT-INVALID)
        (asserts! (and (> (len thematic-focus) u0) (< (len thematic-focus) u33)) ERR-CONTENT-FORMAT-INVALID)

        (map-insert compilation-participation
            {compilation-identifier: fresh-compilation-id, user-identity: tx-sender}
            {
                participant-status: true,
                participation-timestamp: block-height,
                architect-privileges: true
            }
        )

        (map append-to-compilation (map create-asset-wrapper verified-assets))

        (var-set sound-collection-sequence fresh-compilation-id)

        (ok fresh-compilation-id)
    )
)

