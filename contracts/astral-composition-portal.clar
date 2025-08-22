;; Astral-Composition-Portal

;; ------------------------------------------------------------
;; Runtime Error Constants and System Boundaries
;; ------------------------------------------------------------
(define-constant QUANTUM-OVERSEER tx-sender)
(define-constant ERR-COMPOSITION-ABSENT (err u301))
(define-constant ERR-COMPOSITION-EXISTS (err u302))
(define-constant ERR-INVALID-DESCRIPTOR (err u303))
(define-constant ERR-PARAMETER-OVERFLOW (err u304))
(define-constant ERR-AUTHORIZATION-FAILED (err u305))
(define-constant ERR-PERMISSION-DENIED (err u306))
(define-constant ERR-SUPERVISOR-REQUIRED (err u307))
(define-constant ERR-OPERATION-FORBIDDEN (err u308))

;; ------------------------------------------------------------
;; State Management Variables
;; ------------------------------------------------------------
(define-data-var compilation-sequence-id uint u0)    
(define-data-var composition-registry-id uint u0)   

;; ------------------------------------------------------------
;; Core Mapping Structures for Composition Management
;; ------------------------------------------------------------

;; Primary composition storage with comprehensive metadata
(define-map composition-manifest
    {composition-key: uint}  
    {
        designation: (string-ascii 64),         
        originator: (string-ascii 32),          
        custodian: principal,                   
        temporal-span: uint,                    
        inception-height: uint,                 
        category-type: (string-ascii 32),       
        descriptor-labels: (list 8 (string-ascii 24))    
    }
)

;; Permission management for composition access control
(define-map access-authorization
    {composition-key: uint, authorized-entity: principal}  
    {authorization-status: bool}  
)

;; Compilation registry for curated composition groups
(define-map compilation-manifest
    {compilation-key: uint}  
    {
        compilation-title: (string-ascii 64),            
        compilation-summary: (string-ascii 256),       
        compilation-overseer: principal,                 
        thematic-focus: (string-ascii 32),           
        genesis-height: uint,              
        modification-height: uint,                
        included-count: uint,                  
        open-participation: bool            
    }
)

;; Compilation membership tracking
(define-map compilation-membership
    {compilation-key: uint, member-entity: principal}  
    {
        membership-active: bool,      
        enrollment-height: uint,      
        overseer-status: bool          
    }
)

;; Composition inclusion within compilations
(define-map compilation-contents
    {compilation-key: uint, composition-key: uint}  
    {
        contributor-entity: principal,   
        inclusion-height: uint        
    }
)

;; Individual curation systems
(define-map personal-curation
    {curator: principal, curation-id: uint}  
    {
        curation-name: (string-ascii 64),           
        curation-notes: (string-ascii 128),    
        establishment-height: uint,               
        revision-height: uint,               
        contained-items: uint,                  
        visibility-flag: bool             
    }
)

;; Curation content mapping
(define-map curation-contents
    {curator: principal, curation-id: uint, composition-key: uint}  
    {
        insertion-height: uint,  
        sequence-position: uint          
    }
)

;; Curator identification counters
(define-map curator-tracking
    {curator: principal}  
    {upcoming-curation-id: uint}  
)

;; Authorization grant history tracking
(define-map authorization-chronicle
    {composition-key: uint, granting-entity: principal, receiving-entity: principal}  
    {
        authorization-height: uint,    
        termination-height: uint,    
        current-status: bool          
    }
)

;; Composition evaluation system
(define-map composition-evaluations
    {composition-key: uint, evaluator: principal}  
    {
        evaluation-score: uint,                         
        evaluation-commentary: (optional (string-ascii 256)), 
        recent-update: uint,                   
        initial-evaluation: uint                  
    }
)

;; Evaluation analytics aggregation
(define-map evaluation-analytics
    {composition-key: uint}  
    {
        evaluation-tally: uint,       
        latest-evaluation: uint       
    }
)

;; ------------------------------------------------------------
;; Private Utility Functions for Internal Operations
;; ------------------------------------------------------------

;; Validates composition presence in registry
(define-private (composition-present (composition-key uint))
    (is-some (map-get? composition-manifest {composition-key: composition-key}))
)

;; Extracts temporal span value for composition
(define-private (fetch-composition-span (composition-key uint))
    (default-to u0 
        (get temporal-span 
            (map-get? composition-manifest {composition-key: composition-key})
        )
    )
)

;; Validates individual descriptor label format
(define-private (validate-descriptor-label (label (string-ascii 24)))
    (and 
        (> (len label) u0)
        (< (len label) u25)
    )
)

;; Validates complete descriptor label collection
(define-private (validate-descriptor-collection (labels (list 8 (string-ascii 24))))
    (and
        (> (len labels) u0)
        (<= (len labels) u8)
        (is-eq (len (filter validate-descriptor-label labels)) (len labels))
    )
)

;; Confirms custodial authority for specific composition
(define-private (confirm-custodial-rights (composition-key uint) (alleged-custodian principal))
    (match (map-get? composition-manifest {composition-key: composition-key})
        composition-record (is-eq (get custodian composition-record) alleged-custodian)
        false
    )
)

;; Determines next available curation identifier
(define-private (determine-next-curation-id (curator principal))
    (get upcoming-curation-id (default-to {upcoming-curation-id: u0} 
        (map-get? curator-tracking {curator: curator})))
)

;; ------------------------------------------------------------
;; Public Interface Functions for External Interactions
;; ------------------------------------------------------------

;; Submits evaluation for specific composition
(define-public (submit-composition-evaluation 
        (composition-key uint)
        (evaluation-score uint)
        (evaluation-commentary (optional (string-ascii 256)))
    )
    (let
        ((composition-record (unwrap! (map-get? composition-manifest {composition-key: composition-key}) ERR-COMPOSITION-ABSENT))
         (authorization-record (default-to {authorization-status: false} (map-get? access-authorization {composition-key: composition-key, authorized-entity: tx-sender})))
         (prior-evaluation (map-get? composition-evaluations {composition-key: composition-key, evaluator: tx-sender})))

        ;; Comprehensive validation checks
        (asserts! (composition-present composition-key) ERR-COMPOSITION-ABSENT)
        (asserts! (or 
                    (is-eq (get custodian composition-record) tx-sender)
                    (get authorization-status authorization-record)
                  ) 
                ERR-PERMISSION-DENIED)
        (asserts! (and (>= evaluation-score u1) (<= evaluation-score u5)) ERR-INVALID-DESCRIPTOR)

        ;; Commentary length validation when provided
        (if (is-some evaluation-commentary)
            (asserts! (and 
                        (> (len (default-to "" evaluation-commentary)) u0) 
                        (< (len (default-to "" evaluation-commentary)) u257)
                      ) 
                    ERR-INVALID-DESCRIPTOR)
            true
        )

        ;; Process evaluation record update or creation
        (if (is-some prior-evaluation)
            ;; Modify existing evaluation record
            (map-set composition-evaluations
                {composition-key: composition-key, evaluator: tx-sender}
                {
                    evaluation-score: evaluation-score,
                    evaluation-commentary: evaluation-commentary,
                    recent-update: block-height,
                    initial-evaluation: (get initial-evaluation (unwrap! prior-evaluation ERR-COMPOSITION-ABSENT))
                }
            )
            ;; Establish new evaluation record
            (map-insert composition-evaluations
                {composition-key: composition-key, evaluator: tx-sender}
                {
                    evaluation-score: evaluation-score,
                    evaluation-commentary: evaluation-commentary,
                    recent-update: block-height,
                    initial-evaluation: block-height
                }
            )
        )

        ;; Update comprehensive analytics
        (match (map-get? evaluation-analytics {composition-key: composition-key})
            current-analytics (map-set evaluation-analytics
                {composition-key: composition-key}
                (merge current-analytics {
                    evaluation-tally: (if (is-some prior-evaluation) 
                                  (get evaluation-tally current-analytics) 
                                  (+ (get evaluation-tally current-analytics) u1)),
                    latest-evaluation: block-height
                })
            )
            (map-insert evaluation-analytics
                {composition-key: composition-key}
                {
                    evaluation-tally: u1,
                    latest-evaluation: block-height
                }
            )
        )

        (ok true)
    )
)

;; Establishes new composition entry in registry
(define-public (establish-composition-record 
        (designation (string-ascii 64))
        (originator (string-ascii 32))
        (temporal-span uint)
        (category-type (string-ascii 32))
        (descriptor-labels (list 8 (string-ascii 24)))
    )
    (let
        ((fresh-composition-key (+ (var-get composition-registry-id) u1)))

        ;; Comprehensive input validation procedures
        (asserts! (and (> (len designation) u0) (< (len designation) u65)) ERR-INVALID-DESCRIPTOR)
        (asserts! (and (> (len originator) u0) (< (len originator) u33)) ERR-INVALID-DESCRIPTOR)
        (asserts! (and (> temporal-span u0) (< temporal-span u10000)) ERR-PARAMETER-OVERFLOW)
        (asserts! (and (> (len category-type) u0) (< (len category-type) u33)) ERR-INVALID-DESCRIPTOR)
        (asserts! (validate-descriptor-collection descriptor-labels) ERR-INVALID-DESCRIPTOR)

        ;; Establish composition registry entry
        (map-insert composition-manifest
            {composition-key: fresh-composition-key}
            {
                designation: designation,
                originator: originator,
                custodian: tx-sender,
                temporal-span: temporal-span,
                inception-height: block-height,
                category-type: category-type,
                descriptor-labels: descriptor-labels
            }
        )

        ;; Initialize custodian authorization
        (map-insert access-authorization
            {composition-key: fresh-composition-key, authorized-entity: tx-sender}
            {authorization-status: true}
        )

        ;; Advance global tracking counter
        (var-set composition-registry-id fresh-composition-key)
        (ok fresh-composition-key)
    )
)

;; Eliminates composition from system registry
(define-public (eliminate-composition-record (composition-key uint))
    (let
        ((composition-record (unwrap! (map-get? composition-manifest {composition-key: composition-key}) ERR-COMPOSITION-ABSENT)))

        ;; Authority validation procedures
        (asserts! (composition-present composition-key) ERR-COMPOSITION-ABSENT)
        (asserts! (is-eq (get custodian composition-record) tx-sender) ERR-AUTHORIZATION-FAILED)

        ;; Execute composition record removal
        (map-delete composition-manifest {composition-key: composition-key})
        (map-delete access-authorization {composition-key: composition-key, authorized-entity: tx-sender})
        (ok true)
    )
)

;; Transfers custodial responsibility to different principal
(define-public (transfer-custodial-authority (composition-key uint) (incoming-custodian principal))
    (let
        ((composition-record (unwrap! (map-get? composition-manifest {composition-key: composition-key}) ERR-COMPOSITION-ABSENT)))

        ;; Comprehensive authority verification
        (asserts! (composition-present composition-key) ERR-COMPOSITION-ABSENT)
        (asserts! (is-eq (get custodian composition-record) tx-sender) ERR-AUTHORIZATION-FAILED)

        ;; Execute custodial authority transfer
        (map-set composition-manifest
            {composition-key: composition-key}
            (merge composition-record {custodian: incoming-custodian})
        )
        (ok true)
    )
)

;; Modifies composition metadata attributes
(define-public (modify-composition-attributes 
        (composition-key uint) 
        (updated-designation (string-ascii 64)) 
        (updated-temporal-span uint) 
        (updated-category-type (string-ascii 32)) 
        (updated-descriptor-labels (list 8 (string-ascii 24)))
    )
    (let
        ((composition-record (unwrap! (map-get? composition-manifest {composition-key: composition-key}) ERR-COMPOSITION-ABSENT)))

        ;; Authority and input validation procedures
        (asserts! (composition-present composition-key) ERR-COMPOSITION-ABSENT)
        (asserts! (is-eq (get custodian composition-record) tx-sender) ERR-AUTHORIZATION-FAILED)
        (asserts! (and (> (len updated-designation) u0) (< (len updated-designation) u65)) ERR-INVALID-DESCRIPTOR)
        (asserts! (and (> updated-temporal-span u0) (< updated-temporal-span u10000)) ERR-PARAMETER-OVERFLOW)
        (asserts! (and (> (len updated-category-type) u0) (< (len updated-category-type) u33)) ERR-INVALID-DESCRIPTOR)
        (asserts! (validate-descriptor-collection updated-descriptor-labels) ERR-INVALID-DESCRIPTOR)

        ;; Execute metadata modification
        (map-set composition-manifest
            {composition-key: composition-key}
            (merge composition-record {
                designation: updated-designation,
                temporal-span: updated-temporal-span,
                category-type: updated-category-type,
                descriptor-labels: updated-descriptor-labels
            })
        )
        (ok true)
    )
)

;; Incorporates composition into personal curation
(define-public (incorporate-into-personal-curation 
        (curation-id uint)
        (composition-key uint)
    )
    (let
        ((curation-record (unwrap! (map-get? personal-curation {curator: tx-sender, curation-id: curation-id}) ERR-COMPOSITION-ABSENT))
         (composition-record (unwrap! (map-get? composition-manifest {composition-key: composition-key}) ERR-COMPOSITION-ABSENT))
         (authorization-record (default-to {authorization-status: false} (map-get? access-authorization {composition-key: composition-key, authorized-entity: tx-sender}))))

        ;; Comprehensive validation procedures
        (asserts! (composition-present composition-key) ERR-COMPOSITION-ABSENT)
        (asserts! (or 
                    (is-eq (get custodian composition-record) tx-sender)
                    (get authorization-status authorization-record)
                  ) 
                ERR-PERMISSION-DENIED)

        ;; Prevent duplicate incorporation
        (asserts! (is-none (map-get? curation-contents {curator: tx-sender, curation-id: curation-id, composition-key: composition-key})) 
                 ERR-COMPOSITION-EXISTS)

        (ok true)
    )
)

;; Establishes authorization for composition access
(define-public (establish-composition-authorization 
        (composition-key uint)
        (authorized-entity principal)
    )
    (let
        ((composition-record (unwrap! (map-get? composition-manifest {composition-key: composition-key}) ERR-COMPOSITION-ABSENT)))

        ;; Authority and validity checks
        (asserts! (composition-present composition-key) ERR-COMPOSITION-ABSENT)
        (asserts! (is-eq (get custodian composition-record) tx-sender) ERR-AUTHORIZATION-FAILED)
        (asserts! (not (is-eq tx-sender authorized-entity)) ERR-INVALID-DESCRIPTOR)

        ;; Verify authorization absence
        (asserts! (is-none (map-get? access-authorization {composition-key: composition-key, authorized-entity: authorized-entity})) 
                 ERR-COMPOSITION-EXISTS)

        ;; Establish authorization record
        (map-insert access-authorization
            {composition-key: composition-key, authorized-entity: authorized-entity}
            {authorization-status: true}
        )

        ;; Document in historical chronicle
        (map-insert authorization-chronicle
            {composition-key: composition-key, granting-entity: tx-sender, receiving-entity: authorized-entity}
            {
                authorization-height: block-height,
                termination-height: u0,
                current-status: true
            }
        )

        (ok true)
    )
)

;; Terminates previously established authorization
(define-public (terminate-composition-authorization 
        (composition-key uint)
        (authorized-entity principal)
    )
    (let
        ((composition-record (unwrap! (map-get? composition-manifest {composition-key: composition-key}) ERR-COMPOSITION-ABSENT))
         (authorization-record (unwrap! (map-get? authorization-chronicle {composition-key: composition-key, granting-entity: tx-sender, receiving-entity: authorized-entity}) ERR-COMPOSITION-ABSENT)))

        ;; Authority and status verification
        (asserts! (composition-present composition-key) ERR-COMPOSITION-ABSENT)
        (asserts! (is-eq (get custodian composition-record) tx-sender) ERR-AUTHORIZATION-FAILED)
        (asserts! (get current-status authorization-record) ERR-PERMISSION-DENIED)

        (ok true)
    )
)

