;; title: bio-exchange
;; version: 1.0.0
;; summary: Platform for trading synthetic biological components with automated licensing and royalty distribution
;; description: This smart contract manages the synthetic biology marketplace including component catalog, licensing, and biosafety compliance

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_INVALID_DATA (err u101))
(define-constant ERR_COMPONENT_NOT_FOUND (err u102))
(define-constant ERR_INSUFFICIENT_FUNDS (err u103))
(define-constant ERR_ALREADY_EXISTS (err u104))
(define-constant ERR_LICENSE_EXPIRED (err u105))
(define-constant ERR_BIOSAFETY_VIOLATION (err u106))
(define-constant ERR_INVALID_LICENSE (err u107))

;; Component types
(define-constant TYPE_PROMOTER "promoter")
(define-constant TYPE_GENE "gene")
(define-constant TYPE_PLASMID "plasmid")
(define-constant TYPE_PROTEIN "protein")
(define-constant TYPE_CIRCUIT "circuit")

;; Biosafety levels
(define-constant BIOSAFETY_LEVEL_1 u1)
(define-constant BIOSAFETY_LEVEL_2 u2)
(define-constant BIOSAFETY_LEVEL_3 u3)
(define-constant BIOSAFETY_LEVEL_4 u4)

;; License types
(define-constant LICENSE_OPEN "open")
(define-constant LICENSE_COMMERCIAL "commercial")
(define-constant LICENSE_RESEARCH_ONLY "research_only")
(define-constant LICENSE_EXCLUSIVE "exclusive")

;; Platform fees (in basis points)
(define-constant PLATFORM_FEE_BP u300) ;; 3%
(define-constant VERIFICATION_FEE_BP u100) ;; 1%

;; data vars
(define-data-var next-component-id uint u1)
(define-data-var next-license-id uint u1)
(define-data-var total-components uint u0)
(define-data-var total-transactions uint u0)
(define-data-var platform-revenue uint u0)

;; data maps
(define-map bio-components
    uint  ;; component-id
    {
        designer: principal,
        component-type: (string-ascii 50),
        name: (string-ascii 100),
        description: (string-ascii 500),
        sequence-hash: (string-ascii 64),
        biosafety-level: uint,
        function-verified: bool,
        safety-verified: bool,
        created-at: uint,
        updated-at: uint,
        download-count: uint,
        rating: uint,
        active: bool
    }
)

(define-map component-metadata
    uint  ;; component-id
    {
        organism: (string-ascii 100),
        size-bp: uint,
        gc-content: uint,
        expression-system: (string-ascii 100),
        tags: (string-ascii 200),
        documentation-uri: (string-ascii 200),
        test-results-uri: (string-ascii 200)
    }
)

(define-map component-licenses
    uint  ;; license-id
    {
        component-id: uint,
        licensee: principal,
        license-type: (string-ascii 50),
        royalty-rate: uint,
        duration: uint,
        granted-at: uint,
        expires-at: uint,
        active: bool,
        payment-amount: uint
    }
)

(define-map license-terms
    { component-id: uint, license-type: (string-ascii 50) }
    {
        base-price: uint,
        royalty-rate: uint,
        duration: uint,
        commercial-allowed: bool,
        modification-allowed: bool,
        redistribution-allowed: bool
    }
)

(define-map quality-reports
    uint  ;; component-id
    {
        verifier: principal,
        function-score: uint,
        safety-score: uint,
        documentation-score: uint,
        overall-score: uint,
        notes: (string-ascii 300),
        verified-at: uint,
        certificate-uri: (string-ascii 200)
    }
)

(define-map biosafety-compliance
    uint  ;; component-id
    {
        safety-officer: principal,
        risk-assessment-uri: (string-ascii 200),
        containment-requirements: (string-ascii 200),
        handling-procedures: (string-ascii 300),
        approved: bool,
        approved-at: uint,
        expires-at: uint
    }
)

(define-map designer-profiles
    principal
    {
        name: (string-ascii 100),
        organization: (string-ascii 100),
        reputation-score: uint,
        components-created: uint,
        licenses-granted: uint,
        total-royalties: uint,
        verified: bool,
        joined-at: uint
    }
)

(define-map royalty-distributions
    uint  ;; license-id
    {
        total-amount: uint,
        designer-amount: uint,
        platform-fee: uint,
        verification-fee: uint,
        distributed: bool,
        distributed-at: (optional uint)
    }
)

;; Transaction tracking
(define-map component-transactions
    { component-id: uint, transaction-id: uint }
    {
        buyer: principal,
        license-type: (string-ascii 50),
        amount: uint,
        timestamp: uint,
        license-id: uint
    }
)

(define-data-var next-transaction-id uint u1)

;; private functions
(define-private (is-contract-owner)
    (is-eq tx-sender CONTRACT_OWNER)
)

(define-private (calculate-platform-fee (amount uint))
    (/ (* amount PLATFORM_FEE_BP) u10000)
)

(define-private (calculate-verification-fee (amount uint))
    (/ (* amount VERIFICATION_FEE_BP) u10000)
)

(define-private (validate-biosafety-level (level uint))
    (and (>= level BIOSAFETY_LEVEL_1) (<= level BIOSAFETY_LEVEL_4))
)

(define-private (validate-component-data (component-type (string-ascii 50)) (name (string-ascii 100)) 
                                        (description (string-ascii 500)) (biosafety-level uint))
    (and 
        (> (len component-type) u0)
        (> (len name) u0)
        (> (len description) u0)
        (validate-biosafety-level biosafety-level)
    )
)

(define-private (update-designer-stats (designer principal) (component-id uint))
    (let ((profile (default-to 
                    {
                        name: "",
                        organization: "",
                        reputation-score: u0,
                        components-created: u0,
                        licenses-granted: u0,
                        total-royalties: u0,
                        verified: false,
                        joined-at: block-height
                    }
                    (map-get? designer-profiles designer))))
        (map-set designer-profiles designer (merge profile {
            components-created: (+ (get components-created profile) u1)
        }))
        true
    )
)

;; public functions
(define-public (register-designer (name (string-ascii 100)) (organization (string-ascii 100)))
    (let (
        (caller tx-sender)
    )
    (asserts! (is-none (map-get? designer-profiles caller)) ERR_ALREADY_EXISTS)
    (asserts! (> (len name) u0) ERR_INVALID_DATA)
    
    (map-set designer-profiles caller {
        name: name,
        organization: organization,
        reputation-score: u0,
        components-created: u0,
        licenses-granted: u0,
        total-royalties: u0,
        verified: false,
        joined-at: block-height
    })
    
    (ok caller)
    )
)

(define-public (register-component (component-type (string-ascii 50)) (name (string-ascii 100)) 
                                  (description (string-ascii 500)) (sequence-hash (string-ascii 64)) 
                                  (biosafety-level uint))
    (let (
        (caller tx-sender)
        (component-id (var-get next-component-id))
    )
    (asserts! (validate-component-data component-type name description biosafety-level) ERR_INVALID_DATA)
    (asserts! (> (len sequence-hash) u0) ERR_INVALID_DATA)
    (asserts! (is-some (map-get? designer-profiles caller)) ERR_NOT_AUTHORIZED)
    
    (map-set bio-components component-id {
        designer: caller,
        component-type: component-type,
        name: name,
        description: description,
        sequence-hash: sequence-hash,
        biosafety-level: biosafety-level,
        function-verified: false,
        safety-verified: false,
        created-at: block-height,
        updated-at: block-height,
        download-count: u0,
        rating: u0,
        active: true
    })
    
    (update-designer-stats caller component-id)
    (var-set next-component-id (+ component-id u1))
    (var-set total-components (+ (var-get total-components) u1))
    
    (ok component-id)
    )
)

(define-public (add-component-metadata (component-id uint) (organism (string-ascii 100)) (size-bp uint) 
                                      (gc-content uint) (expression-system (string-ascii 100)) 
                                      (tags (string-ascii 200)) (documentation-uri (string-ascii 200)) 
                                      (test-results-uri (string-ascii 200)))
    (let (
        (caller tx-sender)
        (component (unwrap! (map-get? bio-components component-id) ERR_COMPONENT_NOT_FOUND))
    )
    (asserts! (is-eq caller (get designer component)) ERR_NOT_AUTHORIZED)
    
    (map-set component-metadata component-id {
        organism: organism,
        size-bp: size-bp,
        gc-content: gc-content,
        expression-system: expression-system,
        tags: tags,
        documentation-uri: documentation-uri,
        test-results-uri: test-results-uri
    })
    
    (ok component-id)
    )
)

(define-public (set-license-terms (component-id uint) (license-type (string-ascii 50)) (base-price uint) 
                                 (royalty-rate uint) (duration uint) (commercial-allowed bool) 
                                 (modification-allowed bool) (redistribution-allowed bool))
    (let (
        (caller tx-sender)
        (component (unwrap! (map-get? bio-components component-id) ERR_COMPONENT_NOT_FOUND))
    )
    (asserts! (is-eq caller (get designer component)) ERR_NOT_AUTHORIZED)
    (asserts! (<= royalty-rate u5000) ERR_INVALID_DATA) ;; Max 50% royalty
    
    (map-set license-terms { component-id: component-id, license-type: license-type } {
        base-price: base-price,
        royalty-rate: royalty-rate,
        duration: duration,
        commercial-allowed: commercial-allowed,
        modification-allowed: modification-allowed,
        redistribution-allowed: redistribution-allowed
    })
    
    (ok component-id)
    )
)

(define-public (purchase-license (component-id uint) (license-type (string-ascii 50)) (payment-amount uint))
    (let (
        (caller tx-sender)
        (component (unwrap! (map-get? bio-components component-id) ERR_COMPONENT_NOT_FOUND))
        (terms (unwrap! (map-get? license-terms { component-id: component-id, license-type: license-type }) ERR_INVALID_LICENSE))
        (license-id (var-get next-license-id))
        (transaction-id (var-get next-transaction-id))
    )
    (asserts! (get active component) ERR_COMPONENT_NOT_FOUND)
    (asserts! (>= payment-amount (get base-price terms)) ERR_INSUFFICIENT_FUNDS)
    
    ;; Transfer payment
    (try! (stx-transfer? payment-amount caller (as-contract tx-sender)))
    
    ;; Create license
    (map-set component-licenses license-id {
        component-id: component-id,
        licensee: caller,
        license-type: license-type,
        royalty-rate: (get royalty-rate terms),
        duration: (get duration terms),
        granted-at: block-height,
        expires-at: (+ block-height (get duration terms)),
        active: true,
        payment-amount: payment-amount
    })
    
    ;; Record transaction
    (map-set component-transactions { component-id: component-id, transaction-id: transaction-id } {
        buyer: caller,
        license-type: license-type,
        amount: payment-amount,
        timestamp: block-height,
        license-id: license-id
    })
    
    ;; Calculate and set up royalty distribution
    (let (
        (platform-fee (calculate-platform-fee payment-amount))
        (verification-fee (calculate-verification-fee payment-amount))
        (designer-amount (- payment-amount (+ platform-fee verification-fee)))
    )
    
    (map-set royalty-distributions license-id {
        total-amount: payment-amount,
        designer-amount: designer-amount,
        platform-fee: platform-fee,
        verification-fee: verification-fee,
        distributed: false,
        distributed-at: none
    })
    
    ;; Update stats
    (var-set next-license-id (+ license-id u1))
    (var-set next-transaction-id (+ transaction-id u1))
    (var-set total-transactions (+ (var-get total-transactions) u1))
    
    ;; Update component download count
    (map-set bio-components component-id (merge component {
        download-count: (+ (get download-count component) u1)
    }))
    
    (ok license-id)
    )
    )
)

(define-public (distribute-royalty (license-id uint))
    (let (
        (distribution (unwrap! (map-get? royalty-distributions license-id) ERR_INVALID_LICENSE))
        (license (unwrap! (map-get? component-licenses license-id) ERR_INVALID_LICENSE))
        (component (unwrap! (map-get? bio-components (get component-id license)) ERR_COMPONENT_NOT_FOUND))
        (designer (get designer component))
    )
    (asserts! (not (get distributed distribution)) ERR_INVALID_DATA)
    
    ;; Transfer to designer
    (try! (as-contract (stx-transfer? (get designer-amount distribution) tx-sender designer)))
    
    ;; Update platform revenue
    (var-set platform-revenue (+ (var-get platform-revenue) (get platform-fee distribution)))
    
    ;; Mark as distributed
    (map-set royalty-distributions license-id (merge distribution {
        distributed: true,
        distributed-at: (some block-height)
    }))
    
    ;; Update designer stats
    (let ((designer-profile (unwrap! (map-get? designer-profiles designer) ERR_NOT_AUTHORIZED)))
        (map-set designer-profiles designer (merge designer-profile {
            licenses-granted: (+ (get licenses-granted designer-profile) u1),
            total-royalties: (+ (get total-royalties designer-profile) (get designer-amount distribution))
        }))
    )
    
    (ok license-id)
    )
)

(define-public (verify-component-quality (component-id uint) (function-score uint) (safety-score uint) 
                                        (documentation-score uint) (notes (string-ascii 300)) 
                                        (certificate-uri (string-ascii 200)))
    (let (
        (caller tx-sender)
        (component (unwrap! (map-get? bio-components component-id) ERR_COMPONENT_NOT_FOUND))
        (overall-score (/ (+ function-score (+ safety-score documentation-score)) u3))
    )
    ;; For MVP, allow any verifier - in production this would be restricted
    
    (map-set quality-reports component-id {
        verifier: caller,
        function-score: function-score,
        safety-score: safety-score,
        documentation-score: documentation-score,
        overall-score: overall-score,
        notes: notes,
        verified-at: block-height,
        certificate-uri: certificate-uri
    })
    
    ;; Update component verification status
    (map-set bio-components component-id (merge component {
        function-verified: (>= function-score u70),
        updated-at: block-height,
        rating: overall-score
    }))
    
    (ok component-id)
    )
)

(define-public (approve-biosafety (component-id uint) (safety-officer principal) 
                                 (risk-assessment-uri (string-ascii 200)) (containment-requirements (string-ascii 200)) 
                                 (handling-procedures (string-ascii 300)) (duration uint))
    (let (
        (caller tx-sender)
        (component (unwrap! (map-get? bio-components component-id) ERR_COMPONENT_NOT_FOUND))
    )
    (asserts! (is-contract-owner) ERR_NOT_AUTHORIZED) ;; Only contract owner can approve
    
    (map-set biosafety-compliance component-id {
        safety-officer: safety-officer,
        risk-assessment-uri: risk-assessment-uri,
        containment-requirements: containment-requirements,
        handling-procedures: handling-procedures,
        approved: true,
        approved-at: block-height,
        expires-at: (+ block-height duration)
    })
    
    ;; Update component safety verification
    (map-set bio-components component-id (merge component {
        safety-verified: true,
        updated-at: block-height
    }))
    
    (ok component-id)
    )
)

;; read only functions
(define-read-only (get-component-info (component-id uint))
    (map-get? bio-components component-id)
)

(define-read-only (get-component-metadata (component-id uint))
    (map-get? component-metadata component-id)
)

(define-read-only (get-license-info (license-id uint))
    (map-get? component-licenses license-id)
)

(define-read-only (get-license-terms (component-id uint) (license-type (string-ascii 50)))
    (map-get? license-terms { component-id: component-id, license-type: license-type })
)

(define-read-only (get-quality-report (component-id uint))
    (map-get? quality-reports component-id)
)

(define-read-only (get-biosafety-compliance (component-id uint))
    (map-get? biosafety-compliance component-id)
)

(define-read-only (get-designer-profile (designer principal))
    (map-get? designer-profiles designer)
)

(define-read-only (get-royalty-distribution (license-id uint))
    (map-get? royalty-distributions license-id)
)

(define-read-only (get-platform-stats)
    {
        next-component-id: (var-get next-component-id),
        next-license-id: (var-get next-license-id),
        total-components: (var-get total-components),
        total-transactions: (var-get total-transactions),
        platform-revenue: (var-get platform-revenue)
    }
)
