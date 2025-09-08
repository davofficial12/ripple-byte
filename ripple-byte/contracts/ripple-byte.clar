;; Carbon Footprint Tracking NFT Smart Contract
;; Blockchain solution for carbon footprint tracking across supply chains

;; Error constants
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_NOT_FOUND (err u101))
(define-constant ERR_INVALID_INPUT (err u102))
(define-constant ERR_ALREADY_EXISTS (err u103))
(define-constant ERR_CARBON_SCORE_TOO_LOW (err u104))

;; Contract owner
(define-constant CONTRACT_OWNER tx-sender)
(define-data-var platform-fee uint u250) ;; 2.5% in basis points

;; Core data structures
(define-map carbon-nfts
    { token-id: uint }
    {
        manufacturer: principal,
        product-name: (string-ascii 100),
        creation-timestamp: uint,
        emission-type: (string-ascii 20),
        metadata-uri: (string-ascii 200),
        verified: bool,
        active: bool
    }
)

(define-map supplier-shares
    { token-id: uint, supplier: principal }
    {
        percentage: uint, ;; basis points (10000 = 100%)
        tier: (string-ascii 50),
        last-update: uint
    }
)

(define-map carbon-scores
    { manufacturer: principal }
    {
        score: uint, ;; 0-1000 scale
        violations: uint,
        last-updated: uint
    }
)

(define-map offset-pools
    { token-id: uint }
    {
        total-emissions: uint,
        pending-credits: uint,
        last-distribution: uint
    }
)

;; Data variables
(define-data-var next-token-id uint u1)
(define-data-var min-carbon-score uint u100)
(define-data-var oracle-address (optional principal) none)

;; Helper functions
(define-private (init-carbon-score (manufacturer principal))
    (map-set carbon-scores
        { manufacturer: manufacturer }
        { score: u500, violations: u0, last-updated: block-height }
    )
)

(define-private (validate-percentage (percentage uint))
    (and (> percentage u0) (<= percentage u10000))
)

;; Admin functions
(define-public (set-platform-fee (new-fee uint))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
        (asserts! (<= new-fee u1000) ERR_INVALID_INPUT)
        (var-set platform-fee new-fee)
        (ok true)
    )
)

(define-public (set-oracle-address (oracle principal))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
        (var-set oracle-address (some oracle))
        (ok true)
    )
)

(define-public (verify-carbon-nft (token-id uint) (verified bool))
    (begin
        (asserts! (or (is-eq tx-sender CONTRACT_OWNER) (is-eq (some tx-sender) (var-get oracle-address))) ERR_NOT_AUTHORIZED)
        (match (map-get? carbon-nfts { token-id: token-id })
            nft-data (begin
                (map-set carbon-nfts
                    { token-id: token-id }
                    (merge nft-data { verified: verified })
                )
                (ok true)
            )
            ERR_NOT_FOUND
        )
    )
)

;; Core NFT functions
(define-public (mint-carbon-nft 
    (product-name (string-ascii 100))
    (emission-type (string-ascii 20))
    (metadata-uri (string-ascii 200))
)
    (let ((token-id (var-get next-token-id)))
        (asserts! (> (len product-name) u0) ERR_INVALID_INPUT)
        (asserts! (>= (get-carbon-score tx-sender) (var-get min-carbon-score)) ERR_CARBON_SCORE_TOO_LOW)
        
        ;; Initialize carbon score if not exists
        (if (is-none (map-get? carbon-scores { manufacturer: tx-sender }))
            (init-carbon-score tx-sender)
            true
        )
        
        ;; Mint the NFT
        (map-set carbon-nfts
            { token-id: token-id }
            {
                manufacturer: tx-sender,
                product-name: product-name,
                creation-timestamp: block-height,
                emission-type: emission-type,
                metadata-uri: metadata-uri,
                verified: false,
                active: true
            }
        )
        
        ;; Initialize offset pool
        (map-set offset-pools
            { token-id: token-id }
            {
                total-emissions: u0,
                pending-credits: u0,
                last-distribution: block-height
            }
        )
        
        (var-set next-token-id (+ token-id u1))
        (ok token-id)
    )
)

(define-public (add-supplier-share 
    (token-id uint) 
    (supplier principal) 
    (percentage uint) 
    (tier (string-ascii 50))
)
    (let ((nft-data (unwrap! (map-get? carbon-nfts { token-id: token-id }) ERR_NOT_FOUND)))
        (asserts! (is-eq tx-sender (get manufacturer nft-data)) ERR_NOT_AUTHORIZED)
        (asserts! (validate-percentage percentage) ERR_INVALID_INPUT)
        (asserts! (is-none (map-get? supplier-shares { token-id: token-id, supplier: supplier })) ERR_ALREADY_EXISTS)
        
        (map-set supplier-shares
            { token-id: token-id, supplier: supplier }
            {
                percentage: percentage,
                tier: tier,
                last-update: block-height
            }
        )
        
        (ok true)
    )
)

;; Carbon credit functions
(define-public (distribute-carbon-credits (token-id uint) (total-amount uint))
    (let (
        (pool-data (unwrap! (map-get? offset-pools { token-id: token-id }) ERR_NOT_FOUND))
        (platform-cut (/ (* total-amount (var-get platform-fee)) u10000))
        (distributable-amount (- total-amount platform-cut))
    )
        (asserts! (is-some (map-get? carbon-nfts { token-id: token-id })) ERR_NOT_FOUND)
        (asserts! (> total-amount u0) ERR_INVALID_INPUT)
        
        (map-set offset-pools
            { token-id: token-id }
            (merge pool-data {
                total-emissions: (+ (get total-emissions pool-data) total-amount),
                pending-credits: (+ (get pending-credits pool-data) distributable-amount),
                last-distribution: block-height
            })
        )
        
        (ok { distributed: distributable-amount, platform-fee: platform-cut })
    )
)

(define-public (claim-carbon-share (token-id uint))
    (let (
        (supplier-data (unwrap! (map-get? supplier-shares { token-id: token-id, supplier: tx-sender }) ERR_NOT_FOUND))
        (pool-data (unwrap! (map-get? offset-pools { token-id: token-id }) ERR_NOT_FOUND))
        (supplier-share (/ (* (get pending-credits pool-data) (get percentage supplier-data)) u10000))
    )
        (asserts! (> supplier-share u0) ERR_INVALID_INPUT)
        
        (map-set supplier-shares
            { token-id: token-id, supplier: tx-sender }
            (merge supplier-data { last-update: block-height })
        )
        
        (map-set offset-pools
            { token-id: token-id }
            (merge pool-data {
                pending-credits: (- (get pending-credits pool-data) supplier-share)
            })
        )
        
        (ok supplier-share)
    )
)

;; Read-only functions
(define-read-only (get-carbon-nft (token-id uint))
    (map-get? carbon-nfts { token-id: token-id })
)

(define-read-only (get-supplier-share (token-id uint) (supplier principal))
    (map-get? supplier-shares { token-id: token-id, supplier: supplier })
)

(define-read-only (get-carbon-score (manufacturer principal))
    (default-to u0 
        (get score (map-get? carbon-scores { manufacturer: manufacturer }))
    )
)

(define-read-only (get-offset-pool (token-id uint))
    (map-get? offset-pools { token-id: token-id })
)

(define-read-only (get-platform-fee)
    (var-get platform-fee)
)

(define-read-only (get-next-token-id)
    (var-get next-token-id)
)

;; Emergency function
(define-public (pause-nft (token-id uint))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
        (match (map-get? carbon-nfts { token-id: token-id })
            nft-data (begin
                (map-set carbon-nfts
                    { token-id: token-id }
                    (merge nft-data { active: false })
                )
                (ok true)
            )
            ERR_NOT_FOUND
        )
    )
)