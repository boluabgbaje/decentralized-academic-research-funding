;; Open Science Rewards Contract
;; Reward researchers for open data sharing, distribute funding based on milestones,
;; incentivize reproducible results, track research impact, and promote scientific transparency

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u6000))
(define-constant ERR_RESEARCH_NOT_FOUND (err u6001))
(define-constant ERR_REWARD_CLAIMED (err u6002))
(define-constant ERR_INVALID_AMOUNT (err u6003))
(define-constant ERR_INSUFFICIENT_BALANCE (err u6004))
(define-constant ERR_INVALID_IMPACT_SCORE (err u6005))

(define-constant BASE_REWARD_AMOUNT u1000)
(define-constant OPEN_DATA_BONUS u500)
(define-constant REPRODUCIBILITY_BONUS u750)
(define-constant COLLABORATION_MULTIPLIER u150) ;; 1.5x multiplier
(define-constant CITATION_REWARD_PER_CITE u50)
(define-constant MAX_IMPACT_SCORE u100)
(define-constant MIN_IMPACT_SCORE u1)
(define-constant REWARD_VESTING_PERIOD u4320) ;; ~30 days

;; Data Variables
(define-data-var total-rewards-distributed uint u0)
(define-data-var total-researchers-rewarded uint u0)
(define-data-var reward-pool-balance uint u0)
(define-data-var rewards-system-enabled bool true)
(define-data-var next-research-id uint u1)

;; Data Maps
(define-map research-publications
    { research-id: uint }
    {
        researcher: principal,
        research-title: (string-ascii 128),
        publication-date: uint,
        data-shared: bool,
        methodology-shared: bool,
        results-reproducible: bool,
        collaboration-count: uint,
        citation-count: uint,
        impact-score: uint,
        total-rewards-earned: uint,
        research-category: (string-ascii 32)
    }
)

(define-map researcher-rewards
    principal
    {
        total-earned: uint,
        total-claimed: uint,
        pending-rewards: uint,
        publications-count: uint,
        reputation-score: uint,
        last-reward-date: uint,
        collaboration-bonus-earned: uint
    }
)

(define-map reward-claims
    { research-id: uint, claim-type: (string-ascii 32) }
    {
        researcher: principal,
        reward-amount: uint,
        claim-date: uint,
        verification-required: bool,
        verified-by: principal,
        claim-status: (string-ascii 16)
    }
)

(define-map impact-metrics
    { research-id: uint }
    {
        download-count: uint,
        replication-count: uint,
        peer-validation-score: uint,
        commercial-applications: uint,
        academic-citations: uint,
        social-impact-score: uint
    }
)

(define-map collaboration-records
    { research-id: uint, collaborator: principal }
    {
        contribution-type: (string-ascii 64),
        contribution-percentage: uint,
        reward-share: uint,
        collaboration-date: uint
    }
)

(define-map authorized-validators principal bool)
(define-map reward-multipliers (string-ascii 32) uint)

;; Private Functions
(define-private (is-authorized (user principal))
    (or (is-eq user CONTRACT_OWNER)
        (default-to false (map-get? authorized-validators user)))
)

(define-private (calculate-base-reward (data-shared bool) (reproducible bool) (collaboration-count uint))
    (let (
        (base BASE_REWARD_AMOUNT)
        (data-bonus (if data-shared OPEN_DATA_BONUS u0))
        (repro-bonus (if reproducible REPRODUCIBILITY_BONUS u0))
        (collab-bonus (if (> collaboration-count u1)
                         (/ (* base COLLABORATION_MULTIPLIER) u100)
                         u0))
    )
    (+ base data-bonus repro-bonus collab-bonus))
)

(define-private (calculate-impact-reward (citation-count uint) (impact-score uint))
    (let (
        (citation-reward (* citation-count CITATION_REWARD_PER_CITE))
        (impact-multiplier (/ impact-score u10)) ;; Convert to multiplier
    )
    (+ citation-reward (* citation-reward impact-multiplier)))
)

(define-private (validate-impact-score (score uint))
    (and (>= score MIN_IMPACT_SCORE) (<= score MAX_IMPACT_SCORE))
)

;; Public Functions

;; Register research publication
(define-public (register-research
    (research-title (string-ascii 128))
    (data-shared bool)
    (methodology-shared bool)
    (results-reproducible bool)
    (collaboration-count uint)
    (research-category (string-ascii 32))
)
    (begin
        (asserts! (var-get rewards-system-enabled) ERR_UNAUTHORIZED)
        
        (let (
            (research-id (var-get next-research-id))
        )
        
        (map-set research-publications
            { research-id: research-id }
            {
                researcher: tx-sender,
                research-title: research-title,
                publication-date: block-height,
                data-shared: data-shared,
                methodology-shared: methodology-shared,
                results-reproducible: results-reproducible,
                collaboration-count: collaboration-count,
                citation-count: u0,
                impact-score: u0,
                total-rewards-earned: u0,
                research-category: research-category
            }
        )
        
        (var-set next-research-id (+ research-id u1))
        (ok research-id))
    )
)

;; Claim rewards for research publication
(define-public (claim-publication-reward (research-id uint))
    (begin
        (asserts! (var-get rewards-system-enabled) ERR_UNAUTHORIZED)
        
        (let (
            (research-data (unwrap! (map-get? research-publications { research-id: research-id }) ERR_RESEARCH_NOT_FOUND))
            (reward-amount (calculate-base-reward 
                (get data-shared research-data)
                (get results-reproducible research-data)
                (get collaboration-count research-data)
            ))
        )
        (asserts! (is-eq tx-sender (get researcher research-data)) ERR_UNAUTHORIZED)
        (asserts! (>= (var-get reward-pool-balance) reward-amount) ERR_INSUFFICIENT_BALANCE)
        
        (map-set reward-claims
            { research-id: research-id, claim-type: "publication" }
            {
                researcher: tx-sender,
                reward-amount: reward-amount,
                claim-date: block-height,
                verification-required: false,
                verified-by: tx-sender,
                claim-status: "approved"
            }
        )
        
        (let (
            (current-rewards (default-to 
                { total-earned: u0, total-claimed: u0, pending-rewards: u0, 
                  publications-count: u0, reputation-score: u50, last-reward-date: u0, 
                  collaboration-bonus-earned: u0 }
                (map-get? researcher-rewards tx-sender)))
        )
        (map-set researcher-rewards
            tx-sender
            (merge current-rewards {
                total-earned: (+ (get total-earned current-rewards) reward-amount),
                total-claimed: (+ (get total-claimed current-rewards) reward-amount),
                publications-count: (+ (get publications-count current-rewards) u1),
                last-reward-date: block-height
            })
        ))
        
        (var-set reward-pool-balance (- (var-get reward-pool-balance) reward-amount))
        (var-set total-rewards-distributed (+ (var-get total-rewards-distributed) reward-amount))
        (ok reward-amount))
    )
)

;; Update research impact metrics
(define-public (update-impact-metrics
    (research-id uint)
    (citation-count uint)
    (impact-score uint)
    (download-count uint)
    (replication-count uint)
)
    (begin
        (asserts! (is-authorized tx-sender) ERR_UNAUTHORIZED)
        (asserts! (validate-impact-score impact-score) ERR_INVALID_IMPACT_SCORE)
        
        (let (
            (research-data (unwrap! (map-get? research-publications { research-id: research-id }) ERR_RESEARCH_NOT_FOUND))
        )
        
        (map-set research-publications
            { research-id: research-id }
            (merge research-data {
                citation-count: citation-count,
                impact-score: impact-score
            })
        )
        
        (map-set impact-metrics
            { research-id: research-id }
            {
                download-count: download-count,
                replication-count: replication-count,
                peer-validation-score: impact-score,
                commercial-applications: u0,
                academic-citations: citation-count,
                social-impact-score: impact-score
            }
        )
        
        (ok true))
    )
)

;; Claim impact-based rewards
(define-public (claim-impact-reward (research-id uint))
    (begin
        (asserts! (var-get rewards-system-enabled) ERR_UNAUTHORIZED)
        
        (let (
            (research-data (unwrap! (map-get? research-publications { research-id: research-id }) ERR_RESEARCH_NOT_FOUND))
            (impact-reward (calculate-impact-reward 
                (get citation-count research-data)
                (get impact-score research-data)
            ))
        )
        (asserts! (is-eq tx-sender (get researcher research-data)) ERR_UNAUTHORIZED)
        (asserts! (> impact-reward u0) ERR_INVALID_AMOUNT)
        (asserts! (>= (var-get reward-pool-balance) impact-reward) ERR_INSUFFICIENT_BALANCE)
        
        (map-set reward-claims
            { research-id: research-id, claim-type: "impact" }
            {
                researcher: tx-sender,
                reward-amount: impact-reward,
                claim-date: block-height,
                verification-required: true,
                verified-by: tx-sender,
                claim-status: "approved"
            }
        )
        
        (let (
            (current-rewards (unwrap! (map-get? researcher-rewards tx-sender) ERR_UNAUTHORIZED))
        )
        (map-set researcher-rewards
            tx-sender
            (merge current-rewards {
                total-earned: (+ (get total-earned current-rewards) impact-reward),
                total-claimed: (+ (get total-claimed current-rewards) impact-reward),
                reputation-score: (+ (get reputation-score current-rewards) u5),
                last-reward-date: block-height
            })
        ))
        
        (var-set reward-pool-balance (- (var-get reward-pool-balance) impact-reward))
        (var-set total-rewards-distributed (+ (var-get total-rewards-distributed) impact-reward))
        (ok impact-reward))
    )
)

;; Register collaboration
(define-public (register-collaboration
    (research-id uint)
    (collaborator principal)
    (contribution-type (string-ascii 64))
    (contribution-percentage uint)
)
    (begin
        (let (
            (research-data (unwrap! (map-get? research-publications { research-id: research-id }) ERR_RESEARCH_NOT_FOUND))
        )
        (asserts! (is-eq tx-sender (get researcher research-data)) ERR_UNAUTHORIZED)
        (asserts! (<= contribution-percentage u100) ERR_INVALID_AMOUNT)
        
        (map-set collaboration-records
            { research-id: research-id, collaborator: collaborator }
            {
                contribution-type: contribution-type,
                contribution-percentage: contribution-percentage,
                reward-share: u0,
                collaboration-date: block-height
            }
        )
        (ok true))
    )
)

;; Administrative Functions
(define-public (fund-reward-pool (amount uint))
    (begin
        (asserts! (is-authorized tx-sender) ERR_UNAUTHORIZED)
        (asserts! (> amount u0) ERR_INVALID_AMOUNT)
        
        (var-set reward-pool-balance (+ (var-get reward-pool-balance) amount))
        (ok (var-get reward-pool-balance))
    )
)

(define-public (add-validator (validator principal))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (map-set authorized-validators validator true)
        (ok true)
    )
)

;; Read-only Functions
(define-read-only (get-research-data (research-id uint))
    (map-get? research-publications { research-id: research-id })
)

(define-read-only (get-researcher-rewards (researcher principal))
    (map-get? researcher-rewards researcher)
)

(define-read-only (get-reward-claim (research-id uint) (claim-type (string-ascii 32)))
    (map-get? reward-claims { research-id: research-id, claim-type: claim-type })
)

(define-read-only (get-impact-metrics (research-id uint))
    (map-get? impact-metrics { research-id: research-id })
)

(define-read-only (get-collaboration-record (research-id uint) (collaborator principal))
    (map-get? collaboration-records { research-id: research-id, collaborator: collaborator })
)

(define-read-only (get-rewards-stats)
    {
        total-distributed: (var-get total-rewards-distributed),
        total-researchers: (var-get total-researchers-rewarded),
        pool-balance: (var-get reward-pool-balance),
        next-research-id: (var-get next-research-id),
        system-enabled: (var-get rewards-system-enabled)
    }
)

(define-read-only (is-validator-authorized (validator principal))
    (default-to false (map-get? authorized-validators validator))
)
