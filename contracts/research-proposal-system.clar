;; Research Proposal System Contract
;; Submit and evaluate research proposals, manage peer review processes,
;; track funding milestones, verify research credentials, and ensure study feasibility

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u5000))
(define-constant ERR_PROPOSAL_NOT_FOUND (err u5001))
(define-constant ERR_PROPOSAL_EXISTS (err u5002))
(define-constant ERR_INVALID_STATUS (err u5003))
(define-constant ERR_INSUFFICIENT_FUNDS (err u5004))
(define-constant ERR_MILESTONE_NOT_FOUND (err u5005))
(define-constant ERR_ALREADY_REVIEWED (err u5006))
(define-constant ERR_INVALID_AMOUNT (err u5007))

(define-constant MIN_FUNDING_AMOUNT u1000)
(define-constant MAX_FUNDING_AMOUNT u10000000)
(define-constant REVIEW_PERIOD_BLOCKS u1008) ;; ~7 days
(define-constant MIN_REVIEWERS u3)
(define-constant APPROVAL_THRESHOLD u70) ;; 70% approval needed
(define-constant PLATFORM_FEE_PERCENTAGE u5) ;; 5% platform fee

;; Status Constants
(define-constant STATUS_DRAFT "draft")
(define-constant STATUS_SUBMITTED "submitted")
(define-constant STATUS_UNDER_REVIEW "under_review")
(define-constant STATUS_APPROVED "approved")
(define-constant STATUS_REJECTED "rejected")
(define-constant STATUS_FUNDED "funded")
(define-constant STATUS_ACTIVE "active")
(define-constant STATUS_COMPLETED "completed")

;; Data Variables
(define-data-var next-proposal-id uint u1)
(define-data-var total-proposals-submitted uint u0)
(define-data-var total-funding-distributed uint u0)
(define-data-var proposal-system-enabled bool true)
(define-data-var platform-treasury uint u0)

;; Data Maps
(define-map research-proposals
    { proposal-id: uint }
    {
        researcher: principal,
        title: (string-ascii 128),
        description: (string-ascii 512),
        methodology: (string-ascii 256),
        budget-requested: uint,
        funding-goal: uint,
        current-funding: uint,
        proposal-status: (string-ascii 16),
        submission-date: uint,
        review-deadline: uint,
        approval-votes: uint,
        rejection-votes: uint,
        total-reviewers: uint,
        research-category: (string-ascii 32),
        expected-duration: uint
    }
)

(define-map proposal-reviews
    { proposal-id: uint, reviewer: principal }
    {
        review-score: uint,
        review-comments: (string-ascii 256),
        recommendation: bool,
        review-date: uint,
        expertise-area: (string-ascii 64)
    }
)

(define-map research-milestones
    { proposal-id: uint, milestone-id: uint }
    {
        milestone-description: (string-ascii 256),
        funding-amount: uint,
        target-date: uint,
        completion-status: bool,
        verification-date: uint,
        verifier: principal
    }
)

(define-map researcher-profiles
    principal
    {
        researcher-name: (string-ascii 64),
        institution: (string-ascii 128),
        research-areas: (string-ascii 128),
        reputation-score: uint,
        completed-projects: uint,
        total-funding-received: uint,
        credentials-verified: bool,
        registration-date: uint
    }
)

(define-map proposal-funding
    { proposal-id: uint, funder: principal }
    {
        amount-funded: uint,
        funding-date: uint,
        milestone-releases: uint,
        total-released: uint
    }
)

(define-map authorized-reviewers principal bool)
(define-map research-categories (string-ascii 32) bool)

;; Private Functions
(define-private (is-authorized (user principal))
    (or (is-eq user CONTRACT_OWNER)
        (default-to false (map-get? authorized-reviewers user)))
)

(define-private (calculate-platform-fee (amount uint))
    (/ (* amount PLATFORM_FEE_PERCENTAGE) u100)
)

(define-private (is-valid-funding-amount (amount uint))
    (and (>= amount MIN_FUNDING_AMOUNT) (<= amount MAX_FUNDING_AMOUNT))
)

(define-private (calculate-approval-rate (proposal-id uint))
    (let (
        (proposal-data (unwrap! (map-get? research-proposals { proposal-id: proposal-id }) u0))
        (total-votes (+ (get approval-votes proposal-data) (get rejection-votes proposal-data)))
    )
    (if (> total-votes u0)
        (/ (* (get approval-votes proposal-data) u100) total-votes)
        u0))
)

;; Public Functions

;; Register researcher profile
(define-public (register-researcher
    (researcher-name (string-ascii 64))
    (institution (string-ascii 128))
    (research-areas (string-ascii 128))
)
    (begin
        (asserts! (var-get proposal-system-enabled) ERR_UNAUTHORIZED)
        
        (map-set researcher-profiles
            tx-sender
            {
                researcher-name: researcher-name,
                institution: institution,
                research-areas: research-areas,
                reputation-score: u50, ;; Starting reputation
                completed-projects: u0,
                total-funding-received: u0,
                credentials-verified: false,
                registration-date: block-height
            }
        )
        (ok true)
    )
)

;; Submit research proposal
(define-public (submit-proposal
    (title (string-ascii 128))
    (description (string-ascii 512))
    (methodology (string-ascii 256))
    (budget-requested uint)
    (research-category (string-ascii 32))
    (expected-duration uint)
)
    (begin
        (asserts! (var-get proposal-system-enabled) ERR_UNAUTHORIZED)
        (asserts! (is-valid-funding-amount budget-requested) ERR_INVALID_AMOUNT)
        (asserts! (is-some (map-get? researcher-profiles tx-sender)) ERR_UNAUTHORIZED)
        
        (let (
            (proposal-id (var-get next-proposal-id))
            (review-deadline (+ block-height REVIEW_PERIOD_BLOCKS))
        )
        
        (map-set research-proposals
            { proposal-id: proposal-id }
            {
                researcher: tx-sender,
                title: title,
                description: description,
                methodology: methodology,
                budget-requested: budget-requested,
                funding-goal: budget-requested,
                current-funding: u0,
                proposal-status: STATUS_SUBMITTED,
                submission-date: block-height,
                review-deadline: review-deadline,
                approval-votes: u0,
                rejection-votes: u0,
                total-reviewers: u0,
                research-category: research-category,
                expected-duration: expected-duration
            }
        )
        
        (var-set next-proposal-id (+ proposal-id u1))
        (var-set total-proposals-submitted (+ (var-get total-proposals-submitted) u1))
        (ok proposal-id))
    )
)

;; Submit peer review
(define-public (submit-review
    (proposal-id uint)
    (review-score uint)
    (review-comments (string-ascii 256))
    (recommendation bool)
    (expertise-area (string-ascii 64))
)
    (begin
        (asserts! (is-authorized tx-sender) ERR_UNAUTHORIZED)
        (asserts! (<= review-score u100) ERR_INVALID_AMOUNT)
        (asserts! (is-some (map-get? research-proposals { proposal-id: proposal-id })) ERR_PROPOSAL_NOT_FOUND)
        (asserts! (is-none (map-get? proposal-reviews { proposal-id: proposal-id, reviewer: tx-sender })) ERR_ALREADY_REVIEWED)
        
        (let (
            (proposal-data (unwrap! (map-get? research-proposals { proposal-id: proposal-id }) ERR_PROPOSAL_NOT_FOUND))
        )
        
        (map-set proposal-reviews
            { proposal-id: proposal-id, reviewer: tx-sender }
            {
                review-score: review-score,
                review-comments: review-comments,
                recommendation: recommendation,
                review-date: block-height,
                expertise-area: expertise-area
            }
        )
        
        (map-set research-proposals
            { proposal-id: proposal-id }
            (merge proposal-data {
                approval-votes: (+ (get approval-votes proposal-data) (if recommendation u1 u0)),
                rejection-votes: (+ (get rejection-votes proposal-data) (if recommendation u0 u1)),
                total-reviewers: (+ (get total-reviewers proposal-data) u1)
            })
        )
        
        (ok true))
    )
)

;; Fund approved proposal
(define-public (fund-proposal (proposal-id uint) (funding-amount uint))
    (begin
        (asserts! (var-get proposal-system-enabled) ERR_UNAUTHORIZED)
        (asserts! (> funding-amount u0) ERR_INVALID_AMOUNT)
        
        (let (
            (proposal-data (unwrap! (map-get? research-proposals { proposal-id: proposal-id }) ERR_PROPOSAL_NOT_FOUND))
            (platform-fee (calculate-platform-fee funding-amount))
            (net-funding (- funding-amount platform-fee))
        )
        (asserts! (is-eq (get proposal-status proposal-data) STATUS_APPROVED) ERR_INVALID_STATUS)
        
        (map-set proposal-funding
            { proposal-id: proposal-id, funder: tx-sender }
            {
                amount-funded: net-funding,
                funding-date: block-height,
                milestone-releases: u0,
                total-released: u0
            }
        )
        
        (map-set research-proposals
            { proposal-id: proposal-id }
            (merge proposal-data {
                current-funding: (+ (get current-funding proposal-data) net-funding),
                proposal-status: (if (>= (+ (get current-funding proposal-data) net-funding) 
                                        (get funding-goal proposal-data)) 
                                    STATUS_FUNDED STATUS_APPROVED)
            })
        )
        
        (var-set platform-treasury (+ (var-get platform-treasury) platform-fee))
        (var-set total-funding-distributed (+ (var-get total-funding-distributed) net-funding))
        (ok net-funding))
    )
)

;; Create research milestone
(define-public (create-milestone
    (proposal-id uint)
    (milestone-id uint)
    (milestone-description (string-ascii 256))
    (funding-amount uint)
    (target-date uint)
)
    (begin
        (let (
            (proposal-data (unwrap! (map-get? research-proposals { proposal-id: proposal-id }) ERR_PROPOSAL_NOT_FOUND))
        )
        (asserts! (is-eq tx-sender (get researcher proposal-data)) ERR_UNAUTHORIZED)
        
        (map-set research-milestones
            { proposal-id: proposal-id, milestone-id: milestone-id }
            {
                milestone-description: milestone-description,
                funding-amount: funding-amount,
                target-date: target-date,
                completion-status: false,
                verification-date: u0,
                verifier: tx-sender
            }
        )
        (ok true))
    )
)

;; Administrative Functions
(define-public (add-reviewer (reviewer principal))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (map-set authorized-reviewers reviewer true)
        (ok true)
    )
)

(define-public (verify-credentials (researcher principal))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (let (
            (profile-data (unwrap! (map-get? researcher-profiles researcher) ERR_UNAUTHORIZED))
        )
        (map-set researcher-profiles
            researcher
            (merge profile-data { credentials-verified: true })
        )
        (ok true))
    )
)

;; Read-only Functions
(define-read-only (get-proposal-data (proposal-id uint))
    (map-get? research-proposals { proposal-id: proposal-id })
)

(define-read-only (get-researcher-profile (researcher principal))
    (map-get? researcher-profiles researcher)
)

(define-read-only (get-proposal-review (proposal-id uint) (reviewer principal))
    (map-get? proposal-reviews { proposal-id: proposal-id, reviewer: reviewer })
)

(define-read-only (get-milestone-data (proposal-id uint) (milestone-id uint))
    (map-get? research-milestones { proposal-id: proposal-id, milestone-id: milestone-id })
)

(define-read-only (get-system-stats)
    {
        total-proposals: (var-get total-proposals-submitted),
        total-funding: (var-get total-funding-distributed),
        next-proposal-id: (var-get next-proposal-id),
        platform-treasury: (var-get platform-treasury),
        system-enabled: (var-get proposal-system-enabled)
    }
)
