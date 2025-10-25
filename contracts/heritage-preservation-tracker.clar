;; Heritage Preservation Tracker
;; Manages funding campaigns, verifies preservation progress through photos and experts,
;; distributes contributor benefits, and tracks historical impact

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-amount (err u104))
(define-constant err-campaign-ended (err u105))
(define-constant err-campaign-active (err u106))
(define-constant err-goal-not-met (err u107))
(define-constant err-already-verified (err u108))
(define-constant err-insufficient-verifications (err u109))
(define-constant err-invalid-status (err u110))

;; Data Variables
(define-data-var campaign-nonce uint u0)
(define-data-var milestone-nonce uint u0)
(define-data-var certificate-nonce uint u0)
(define-data-var min-verifications-required uint u3)

;; Campaign Status
(define-constant status-active u1)
(define-constant status-funded u2)
(define-constant status-completed u3)
(define-constant status-cancelled u4)

;; Data Maps
(define-map campaigns
    { campaign-id: uint }
    {
        creator: principal,
        title: (string-ascii 100),
        description: (string-ascii 500),
        site-location: (string-ascii 100),
        funding-goal: uint,
        total-raised: uint,
        deadline: uint,
        status: uint,
        created-at: uint
    }
)

(define-map contributions
    { campaign-id: uint, contributor: principal }
    {
        amount: uint,
        contributed-at: uint
    }
)

(define-map campaign-contributors
    { campaign-id: uint }
    {
        contributor-count: uint
    }
)

(define-map experts
    { expert: principal }
    {
        registered-at: uint,
        verifications-count: uint,
        is-active: bool
    }
)

(define-map milestones
    { milestone-id: uint }
    {
        campaign-id: uint,
        title: (string-ascii 100),
        description: (string-ascii 500),
        evidence-hash: (string-ascii 64),
        verification-count: uint,
        is-verified: bool,
        submitted-at: uint,
        verified-at: uint
    }
)

(define-map milestone-verifications
    { milestone-id: uint, expert: principal }
    {
        verified: bool,
        verified-at: uint,
        notes: (string-ascii 200)
    }
)

(define-map impact-certificates
    { certificate-id: uint }
    {
        campaign-id: uint,
        contributor: principal,
        contribution-amount: uint,
        impact-score: uint,
        issued-at: uint
    }
)

(define-map user-certificates
    { contributor: principal }
    {
        total-certificates: uint,
        total-impact-score: uint
    }
)

;; Private Functions
(define-private (is-campaign-active (campaign-id uint))
    (match (map-get? campaigns { campaign-id: campaign-id })
        campaign (is-eq (get status campaign) status-active)
        false
    )
)

(define-private (is-deadline-passed (deadline uint))
    (> block-height deadline)
)

;; Public Functions

;; Register as an expert verifier
(define-public (register-expert)
    (let
        (
            (caller tx-sender)
        )
        (asserts! (is-none (map-get? experts { expert: caller })) err-already-exists)
        (ok (map-set experts
            { expert: caller }
            {
                registered-at: block-height,
                verifications-count: u0,
                is-active: true
            }
        ))
    )
)

;; Deactivate expert (owner only)
(define-public (deactivate-expert (expert principal))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (match (map-get? experts { expert: expert })
            expert-data
                (ok (map-set experts
                    { expert: expert }
                    (merge expert-data { is-active: false })
                ))
            err-not-found
        )
    )
)

;; Create a new preservation campaign
(define-public (create-campaign 
    (title (string-ascii 100))
    (description (string-ascii 500))
    (site-location (string-ascii 100))
    (funding-goal uint)
    (duration uint))
    (let
        (
            (campaign-id (var-get campaign-nonce))
            (deadline (+ block-height duration))
        )
        (asserts! (> funding-goal u0) err-invalid-amount)
        (map-set campaigns
            { campaign-id: campaign-id }
            {
                creator: tx-sender,
                title: title,
                description: description,
                site-location: site-location,
                funding-goal: funding-goal,
                total-raised: u0,
                deadline: deadline,
                status: status-active,
                created-at: block-height
            }
        )
        (map-set campaign-contributors
            { campaign-id: campaign-id }
            { contributor-count: u0 }
        )
        (var-set campaign-nonce (+ campaign-id u1))
        (ok campaign-id)
    )
)

;; Contribute to a campaign
(define-public (contribute (campaign-id uint) (amount uint))
    (let
        (
            (campaign (unwrap! (map-get? campaigns { campaign-id: campaign-id }) err-not-found))
            (contributor tx-sender)
            (current-contribution (default-to { amount: u0, contributed-at: u0 } 
                (map-get? contributions { campaign-id: campaign-id, contributor: contributor })))
            (new-total (+ (get total-raised campaign) amount))
            (contributors-data (unwrap! (map-get? campaign-contributors { campaign-id: campaign-id }) err-not-found))
        )
        (asserts! (> amount u0) err-invalid-amount)
        (asserts! (is-eq (get status campaign) status-active) err-campaign-ended)
        (asserts! (not (is-deadline-passed (get deadline campaign))) err-campaign-ended)
        
        (try! (stx-transfer? amount contributor (as-contract tx-sender)))
        
        (map-set contributions
            { campaign-id: campaign-id, contributor: contributor }
            {
                amount: (+ (get amount current-contribution) amount),
                contributed-at: block-height
            }
        )
        
        (if (is-eq (get amount current-contribution) u0)
            (map-set campaign-contributors
                { campaign-id: campaign-id }
                { contributor-count: (+ (get contributor-count contributors-data) u1) }
            )
            true
        )
        
        (map-set campaigns
            { campaign-id: campaign-id }
            (merge campaign (merge { total-raised: new-total }
                (if (>= new-total (get funding-goal campaign))
                    { status: status-funded }
                    { status: status-active }
                )
            ))
        )
        (ok true)
    )
)

;; Submit milestone evidence
(define-public (submit-milestone
    (campaign-id uint)
    (title (string-ascii 100))
    (description (string-ascii 500))
    (evidence-hash (string-ascii 64)))
    (let
        (
            (campaign (unwrap! (map-get? campaigns { campaign-id: campaign-id }) err-not-found))
            (milestone-id (var-get milestone-nonce))
        )
        (asserts! (is-eq tx-sender (get creator campaign)) err-unauthorized)
        (asserts! (or (is-eq (get status campaign) status-funded) 
                     (is-eq (get status campaign) status-completed)) err-invalid-status)
        
        (map-set milestones
            { milestone-id: milestone-id }
            {
                campaign-id: campaign-id,
                title: title,
                description: description,
                evidence-hash: evidence-hash,
                verification-count: u0,
                is-verified: false,
                submitted-at: block-height,
                verified-at: u0
            }
        )
        (var-set milestone-nonce (+ milestone-id u1))
        (ok milestone-id)
    )
)

;; Verify milestone as expert
(define-public (verify-milestone 
    (milestone-id uint)
    (notes (string-ascii 200)))
    (let
        (
            (expert-data (unwrap! (map-get? experts { expert: tx-sender }) err-unauthorized))
            (milestone (unwrap! (map-get? milestones { milestone-id: milestone-id }) err-not-found))
            (existing-verification (map-get? milestone-verifications 
                { milestone-id: milestone-id, expert: tx-sender }))
        )
        (asserts! (get is-active expert-data) err-unauthorized)
        (asserts! (is-none existing-verification) err-already-verified)
        (asserts! (not (get is-verified milestone)) err-already-verified)
        
        (map-set milestone-verifications
            { milestone-id: milestone-id, expert: tx-sender }
            {
                verified: true,
                verified-at: block-height,
                notes: notes
            }
        )
        
        (let
            (
                (new-verification-count (+ (get verification-count milestone) u1))
                (min-required (var-get min-verifications-required))
            )
            (map-set milestones
                { milestone-id: milestone-id }
                (merge milestone 
                    (merge { verification-count: new-verification-count }
                        (if (>= new-verification-count min-required)
                            { is-verified: true, verified-at: block-height }
                            { is-verified: false, verified-at: u0 }
                        )
                    )
                )
            )
            
            (map-set experts
                { expert: tx-sender }
                (merge expert-data 
                    { verifications-count: (+ (get verifications-count expert-data) u1) }
                )
            )
        )
        (ok true)
    )
)

;; Issue impact certificate to contributor
(define-public (issue-certificate (campaign-id uint) (contributor principal))
    (let
        (
            (campaign (unwrap! (map-get? campaigns { campaign-id: campaign-id }) err-not-found))
            (contribution (unwrap! (map-get? contributions 
                { campaign-id: campaign-id, contributor: contributor }) err-not-found))
            (certificate-id (var-get certificate-nonce))
            (impact-score (/ (* (get amount contribution) u1000) (get funding-goal campaign)))
            (user-certs (default-to 
                { total-certificates: u0, total-impact-score: u0 }
                (map-get? user-certificates { contributor: contributor })))
        )
        (asserts! (is-eq tx-sender (get creator campaign)) err-unauthorized)
        (asserts! (or (is-eq (get status campaign) status-funded)
                     (is-eq (get status campaign) status-completed)) err-invalid-status)
        
        (map-set impact-certificates
            { certificate-id: certificate-id }
            {
                campaign-id: campaign-id,
                contributor: contributor,
                contribution-amount: (get amount contribution),
                impact-score: impact-score,
                issued-at: block-height
            }
        )
        
        (map-set user-certificates
            { contributor: contributor }
            {
                total-certificates: (+ (get total-certificates user-certs) u1),
                total-impact-score: (+ (get total-impact-score user-certs) impact-score)
            }
        )
        
        (var-set certificate-nonce (+ certificate-id u1))
        (ok certificate-id)
    )
)

;; Complete campaign
(define-public (complete-campaign (campaign-id uint))
    (let
        (
            (campaign (unwrap! (map-get? campaigns { campaign-id: campaign-id }) err-not-found))
        )
        (asserts! (is-eq tx-sender (get creator campaign)) err-unauthorized)
        (asserts! (is-eq (get status campaign) status-funded) err-invalid-status)
        
        (ok (map-set campaigns
            { campaign-id: campaign-id }
            (merge campaign { status: status-completed })
        ))
    )
)

;; Read-only functions
(define-read-only (get-campaign (campaign-id uint))
    (map-get? campaigns { campaign-id: campaign-id })
)

(define-read-only (get-contribution (campaign-id uint) (contributor principal))
    (map-get? contributions { campaign-id: campaign-id, contributor: contributor })
)

(define-read-only (get-milestone (milestone-id uint))
    (map-get? milestones { milestone-id: milestone-id })
)

(define-read-only (get-expert (expert principal))
    (map-get? experts { expert: expert })
)

(define-read-only (get-certificate (certificate-id uint))
    (map-get? impact-certificates { certificate-id: certificate-id })
)

(define-read-only (get-user-certificates (contributor principal))
    (map-get? user-certificates { contributor: contributor })
)

(define-read-only (get-campaign-contributors (campaign-id uint))
    (map-get? campaign-contributors { campaign-id: campaign-id })
)

