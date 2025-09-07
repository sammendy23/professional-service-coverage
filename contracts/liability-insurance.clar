;; Professional Service Errors Coverage
;; A comprehensive liability insurance system for professional service providers
;; Handles client complaints, legal defense coordination, and settlement management

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-POLICY-NOT-FOUND (err u101))
(define-constant ERR-CLAIM-NOT-FOUND (err u102))
(define-constant ERR-INVALID-AMOUNT (err u103))
(define-constant ERR-POLICY-EXPIRED (err u104))
(define-constant ERR-CLAIM-ALREADY-SETTLED (err u105))
(define-constant ERR-INSUFFICIENT-COVERAGE (err u106))

;; Policy status constants
(define-constant STATUS-ACTIVE u1)
(define-constant STATUS-EXPIRED u2)
(define-constant STATUS-SUSPENDED u3)

;; Claim status constants
(define-constant CLAIM-PENDING u1)
(define-constant CLAIM-INVESTIGATING u2)
(define-constant CLAIM-APPROVED u3)
(define-constant CLAIM-DENIED u4)
(define-constant CLAIM-SETTLED u5)

;; Data variables
(define-data-var contract-owner principal tx-sender)
(define-data-var next-policy-id uint u1)
(define-data-var next-claim-id uint u1)
(define-data-var total-policies uint u0)
(define-data-var total-claims uint u0)

;; Policy data structure
(define-map policies
    { policy-id: uint }
    {
        provider: principal,
        coverage-amount: uint,
        premium-amount: uint,
        start-block: uint,
        end-block: uint,
        status: uint,
        service-type: (string-ascii 50)
    }
)

;; Claims data structure
(define-map claims
    { claim-id: uint }
    {
        policy-id: uint,
        claimant: principal,
        amount-requested: uint,
        amount-approved: uint,
        claim-type: (string-ascii 50),
        description: (string-ascii 200),
        status: uint,
        filed-at-block: uint,
        settled-at-block: (optional uint)
    }
)

;; Legal defense coordination tracking
(define-map legal-defense
    { claim-id: uint }
    {
        attorney-assigned: (optional principal),
        defense-budget: uint,
        defense-spent: uint,
        case-status: (string-ascii 50)
    }
)

;; Client complaints tracking
(define-map complaints
    { complaint-id: uint }
    {
        provider: principal,
        client: principal,
        complaint-text: (string-ascii 300),
        severity: uint,
        filed-at-block: uint,
        resolved: bool
    }
)

(define-data-var next-complaint-id uint u1)

;; Public functions

;; Create a new insurance policy
(define-public (create-policy (coverage-amount uint) (premium-amount uint) (duration-blocks uint) (service-type (string-ascii 50)))
    (let
        (
            (policy-id (var-get next-policy-id))
            (current-block stacks-block-height)
            (end-block (+ current-block duration-blocks))
        )
        (asserts! (> coverage-amount u0) ERR-INVALID-AMOUNT)
        (asserts! (> premium-amount u0) ERR-INVALID-AMOUNT)
        (asserts! (> duration-blocks u0) ERR-INVALID-AMOUNT)
        
        (map-set policies
            { policy-id: policy-id }
            {
                provider: tx-sender,
                coverage-amount: coverage-amount,
                premium-amount: premium-amount,
                start-block: current-block,
                end-block: end-block,
                status: STATUS-ACTIVE,
                service-type: service-type
            }
        )
        
        (var-set next-policy-id (+ policy-id u1))
        (var-set total-policies (+ (var-get total-policies) u1))
        
        (ok policy-id)
    )
)

;; File a claim against a policy
(define-public (file-claim (policy-id uint) (amount-requested uint) (claim-type (string-ascii 50)) (description (string-ascii 200)))
    (let
        (
            (policy-data (unwrap! (map-get? policies { policy-id: policy-id }) ERR-POLICY-NOT-FOUND))
            (claim-id (var-get next-claim-id))
        )
        (asserts! (> amount-requested u0) ERR-INVALID-AMOUNT)
        (asserts! (<= stacks-block-height (get end-block policy-data)) ERR-POLICY-EXPIRED)
        (asserts! (is-eq (get status policy-data) STATUS-ACTIVE) ERR-POLICY-EXPIRED)
        (asserts! (<= amount-requested (get coverage-amount policy-data)) ERR-INSUFFICIENT-COVERAGE)
        
        (map-set claims
            { claim-id: claim-id }
            {
                policy-id: policy-id,
                claimant: tx-sender,
                amount-requested: amount-requested,
                amount-approved: u0,
                claim-type: claim-type,
                description: description,
                status: CLAIM-PENDING,
                filed-at-block: stacks-block-height,
                settled-at-block: none
            }
        )
        
        (var-set next-claim-id (+ claim-id u1))
        (var-set total-claims (+ (var-get total-claims) u1))
        
        (ok claim-id)
    )
)

;; Process a claim (admin function)
(define-public (process-claim (claim-id uint) (approved-amount uint) (approve bool))
    (let
        (
            (claim-data (unwrap! (map-get? claims { claim-id: claim-id }) ERR-CLAIM-NOT-FOUND))
            (new-status (if approve CLAIM-APPROVED CLAIM-DENIED))
        )
        (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
        (asserts! (is-eq (get status claim-data) CLAIM-PENDING) ERR-CLAIM-ALREADY-SETTLED)
        (asserts! (<= approved-amount (get amount-requested claim-data)) ERR-INVALID-AMOUNT)
        
        (map-set claims
            { claim-id: claim-id }
            (merge claim-data {
                amount-approved: approved-amount,
                status: new-status
            })
        )
        
        (ok true)
    )
)

;; Settle a claim
(define-public (settle-claim (claim-id uint))
    (let
        (
            (claim-data (unwrap! (map-get? claims { claim-id: claim-id }) ERR-CLAIM-NOT-FOUND))
        )
        (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
        (asserts! (is-eq (get status claim-data) CLAIM-APPROVED) ERR-CLAIM-ALREADY-SETTLED)
        
        (map-set claims
            { claim-id: claim-id }
            (merge claim-data {
                status: CLAIM-SETTLED,
                settled-at-block: (some stacks-block-height)
            })
        )
        
        (ok (get amount-approved claim-data))
    )
)

;; Assign legal defense
(define-public (assign-legal-defense (claim-id uint) (attorney principal) (budget uint))
    (let
        (
            (claim-data (unwrap! (map-get? claims { claim-id: claim-id }) ERR-CLAIM-NOT-FOUND))
        )
        (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
        (asserts! (> budget u0) ERR-INVALID-AMOUNT)
        
        (map-set legal-defense
            { claim-id: claim-id }
            {
                attorney-assigned: (some attorney),
                defense-budget: budget,
                defense-spent: u0,
                case-status: "assigned"
            }
        )
        
        (ok true)
    )
)

;; File a client complaint
(define-public (file-complaint (provider principal) (complaint-text (string-ascii 300)) (severity uint))
    (let
        (
            (complaint-id (var-get next-complaint-id))
        )
        (asserts! (and (>= severity u1) (<= severity u5)) ERR-INVALID-AMOUNT)
        
        (map-set complaints
            { complaint-id: complaint-id }
            {
                provider: provider,
                client: tx-sender,
                complaint-text: complaint-text,
                severity: severity,
                filed-at-block: stacks-block-height,
                resolved: false
            }
        )
        
        (var-set next-complaint-id (+ complaint-id u1))
        
        (ok complaint-id)
    )
)

;; Resolve a complaint (admin function)
(define-public (resolve-complaint (complaint-id uint))
    (let
        (
            (complaint-data (unwrap! (map-get? complaints { complaint-id: complaint-id }) ERR-CLAIM-NOT-FOUND))
        )
        (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
        
        (map-set complaints
            { complaint-id: complaint-id }
            (merge complaint-data { resolved: true })
        )
        
        (ok true)
    )
)

;; Read-only functions

;; Get policy details
(define-read-only (get-policy (policy-id uint))
    (map-get? policies { policy-id: policy-id })
)

;; Get claim details
(define-read-only (get-claim (claim-id uint))
    (map-get? claims { claim-id: claim-id })
)

;; Get legal defense details
(define-read-only (get-legal-defense (claim-id uint))
    (map-get? legal-defense { claim-id: claim-id })
)

;; Get complaint details
(define-read-only (get-complaint (complaint-id uint))
    (map-get? complaints { complaint-id: complaint-id })
)

;; Get contract statistics
(define-read-only (get-contract-stats)
    {
        total-policies: (var-get total-policies),
        total-claims: (var-get total-claims),
        next-policy-id: (var-get next-policy-id),
        next-claim-id: (var-get next-claim-id),
        next-complaint-id: (var-get next-complaint-id)
    }
)

;; Check if policy is active
(define-read-only (is-policy-active (policy-id uint))
    (match (map-get? policies { policy-id: policy-id })
        policy-data
            (and
                (is-eq (get status policy-data) STATUS-ACTIVE)
                (>= (get end-block policy-data) stacks-block-height)
            )
        false
    )
)

;; Get contract owner
(define-read-only (get-contract-owner)
    (var-get contract-owner)
)
