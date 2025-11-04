;; EcoReef - Blockchain-Powered Social Impact Platform
;; A smart contract for coordinating volunteer activities and distributing impact tokens

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-amount (err u104))
(define-constant err-insufficient-balance (err u105))
(define-constant err-not-verified (err u106))
(define-constant err-already-verified (err u107))

;; Data Variables
(define-data-var token-name (string-ascii 32) "EcoReef Impact Token")
(define-data-var token-symbol (string-ascii 10) "IMPACT")
(define-data-var token-decimals uint u6)
(define-data-var total-supply uint u0)
(define-data-var treasury-balance uint u0)

;; Activity Categories
(define-map activity-categories
    uint
    {
        name: (string-ascii 64),
        base-reward: uint,
        multiplier: uint,
        active: bool
    }
)

;; Volunteer Profiles
(define-map volunteer-profiles
    principal
    {
        total-impact-score: uint,
        activities-completed: uint,
        tokens-earned: uint,
        reputation-score: uint,
        joined-at: uint
    }
)

;; Token Balances
(define-map token-balances principal uint)

;; Activity Records
(define-map activities
    uint
    {
        volunteer: principal,
        category-id: uint,
        location: (string-ascii 128),
        impact-score: uint,
        tokens-awarded: uint,
        timestamp: uint,
        verified: bool,
        verifier: (optional principal)
    }
)

;; Activity Counter
(define-data-var activity-counter uint u0)
(define-data-var category-counter uint u0)

;; Verifiers (authorized validators)
(define-map verifiers principal bool)

;; Governance Proposals
(define-map proposals
    uint
    {
        proposer: principal,
        description: (string-ascii 256),
        category-id: uint,
        new-reward: uint,
        votes-for: uint,
        votes-against: uint,
        executed: bool,
        created-at: uint
    }
)

(define-data-var proposal-counter uint u0)

;; Read-only functions

(define-read-only (get-balance (account principal))
    (default-to u0 (map-get? token-balances account))
)

(define-read-only (get-total-supply)
    (ok (var-get total-supply))
)

(define-read-only (get-name)
    (ok (var-get token-name))
)

(define-read-only (get-symbol)
    (ok (var-get token-symbol))
)

(define-read-only (get-decimals)
    (ok (var-get token-decimals))
)

(define-read-only (get-volunteer-profile (volunteer principal))
    (ok (map-get? volunteer-profiles volunteer))
)

(define-read-only (get-activity (activity-id uint))
    (ok (map-get? activities activity-id))
)

(define-read-only (get-activity-category (category-id uint))
    (ok (map-get? activity-categories category-id))
)

(define-read-only (is-verifier (account principal))
    (ok (default-to false (map-get? verifiers account)))
)

(define-read-only (get-treasury-balance)
    (ok (var-get treasury-balance))
)

(define-read-only (get-proposal (proposal-id uint))
    (ok (map-get? proposals proposal-id))
)

;; Private functions

(define-private (mint-tokens (recipient principal) (amount uint))
    (begin
        (asserts! (> amount u0) err-invalid-amount)
        (map-set token-balances recipient 
            (+ (get-balance recipient) amount))
        (var-set total-supply (+ (var-get total-supply) amount))
        (ok true)
    )
)

;; Public functions

;; Initialize activity categories
(define-public (create-activity-category (name (string-ascii 64)) (base-reward uint) (multiplier uint))
    (let
        (
            (category-id (+ (var-get category-counter) u1))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set activity-categories category-id
            {
                name: name,
                base-reward: base-reward,
                multiplier: multiplier,
                active: true
            }
        )
        (var-set category-counter category-id)
        (ok category-id)
    )
)

;; Register a new volunteer
(define-public (register-volunteer)
    (let
        (
            (existing-profile (map-get? volunteer-profiles tx-sender))
        )
        (asserts! (is-none existing-profile) err-already-exists)
        (map-set volunteer-profiles tx-sender
            {
                total-impact-score: u0,
                activities-completed: u0,
                tokens-earned: u0,
                reputation-score: u100,
                joined-at: block-height
            }
        )
        (ok true)
    )
)

;; Submit a volunteer activity
(define-public (submit-activity (category-id uint) (location (string-ascii 128)) (impact-score uint))
    (let
        (
            (activity-id (+ (var-get activity-counter) u1))
            (category (unwrap! (map-get? activity-categories category-id) err-not-found))
            (profile (unwrap! (map-get? volunteer-profiles tx-sender) err-not-found))
        )
        (asserts! (get active category) err-not-found)
        (asserts! (> impact-score u0) err-invalid-amount)
        
        (map-set activities activity-id
            {
                volunteer: tx-sender,
                category-id: category-id,
                location: location,
                impact-score: impact-score,
                tokens-awarded: u0,
                timestamp: block-height,
                verified: false,
                verifier: none
            }
        )
        (var-set activity-counter activity-id)
        (ok activity-id)
    )
)

;; Verify an activity and award tokens
(define-public (verify-activity (activity-id uint))
    (let
        (
            (activity (unwrap! (map-get? activities activity-id) err-not-found))
            (category (unwrap! (map-get? activity-categories (get category-id activity)) err-not-found))
            (volunteer (get volunteer activity))
            (profile (unwrap! (map-get? volunteer-profiles volunteer) err-not-found))
            (calculated-reward (* (get base-reward category) (get multiplier category) (get impact-score activity)))
            (final-reward (/ calculated-reward u100))
        )
        (asserts! (default-to false (map-get? verifiers tx-sender)) err-unauthorized)
        (asserts! (not (get verified activity)) err-already-verified)
        
        ;; Update activity as verified
        (map-set activities activity-id
            (merge activity {
                verified: true,
                verifier: (some tx-sender),
                tokens-awarded: final-reward
            })
        )
        
        ;; Update volunteer profile
        (map-set volunteer-profiles volunteer
            {
                total-impact-score: (+ (get total-impact-score profile) (get impact-score activity)),
                activities-completed: (+ (get activities-completed profile) u1),
                tokens-earned: (+ (get tokens-earned profile) final-reward),
                reputation-score: (+ (get reputation-score profile) u10),
                joined-at: (get joined-at profile)
            }
        )
        
        ;; Mint and transfer tokens
        (try! (mint-tokens volunteer final-reward))
        (ok final-reward)
    )
)

;; Add a verifier
(define-public (add-verifier (verifier principal))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set verifiers verifier true)
        (ok true)
    )
)

;; Remove a verifier
(define-public (remove-verifier (verifier principal))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set verifiers verifier false)
        (ok true)
    )
)

;; Transfer tokens
(define-public (transfer (amount uint) (sender principal) (recipient principal))
    (let
        (
            (sender-balance (get-balance sender))
        )
        (asserts! (is-eq tx-sender sender) err-unauthorized)
        (asserts! (>= sender-balance amount) err-insufficient-balance)
        (asserts! (> amount u0) err-invalid-amount)
        
        (map-set token-balances sender (- sender-balance amount))
        (map-set token-balances recipient (+ (get-balance recipient) amount))
        (ok true)
    )
)

;; Donate to treasury
(define-public (donate-to-treasury (amount uint))
    (begin
        (asserts! (> amount u0) err-invalid-amount)
        (asserts! (>= (get-balance tx-sender) amount) err-insufficient-balance)
        
        (map-set token-balances tx-sender (- (get-balance tx-sender) amount))
        (var-set treasury-balance (+ (var-get treasury-balance) amount))
        (ok true)
    )
)

;; Create a governance proposal
(define-public (create-proposal (description (string-ascii 256)) (category-id uint) (new-reward uint))
    (let
        (
            (proposal-id (+ (var-get proposal-counter) u1))
            (profile (unwrap! (map-get? volunteer-profiles tx-sender) err-not-found))
        )
        (asserts! (>= (get reputation-score profile) u100) err-unauthorized)
        
        (map-set proposals proposal-id
            {
                proposer: tx-sender,
                description: description,
                category-id: category-id,
                new-reward: new-reward,
                votes-for: u0,
                votes-against: u0,
                executed: false,
                created-at: block-height
            }
        )
        (var-set proposal-counter proposal-id)
        (ok proposal-id)
    )
)

;; Vote on a proposal
(define-public (vote-on-proposal (proposal-id uint) (vote-for bool))
    (let
        (
            (proposal (unwrap! (map-get? proposals proposal-id) err-not-found))
            (profile (unwrap! (map-get? volunteer-profiles tx-sender) err-not-found))
            (vote-weight (get reputation-score profile))
        )
        (asserts! (not (get executed proposal)) err-already-verified)
        
        (if vote-for
            (map-set proposals proposal-id
                (merge proposal { votes-for: (+ (get votes-for proposal) vote-weight) })
            )
            (map-set proposals proposal-id
                (merge proposal { votes-against: (+ (get votes-against proposal) vote-weight) })
            )
        )
        (ok true)
    )
)

;; Execute a proposal
(define-public (execute-proposal (proposal-id uint))
    (let
        (
            (proposal (unwrap! (map-get? proposals proposal-id) err-not-found))
            (category (unwrap! (map-get? activity-categories (get category-id proposal)) err-not-found))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (not (get executed proposal)) err-already-verified)
        (asserts! (> (get votes-for proposal) (get votes-against proposal)) err-unauthorized)
        
        ;; Update category reward
        (map-set activity-categories (get category-id proposal)
            (merge category { base-reward: (get new-reward proposal) })
        )
        
        ;; Mark proposal as executed
        (map-set proposals proposal-id
            (merge proposal { executed: true })
        )
        (ok true)
    )
)

;; Update activity category status
(define-public (toggle-category-status (category-id uint))
    (let
        (
            (category (unwrap! (map-get? activity-categories category-id) err-not-found))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set activity-categories category-id
            (merge category { active: (not (get active category)) })
        )
        (ok true)
    )
)

;; Initialize contract with default categories
(define-private (initialize)
    (begin
        (map-set verifiers contract-owner true)
        (unwrap-panic (create-activity-category "Beach Cleanup" u1000 u100))
        (unwrap-panic (create-activity-category "Tree Planting" u1500 u120))
        (unwrap-panic (create-activity-category "Community Education" u800 u90))
        (unwrap-panic (create-activity-category "Wildlife Conservation" u2000 u150))
        (unwrap-panic (create-activity-category "River Restoration" u1800 u140))
    )
)

;; Initialize the contract
(initialize)
