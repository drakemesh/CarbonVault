;; title: CarbonVault
;; version: 1.0.0
;; summary: Carbon removal protocol tokenizing direct air capture technology
;; description: A smart contract for managing carbon credits from atmospheric remediation
;; infrastructure and decarbonization advancement projects.

;; traits
;;

;; token definitions
;; Define a fungible token for carbon credits (measured in kg CO2)
(define-fungible-token carbon-credit)

;; constants
;;
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-authorized (err u101))
(define-constant err-invalid-amount (err u102))
(define-constant err-insufficient-balance (err u103))
(define-constant err-project-exists (err u104))
(define-constant err-project-not-found (err u105))
(define-constant err-project-not-active (err u106))
(define-constant err-invalid-verification (err u107))

;; data vars
;;
(define-data-var total-carbon-removed uint u0)
(define-data-var project-nonce uint u0)
(define-data-var paused bool false)

;; data maps
;;
;; Map to store carbon removal project details
(define-map projects
    { project-id: uint }
    {
        name: (string-ascii 100),
        operator: principal,
        total-captured: uint,
        verification-standard: (string-ascii 50),
        is-active: bool,
        created-at: uint
    }
)

;; Map to track verified carbon removals per project
(define-map verified-removals
    { project-id: uint, batch-id: uint }
    {
        amount: uint,
        verifier: principal,
        verified-at: uint,
        metadata-uri: (string-ascii 256)
    }
)

;; Map to track operator permissions
(define-map authorized-operators
    { operator: principal }
    { authorized: bool }
)

;; Map to track verifier permissions
(define-map authorized-verifiers
    { verifier: principal }
    { authorized: bool }
)

;; public functions
;;

;; Register a new carbon removal project
(define-public (register-project (name (string-ascii 100)) (verification-standard (string-ascii 50)))
    (let
        (
            (project-id (+ (var-get project-nonce) u1))
        )
        (asserts! (not (var-get paused)) err-not-authorized)
        (asserts! (is-authorized-operator tx-sender) err-not-authorized)

        (map-set projects
            { project-id: project-id }
            {
                name: name,
                operator: tx-sender,
                total-captured: u0,
                verification-standard: verification-standard,
                is-active: true,
                created-at: stacks-block-height
            }
        )
        (var-set project-nonce project-id)
        (ok project-id)
    )
)

;; Verify and mint carbon credits for a removal batch
(define-public (verify-and-mint (project-id uint) (batch-id uint) (amount uint) (recipient principal) (metadata-uri (string-ascii 256)))
    (let
        (
            (project (unwrap! (map-get? projects { project-id: project-id }) err-project-not-found))
        )
        (asserts! (not (var-get paused)) err-not-authorized)
        (asserts! (is-authorized-verifier tx-sender) err-not-authorized)
        (asserts! (> amount u0) err-invalid-amount)
        (asserts! (get is-active project) err-project-not-active)

        ;; Record the verified removal
        (map-set verified-removals
            { project-id: project-id, batch-id: batch-id }
            {
                amount: amount,
                verifier: tx-sender,
                verified-at: stacks-block-height,
                metadata-uri: metadata-uri
            }
        )

        ;; Update project total
        (map-set projects
            { project-id: project-id }
            (merge project { total-captured: (+ (get total-captured project) amount) })
        )

        ;; Update global total
        (var-set total-carbon-removed (+ (var-get total-carbon-removed) amount))

        ;; Mint carbon credits to recipient
        (try! (ft-mint? carbon-credit amount recipient))
        (ok true)
    )
)

;; Transfer carbon credits
(define-public (transfer (amount uint) (sender principal) (recipient principal) (memo (optional (buff 34))))
    (begin
        (asserts! (not (var-get paused)) err-not-authorized)
        (asserts! (> amount u0) err-invalid-amount)
        (asserts! (is-eq tx-sender sender) err-not-authorized)
        (try! (ft-transfer? carbon-credit amount sender recipient))
        (print {
            type: "transfer",
            amount: amount,
            sender: sender,
            recipient: recipient,
            memo: memo
        })
        (ok true)
    )
)

;; Retire (burn) carbon credits to offset emissions
(define-public (retire-credits (amount uint) (memo (string-ascii 256)))
    (begin
        (asserts! (not (var-get paused)) err-not-authorized)
        (asserts! (> amount u0) err-invalid-amount)
        (try! (ft-burn? carbon-credit amount tx-sender))
        (print {
            type: "retirement",
            amount: amount,
            retiree: tx-sender,
            memo: memo
        })
        (ok true)
    )
)

;; Deactivate a project (only project operator)
(define-public (deactivate-project (project-id uint))
    (let
        (
            (project (unwrap! (map-get? projects { project-id: project-id }) err-project-not-found))
        )
        (asserts! (is-eq tx-sender (get operator project)) err-not-authorized)
        (map-set projects
            { project-id: project-id }
            (merge project { is-active: false })
        )
        (ok true)
    )
)

;; Admin: Authorize an operator
(define-public (authorize-operator (operator principal))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (ok (map-set authorized-operators { operator: operator } { authorized: true }))
    )
)

;; Admin: Revoke operator authorization
(define-public (revoke-operator (operator principal))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (ok (map-set authorized-operators { operator: operator } { authorized: false }))
    )
)

;; Admin: Authorize a verifier
(define-public (authorize-verifier (verifier principal))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (ok (map-set authorized-verifiers { verifier: verifier } { authorized: true }))
    )
)

;; Admin: Revoke verifier authorization
(define-public (revoke-verifier (verifier principal))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (ok (map-set authorized-verifiers { verifier: verifier } { authorized: false }))
    )
)

;; Admin: Pause contract
(define-public (pause-contract)
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (ok (var-set paused true))
    )
)

;; Admin: Unpause contract
(define-public (unpause-contract)
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (ok (var-set paused false))
    )
)

;; read only functions
;;

;; Get carbon credit balance
(define-read-only (get-balance (account principal))
    (ok (ft-get-balance carbon-credit account))
)

;; Get total supply of carbon credits
(define-read-only (get-total-supply)
    (ok (ft-get-supply carbon-credit))
)

;; Get total carbon removed globally
(define-read-only (get-total-carbon-removed)
    (ok (var-get total-carbon-removed))
)

;; Get project details
(define-read-only (get-project (project-id uint))
    (ok (map-get? projects { project-id: project-id }))
)

;; Get verified removal batch details
(define-read-only (get-removal-batch (project-id uint) (batch-id uint))
    (ok (map-get? verified-removals { project-id: project-id, batch-id: batch-id }))
)

;; Check if operator is authorized
(define-read-only (is-authorized-operator (operator principal))
    (default-to false (get authorized (map-get? authorized-operators { operator: operator })))
)

;; Check if verifier is authorized
(define-read-only (is-authorized-verifier (verifier principal))
    (default-to false (get authorized (map-get? authorized-verifiers { verifier: verifier })))
)

;; Check if contract is paused
(define-read-only (is-paused)
    (ok (var-get paused))
)

;; Get contract owner
(define-read-only (get-contract-owner)
    (ok contract-owner)
)

;; Get current project nonce
(define-read-only (get-project-nonce)
    (ok (var-get project-nonce))
)

;; private functions
;;

;; Token URI for metadata (optional)
(define-read-only (get-token-uri)
    (ok (some u"https://carbonvault.io/metadata"))
)
