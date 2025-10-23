;; claims-adjuster-bot.clar
;; Automated insurance claims processing with parametric triggers and IoT data verification

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-already-exists (err u104))
(define-constant err-invalid-status (err u105))
(define-constant err-insufficient-balance (err u106))
(define-constant err-expired (err u107))
(define-constant err-invalid-threshold (err u108))
(define-constant err-claim-pending (err u109))
(define-constant err-already-processed (err u110))
(define-constant err-invalid-oracle (err u111))
(define-constant err-appeal-window-closed (err u112))

;; Data Variables
(define-data-var policy-nonce uint u0)
(define-data-var claim-nonce uint u0)
(define-data-var oracle-nonce uint u0)
(define-data-var appeal-window uint u1440) ;; ~10 days in blocks
(define-data-var max-claim-amount uint u1000000000000) ;; 1M STX
(define-data-var platform-fee-rate uint u100) ;; 1% (basis points)

;; Data Maps
(define-map Policies
    { policy-id: uint }
    {
        policyholder: principal,
        coverage-type: (string-ascii 50),
        coverage-amount: uint,
        premium: uint,
        deductible: uint,
        start-block: uint,
        end-block: uint,
        parametric-threshold: uint,
        status: (string-ascii 20),
        iot-device-id: (string-ascii 100),
        metadata: (string-ascii 256)
    }
)

(define-map Claims
    { claim-id: uint }
    {
        policy-id: uint,
        claimant: principal,
        claim-amount: uint,
        claim-type: (string-ascii 50),
        event-data: (string-ascii 256),
        event-timestamp: uint,
        oracle-reading: uint,
        threshold-met: bool,
        status: (string-ascii 20),
        processed-block: uint,
        payout-amount: uint,
        appeal-count: uint,
        metadata: (string-ascii 256)
    }
)

(define-map OracleData
    { oracle-id: uint }
    {
        data-source: (string-ascii 100),
        data-type: (string-ascii 50),
        reading-value: uint,
        timestamp: uint,
        verified: bool,
        verifier: principal,
        metadata: (string-ascii 256)
    }
)

(define-map Appeals
    { appeal-id: uint }
    {
        claim-id: uint,
        appellant: principal,
        reason: (string-ascii 500),
        submitted-block: uint,
        status: (string-ascii 20),
        resolution: (string-ascii 500),
        resolved-block: uint,
        resolver: (optional principal)
    }
)

(define-map UserPolicies
    { user: principal }
    { policy-ids: (list 100 uint) }
)

(define-map UserClaims
    { user: principal }
    { claim-ids: (list 100 uint) }
)

(define-map OracleProviders
    { provider: principal }
    {
        authorized: bool,
        data-types: (list 10 (string-ascii 50)),
        reputation-score: uint,
        total-reports: uint
    }
)

(define-map PolicyPayouts
    { policy-id: uint }
    {
        total-paid: uint,
        claim-count: uint,
        last-payout-block: uint
    }
)

;; Private Functions
(define-private (is-policy-active (policy-id uint))
    (match (map-get? Policies { policy-id: policy-id })
        policy (and 
                (is-eq (get status policy) "active")
                (>= block-height (get start-block policy))
                (<= block-height (get end-block policy)))
        false
    )
)

(define-private (is-authorized-oracle (provider principal))
    (match (map-get? OracleProviders { provider: provider })
        oracle-data (get authorized oracle-data)
        false
    )
)

(define-private (calculate-payout (claim-amount uint) (deductible uint) (coverage-amount uint))
    (let
        (
            (after-deductible (if (> claim-amount deductible)
                                  (- claim-amount deductible)
                                  u0))
            (capped-amount (if (> after-deductible coverage-amount)
                               coverage-amount
                               after-deductible))
        )
        capped-amount
    )
)

(define-private (calculate-platform-fee (amount uint))
    (/ (* amount (var-get platform-fee-rate)) u10000)
)

(define-private (add-policy-to-user (user principal) (policy-id uint))
    (let
        (
            (current-policies (default-to { policy-ids: (list ) }
                (map-get? UserPolicies { user: user })))
            (updated-list (unwrap-panic (as-max-len? 
                (append (get policy-ids current-policies) policy-id) u100)))
        )
        (map-set UserPolicies { user: user } { policy-ids: updated-list })
    )
)

(define-private (add-claim-to-user (user principal) (claim-id uint))
    (let
        (
            (current-claims (default-to { claim-ids: (list ) }
                (map-get? UserClaims { user: user })))
            (updated-list (unwrap-panic (as-max-len? 
                (append (get claim-ids current-claims) claim-id) u100)))
        )
        (map-set UserClaims { user: user } { claim-ids: updated-list })
    )
)

(define-private (update-payout-stats (policy-id uint) (payout-amount uint))
    (let
        (
            (current-stats (default-to 
                { total-paid: u0, claim-count: u0, last-payout-block: u0 }
                (map-get? PolicyPayouts { policy-id: policy-id })))
            (new-total (+ (get total-paid current-stats) payout-amount))
            (new-count (+ (get claim-count current-stats) u1))
        )
        (map-set PolicyPayouts 
            { policy-id: policy-id }
            {
                total-paid: new-total,
                claim-count: new-count,
                last-payout-block: block-height
            }
        )
    )
)

;; Public Functions

;; Create Insurance Policy
(define-public (create-policy 
    (coverage-type (string-ascii 50))
    (coverage-amount uint)
    (premium uint)
    (deductible uint)
    (duration-blocks uint)
    (parametric-threshold uint)
    (iot-device-id (string-ascii 100))
    (metadata (string-ascii 256)))
    (let
        (
            (policy-id (+ (var-get policy-nonce) u1))
            (end-block (+ block-height duration-blocks))
        )
        (asserts! (> coverage-amount u0) err-invalid-amount)
        (asserts! (> premium u0) err-invalid-amount)
        (asserts! (<= coverage-amount (var-get max-claim-amount)) err-invalid-amount)
        (asserts! (> parametric-threshold u0) err-invalid-threshold)
        
        (try! (stx-transfer? premium tx-sender (as-contract tx-sender)))
        
        (map-set Policies
            { policy-id: policy-id }
            {
                policyholder: tx-sender,
                coverage-type: coverage-type,
                coverage-amount: coverage-amount,
                premium: premium,
                deductible: deductible,
                start-block: block-height,
                end-block: end-block,
                parametric-threshold: parametric-threshold,
                status: "active",
                iot-device-id: iot-device-id,
                metadata: metadata
            }
        )
        
        (add-policy-to-user tx-sender policy-id)
        (map-set PolicyPayouts { policy-id: policy-id } 
            { total-paid: u0, claim-count: u0, last-payout-block: u0 })
        (var-set policy-nonce policy-id)
        (ok policy-id)
    )
)

;; Submit Oracle Data
(define-public (submit-oracle-data
    (data-source (string-ascii 100))
    (data-type (string-ascii 50))
    (reading-value uint)
    (timestamp uint)
    (metadata (string-ascii 256)))
    (let
        (
            (oracle-id (+ (var-get oracle-nonce) u1))
        )
        (asserts! (is-authorized-oracle tx-sender) err-invalid-oracle)
        
        (map-set OracleData
            { oracle-id: oracle-id }
            {
                data-source: data-source,
                data-type: data-type,
                reading-value: reading-value,
                timestamp: timestamp,
                verified: true,
                verifier: tx-sender,
                metadata: metadata
            }
        )
        
        (var-set oracle-nonce oracle-id)
        (ok oracle-id)
    )
)

;; File Claim
(define-public (file-claim
    (policy-id uint)
    (claim-amount uint)
    (claim-type (string-ascii 50))
    (event-data (string-ascii 256))
    (event-timestamp uint)
    (oracle-id uint)
    (metadata (string-ascii 256)))
    (let
        (
            (claim-id (+ (var-get claim-nonce) u1))
            (policy (unwrap! (map-get? Policies { policy-id: policy-id }) err-not-found))
            (oracle-reading-data (unwrap! (map-get? OracleData { oracle-id: oracle-id }) err-not-found))
            (oracle-reading (get reading-value oracle-reading-data))
            (threshold (get parametric-threshold policy))
            (threshold-met (>= oracle-reading threshold))
        )
        (asserts! (is-eq tx-sender (get policyholder policy)) err-unauthorized)
        (asserts! (is-policy-active policy-id) err-invalid-status)
        (asserts! (> claim-amount u0) err-invalid-amount)
        (asserts! (get verified oracle-reading-data) err-invalid-oracle)
        
        (map-set Claims
            { claim-id: claim-id }
            {
                policy-id: policy-id,
                claimant: tx-sender,
                claim-amount: claim-amount,
                claim-type: claim-type,
                event-data: event-data,
                event-timestamp: event-timestamp,
                oracle-reading: oracle-reading,
                threshold-met: threshold-met,
                status: "pending",
                processed-block: u0,
                payout-amount: u0,
                appeal-count: u0,
                metadata: metadata
            }
        )
        
        (add-claim-to-user tx-sender claim-id)
        (var-set claim-nonce claim-id)
        (ok claim-id)
    )
)

;; Process Claim Automatically
(define-public (process-claim (claim-id uint))
    (let
        (
            (claim (unwrap! (map-get? Claims { claim-id: claim-id }) err-not-found))
            (policy (unwrap! (map-get? Policies { policy-id: (get policy-id claim) }) err-not-found))
            (coverage-amount (get coverage-amount policy))
            (deductible (get deductible policy))
            (threshold-met (get threshold-met claim))
            (payout (if threshold-met
                       (calculate-payout (get claim-amount claim) deductible coverage-amount)
                       u0))
            (platform-fee (calculate-platform-fee payout))
            (net-payout (- payout platform-fee))
        )
        (asserts! (is-eq (get status claim) "pending") err-already-processed)
        (asserts! (or (is-eq tx-sender contract-owner) 
                      (is-eq tx-sender (get claimant claim))) err-unauthorized)
        
        (if (and threshold-met (> net-payout u0))
            (begin
                (try! (as-contract (stx-transfer? net-payout tx-sender (get claimant claim))))
                (map-set Claims
                    { claim-id: claim-id }
                    (merge claim {
                        status: "approved",
                        processed-block: block-height,
                        payout-amount: net-payout
                    })
                )
                (update-payout-stats (get policy-id claim) net-payout)
                (ok { approved: true, payout: net-payout })
            )
            (begin
                (map-set Claims
                    { claim-id: claim-id }
                    (merge claim {
                        status: "rejected",
                        processed-block: block-height,
                        payout-amount: u0
                    })
                )
                (ok { approved: false, payout: u0 })
            )
        )
    )
)

;; File Appeal
(define-public (file-appeal
    (claim-id uint)
    (reason (string-ascii 500)))
    (let
        (
            (claim (unwrap! (map-get? Claims { claim-id: claim-id }) err-not-found))
            (appeal-id claim-id)
            (processed-block (get processed-block claim))
            (appeal-deadline (+ processed-block (var-get appeal-window)))
        )
        (asserts! (is-eq tx-sender (get claimant claim)) err-unauthorized)
        (asserts! (is-eq (get status claim) "rejected") err-invalid-status)
        (asserts! (<= block-height appeal-deadline) err-appeal-window-closed)
        
        (map-set Appeals
            { appeal-id: appeal-id }
            {
                claim-id: claim-id,
                appellant: tx-sender,
                reason: reason,
                submitted-block: block-height,
                status: "pending",
                resolution: "",
                resolved-block: u0,
                resolver: none
            }
        )
        
        (map-set Claims
            { claim-id: claim-id }
            (merge claim {
                appeal-count: (+ (get appeal-count claim) u1),
                status: "under-appeal"
            })
        )
        
        (ok appeal-id)
    )
)

;; Resolve Appeal
(define-public (resolve-appeal
    (appeal-id uint)
    (approved bool)
    (resolution (string-ascii 500)))
    (let
        (
            (appeal (unwrap! (map-get? Appeals { appeal-id: appeal-id }) err-not-found))
            (claim-id (get claim-id appeal))
            (claim (unwrap! (map-get? Claims { claim-id: claim-id }) err-not-found))
            (policy (unwrap! (map-get? Policies { policy-id: (get policy-id claim) }) err-not-found))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (is-eq (get status appeal) "pending") err-already-processed)
        
        (map-set Appeals
            { appeal-id: appeal-id }
            (merge appeal {
                status: (if approved "approved" "rejected"),
                resolution: resolution,
                resolved-block: block-height,
                resolver: (some tx-sender)
            })
        )
        
        (if approved
            (let
                (
                    (coverage-amount (get coverage-amount policy))
                    (deductible (get deductible policy))
                    (payout (calculate-payout (get claim-amount claim) deductible coverage-amount))
                    (platform-fee (calculate-platform-fee payout))
                    (net-payout (- payout platform-fee))
                )
                (try! (as-contract (stx-transfer? net-payout tx-sender (get claimant claim))))
                (map-set Claims
                    { claim-id: claim-id }
                    (merge claim {
                        status: "approved",
                        payout-amount: net-payout
                    })
                )
                (update-payout-stats (get policy-id claim) net-payout)
                (ok { approved: true, payout: net-payout })
            )
            (begin
                (map-set Claims
                    { claim-id: claim-id }
                    (merge claim { status: "rejected" })
                )
                (ok { approved: false, payout: u0 })
            )
        )
    )
)

;; Update Policy Status
(define-public (update-policy-status (policy-id uint) (new-status (string-ascii 20)))
    (let
        (
            (policy (unwrap! (map-get? Policies { policy-id: policy-id }) err-not-found))
        )
        (asserts! (or (is-eq tx-sender contract-owner) 
                      (is-eq tx-sender (get policyholder policy))) err-unauthorized)
        
        (map-set Policies
            { policy-id: policy-id }
            (merge policy { status: new-status })
        )
        (ok true)
    )
)

;; Authorize Oracle Provider
(define-public (authorize-oracle 
    (provider principal)
    (data-types (list 10 (string-ascii 50))))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        (map-set OracleProviders
            { provider: provider }
            {
                authorized: true,
                data-types: data-types,
                reputation-score: u100,
                total-reports: u0
            }
        )
        (ok true)
    )
)

;; Revoke Oracle Authorization
(define-public (revoke-oracle (provider principal))
    (let
        (
            (oracle-data (unwrap! (map-get? OracleProviders { provider: provider }) err-not-found))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        (map-set OracleProviders
            { provider: provider }
            (merge oracle-data { authorized: false })
        )
        (ok true)
    )
)

;; Update Appeal Window
(define-public (set-appeal-window (new-window uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (var-set appeal-window new-window)
        (ok true)
    )
)

;; Update Platform Fee Rate
(define-public (set-platform-fee-rate (new-rate uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (<= new-rate u1000) err-invalid-amount)
        (var-set platform-fee-rate new-rate)
        (ok true)
    )
)

;; Read-only Functions

(define-read-only (get-policy (policy-id uint))
    (map-get? Policies { policy-id: policy-id })
)

(define-read-only (get-claim (claim-id uint))
    (map-get? Claims { claim-id: claim-id })
)

(define-read-only (get-oracle-data (oracle-id uint))
    (map-get? OracleData { oracle-id: oracle-id })
)

(define-read-only (get-appeal (appeal-id uint))
    (map-get? Appeals { appeal-id: appeal-id })
)

(define-read-only (get-user-policies (user principal))
    (map-get? UserPolicies { user: user })
)

(define-read-only (get-user-claims (user principal))
    (map-get? UserClaims { user: user })
)

(define-read-only (get-oracle-provider (provider principal))
    (map-get? OracleProviders { provider: provider })
)

(define-read-only (get-policy-payouts (policy-id uint))
    (map-get? PolicyPayouts { policy-id: policy-id })
)

(define-read-only (get-policy-count)
    (var-get policy-nonce)
)

(define-read-only (get-claim-count)
    (var-get claim-nonce)
)

(define-read-only (get-oracle-count)
    (var-get oracle-nonce)
)

(define-read-only (get-appeal-window)
    (var-get appeal-window)
)

(define-read-only (get-platform-fee-rate)
    (var-get platform-fee-rate)
)


;; title: claims-adjuster-bot
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

