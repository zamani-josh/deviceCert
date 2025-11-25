;; title: deviceCert
;; version: 1.0.0
;; summary: Device Design IP Token with Regulatory Approval and Manufacturing Rights
;; description: Mints device design IP tokens, links them to regulatory approval oracle data,
;; and manages intellectual property rights for manufacturing derivatives.

;; traits
;;

;; token definitions
;; Non-fungible token for device design IP
(define-non-fungible-token device-ip-token uint)

;; constants
;;
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-token-owner (err u101))
(define-constant err-token-exists (err u102))
(define-constant err-token-not-found (err u103))
(define-constant err-not-authorized (err u104))
(define-constant err-invalid-oracle (err u105))
(define-constant err-license-not-found (err u106))
(define-constant err-license-expired (err u107))
(define-constant err-license-revoked (err u108))

;; data vars
;;
(define-data-var token-id-nonce uint u0)
(define-data-var oracle-address principal contract-owner)

;; data maps
;;
;; Device IP metadata
(define-map device-ip-data
    { token-id: uint }
    {
        device-name: (string-ascii 256),
        design-hash: (buff 32),
        created-at: uint,
        regulatory-status: (string-ascii 64),
        oracle-data-hash: (buff 32),
        oracle-timestamp: uint
    }
)

;; Manufacturing licenses for derivatives
(define-map manufacturing-licenses
    { token-id: uint, licensee: principal }
    {
        granted-at: uint,
        expires-at: uint,
        royalty-percentage: uint,
        is-active: bool,
        derivative-rights: bool
    }
)

;; Regulatory approval data from oracle
(define-map regulatory-approvals
    { token-id: uint }
    {
        approval-authority: (string-ascii 128),
        approval-number: (string-ascii 128),
        approval-date: uint,
        verified-by-oracle: bool,
        oracle-signature: (buff 65)
    }
)

;; Track derivative relationships
(define-map derivative-tokens
    { derivative-id: uint }
    {
        parent-token-id: uint,
        licensee: principal,
        created-at: uint
    }
)

;; public functions
;;

;; Mint a new device IP token
(define-public (mint-device-ip
    (device-name (string-ascii 256))
    (design-hash (buff 32))
    (regulatory-status (string-ascii 64)))
    (let
        (
            (new-token-id (+ (var-get token-id-nonce) u1))
        )
        ;; Mint the NFT to the sender
        (try! (nft-mint? device-ip-token new-token-id tx-sender))

        ;; Store device IP metadata
        (map-set device-ip-data
            { token-id: new-token-id }
            {
                device-name: device-name,
                design-hash: design-hash,
                created-at: stacks-block-height,
                regulatory-status: regulatory-status,
                oracle-data-hash: 0x00,
                oracle-timestamp: u0
            }
        )

        ;; Increment nonce
        (var-set token-id-nonce new-token-id)

        (ok new-token-id)
    )
)

;; Link regulatory approval data from oracle
(define-public (link-regulatory-approval
    (token-id uint)
    (approval-authority (string-ascii 128))
    (approval-number (string-ascii 128))
    (approval-date uint)
    (oracle-data-hash (buff 32))
    (oracle-signature (buff 65)))
    (let
        (
            (token-owner (unwrap! (nft-get-owner? device-ip-token token-id) err-token-not-found))
        )
        ;; Only oracle can link regulatory data
        (asserts! (is-eq tx-sender (var-get oracle-address)) err-not-authorized)

        ;; Store regulatory approval
        (map-set regulatory-approvals
            { token-id: token-id }
            {
                approval-authority: approval-authority,
                approval-number: approval-number,
                approval-date: approval-date,
                verified-by-oracle: true,
                oracle-signature: oracle-signature
            }
        )

        ;; Update device IP data with oracle information
        (match (map-get? device-ip-data { token-id: token-id })
            device-data
            (map-set device-ip-data
                { token-id: token-id }
                (merge device-data {
                    oracle-data-hash: oracle-data-hash,
                    oracle-timestamp: stacks-block-height
                })
            )
            false
        )

        (ok true)
    )
)

;; Grant manufacturing license for derivatives
(define-public (grant-manufacturing-license
    (token-id uint)
    (licensee principal)
    (duration uint)
    (royalty-percentage uint)
    (derivative-rights bool))
    (let
        (
            (token-owner (unwrap! (nft-get-owner? device-ip-token token-id) err-token-not-found))
        )
        ;; Only token owner can grant licenses
        (asserts! (is-eq tx-sender token-owner) err-not-token-owner)

        ;; Store manufacturing license
        (map-set manufacturing-licenses
            { token-id: token-id, licensee: licensee }
            {
                granted-at: stacks-block-height,
                expires-at: (+ stacks-block-height duration),
                royalty-percentage: royalty-percentage,
                is-active: true,
                derivative-rights: derivative-rights
            }
        )

        (ok true)
    )
)

;; Revoke manufacturing license
(define-public (revoke-manufacturing-license
    (token-id uint)
    (licensee principal))
    (let
        (
            (token-owner (unwrap! (nft-get-owner? device-ip-token token-id) err-token-not-found))
            (license (unwrap! (map-get? manufacturing-licenses { token-id: token-id, licensee: licensee }) err-license-not-found))
        )
        ;; Only token owner can revoke licenses
        (asserts! (is-eq tx-sender token-owner) err-not-token-owner)

        ;; Update license to inactive
        (map-set manufacturing-licenses
            { token-id: token-id, licensee: licensee }
            (merge license { is-active: false })
        )

        (ok true)
    )
)

;; Mint derivative token (requires valid license)
(define-public (mint-derivative
    (parent-token-id uint)
    (device-name (string-ascii 256))
    (design-hash (buff 32)))
    (let
        (
            (license (unwrap! (map-get? manufacturing-licenses { token-id: parent-token-id, licensee: tx-sender }) err-license-not-found))
            (new-token-id (+ (var-get token-id-nonce) u1))
        )
        ;; Check if license is active
        (asserts! (get is-active license) err-license-revoked)

        ;; Check if license has expired
        (asserts! (< stacks-block-height (get expires-at license)) err-license-expired)

        ;; Check if derivative rights are granted
        (asserts! (get derivative-rights license) err-not-authorized)

        ;; Mint derivative token
        (try! (nft-mint? device-ip-token new-token-id tx-sender))

        ;; Store device IP metadata
        (map-set device-ip-data
            { token-id: new-token-id }
            {
                device-name: device-name,
                design-hash: design-hash,
                created-at: stacks-block-height,
                regulatory-status: "DERIVATIVE",
                oracle-data-hash: 0x00,
                oracle-timestamp: u0
            }
        )

        ;; Store derivative relationship
        (map-set derivative-tokens
            { derivative-id: new-token-id }
            {
                parent-token-id: parent-token-id,
                licensee: tx-sender,
                created-at: stacks-block-height
            }
        )

        ;; Increment nonce
        (var-set token-id-nonce new-token-id)

        (ok new-token-id)
    )
)

;; Transfer device IP token
(define-public (transfer (token-id uint) (sender principal) (recipient principal))
    (begin
        (asserts! (is-eq tx-sender sender) err-not-token-owner)
        (nft-transfer? device-ip-token token-id sender recipient)
    )
)

;; Update oracle address (contract owner only)
(define-public (set-oracle-address (new-oracle principal))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (var-set oracle-address new-oracle)
        (ok true)
    )
)

;; read only functions
;;

;; Get device IP data
(define-read-only (get-device-ip-data (token-id uint))
    (map-get? device-ip-data { token-id: token-id })
)

;; Get regulatory approval data
(define-read-only (get-regulatory-approval (token-id uint))
    (map-get? regulatory-approvals { token-id: token-id })
)

;; Get manufacturing license
(define-read-only (get-manufacturing-license (token-id uint) (licensee principal))
    (map-get? manufacturing-licenses { token-id: token-id, licensee: licensee })
)

;; Check if license is valid
(define-read-only (is-license-valid (token-id uint) (licensee principal))
    (match (map-get? manufacturing-licenses { token-id: token-id, licensee: licensee })
        license
        (and
            (get is-active license)
            (< stacks-block-height (get expires-at license))
        )
        false
    )
)

;; Get derivative token info
(define-read-only (get-derivative-info (derivative-id uint))
    (map-get? derivative-tokens { derivative-id: derivative-id })
)

;; Get token owner
(define-read-only (get-owner (token-id uint))
    (ok (nft-get-owner? device-ip-token token-id))
)

;; Get current token ID nonce
(define-read-only (get-last-token-id)
    (ok (var-get token-id-nonce))
)

;; Get oracle address
(define-read-only (get-oracle-address)
    (ok (var-get oracle-address))
)

;; private functions
;;
