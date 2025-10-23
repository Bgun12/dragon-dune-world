;; Dragon Dune World - Clarity Smart Contract
;; A cross-chain strategy MMO with territory management and dragon NFTs

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-insufficient-balance (err u103))
(define-constant err-unauthorized (err u104))
(define-constant err-invalid-amount (err u105))

;; Data Variables
(define-data-var total-territories uint u0)
(define-data-var total-dragons uint u0)
(define-data-var territory-maintenance-fee uint u1000000) ;; 1 SAND token (assuming 6 decimals)

;; Data Maps

;; Territory NFT tracking
(define-map territories
    { territory-id: uint }
    {
        owner: principal,
        resource-type: (string-ascii 20),
        productivity-level: uint,
        last-maintenance: uint,
        coordinates-x: uint,
        coordinates-y: uint
    }
)

;; Dragon NFT tracking
(define-map dragons
    { dragon-id: uint }
    {
        owner: principal,
        dragon-type: (string-ascii 20),
        power-level: uint,
        breeding-count: uint,
        assigned-territory: (optional uint)
    }
)

;; Player reputation system
(define-map player-reputation
    { player: principal }
    {
        combat-score: uint,
        trade-score: uint,
        community-score: uint,
        total-reputation: uint
    }
)

;; Guild membership
(define-map guild-members
    { player: principal }
    {
        guild-name: (string-ascii 30),
        join-date: uint,
        contribution-points: uint
    }
)

;; SAND token balances (simplified - in production use SIP-010)
(define-map sand-balances
    { owner: principal }
    { balance: uint }
)

;; SCALE governance token balances
(define-map scale-balances
    { owner: principal }
    { balance: uint }
)

;; Read-only functions

(define-read-only (get-territory (territory-id uint))
    (map-get? territories { territory-id: territory-id })
)

(define-read-only (get-dragon (dragon-id uint))
    (map-get? dragons { dragon-id: dragon-id })
)

(define-read-only (get-player-reputation (player principal))
    (default-to 
        { combat-score: u0, trade-score: u0, community-score: u0, total-reputation: u0 }
        (map-get? player-reputation { player: player })
    )
)

(define-read-only (get-sand-balance (owner principal))
    (default-to u0 (get balance (map-get? sand-balances { owner: owner })))
)

(define-read-only (get-scale-balance (owner principal))
    (default-to u0 (get balance (map-get? scale-balances { owner: owner })))
)

(define-read-only (get-total-territories)
    (var-get total-territories)
)

(define-read-only (get-total-dragons)
    (var-get total-dragons)
)

(define-read-only (get-guild-membership (player principal))
    (map-get? guild-members { player: player })
)

;; Public functions

;; Mint a new territory NFT
(define-public (mint-territory (resource-type (string-ascii 20)) (coord-x uint) (coord-y uint))
    (let
        (
            (new-territory-id (+ (var-get total-territories) u1))
        )
        (try! (deduct-sand-balance tx-sender (var-get territory-maintenance-fee)))
        (map-set territories
            { territory-id: new-territory-id }
            {
                owner: tx-sender,
                resource-type: resource-type,
                productivity-level: u1,
                last-maintenance: block-height,
                coordinates-x: coord-x,
                coordinates-y: coord-y
            }
        )
        (var-set total-territories new-territory-id)
        (ok new-territory-id)
    )
)

;; Mint a new dragon NFT
(define-public (mint-dragon (dragon-type (string-ascii 20)))
    (let
        (
            (new-dragon-id (+ (var-get total-dragons) u1))
            (mint-cost u5000000) ;; 5 SAND tokens
        )
        (try! (deduct-sand-balance tx-sender mint-cost))
        (map-set dragons
            { dragon-id: new-dragon-id }
            {
                owner: tx-sender,
                dragon-type: dragon-type,
                power-level: u1,
                breeding-count: u0,
                assigned-territory: none
            }
        )
        (var-set total-dragons new-dragon-id)
        (ok new-dragon-id)
    )
)

;; Assign dragon to territory
(define-public (assign-dragon-to-territory (dragon-id uint) (territory-id uint))
    (let
        (
            (dragon-data (unwrap! (get-dragon dragon-id) err-not-found))
            (territory-data (unwrap! (get-territory territory-id) err-not-found))
        )
        (asserts! (is-eq (get owner dragon-data) tx-sender) err-unauthorized)
        (asserts! (is-eq (get owner territory-data) tx-sender) err-unauthorized)
        (map-set dragons
            { dragon-id: dragon-id }
            (merge dragon-data { assigned-territory: (some territory-id) })
        )
        (ok true)
    )
)

;; Update player reputation
(define-public (update-reputation (combat uint) (trade uint) (community uint))
    (let
        (
            (current-rep (get-player-reputation tx-sender))
            (new-combat (+ (get combat-score current-rep) combat))
            (new-trade (+ (get trade-score current-rep) trade))
            (new-community (+ (get community-score current-rep) community))
            (new-total (+ (+ new-combat new-trade) new-community))
        )
        (map-set player-reputation
            { player: tx-sender }
            {
                combat-score: new-combat,
                trade-score: new-trade,
                community-score: new-community,
                total-reputation: new-total
            }
        )
        (ok new-total)
    )
)

;; Join a guild
(define-public (join-guild (guild-name (string-ascii 30)))
    (begin
        (map-set guild-members
            { player: tx-sender }
            {
                guild-name: guild-name,
                join-date: block-height,
                contribution-points: u0
            }
        )
        (ok true)
    )
)

;; Maintain territory (pay fee and update timestamp)
(define-public (maintain-territory (territory-id uint))
    (let
        (
            (territory-data (unwrap! (get-territory territory-id) err-not-found))
        )
        (asserts! (is-eq (get owner territory-data) tx-sender) err-unauthorized)
        (try! (deduct-sand-balance tx-sender (var-get territory-maintenance-fee)))
        (map-set territories
            { territory-id: territory-id }
            (merge territory-data { last-maintenance: block-height })
        )
        (ok true)
    )
)

;; Transfer SAND tokens
(define-public (transfer-sand (amount uint) (recipient principal))
    (begin
        (asserts! (> amount u0) err-invalid-amount)
        (try! (deduct-sand-balance tx-sender amount))
        (unwrap-panic (add-sand-balance recipient amount))
        (ok true)
    )
)

;; Transfer SCALE tokens
(define-public (transfer-scale (amount uint) (recipient principal))
    (begin
        (asserts! (> amount u0) err-invalid-amount)
        (try! (deduct-scale-balance tx-sender amount))
        (unwrap-panic (add-scale-balance recipient amount))
        (ok true)
    )
)

;; Reward players (only contract owner)
(define-public (reward-player (player principal) (sand-amount uint) (scale-amount uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (unwrap-panic (add-sand-balance player sand-amount))
        (unwrap-panic (add-scale-balance player scale-amount))
        (ok true)
    )
)

;; Private functions

(define-private (deduct-sand-balance (owner principal) (amount uint))
    (let
        (
            (current-balance (get-sand-balance owner))
        )
        (asserts! (>= current-balance amount) err-insufficient-balance)
        (map-set sand-balances
            { owner: owner }
            { balance: (- current-balance amount) }
        )
        (ok true)
    )
)

(define-private (add-sand-balance (owner principal) (amount uint))
    (let
        (
            (current-balance (get-sand-balance owner))
        )
        (begin
            (map-set sand-balances
                { owner: owner }
                { balance: (+ current-balance amount) }
            )
            (ok true)
        )
    )
)

(define-private (deduct-scale-balance (owner principal) (amount uint))
    (let
        (
            (current-balance (get-scale-balance owner))
        )
        (asserts! (>= current-balance amount) err-insufficient-balance)
        (map-set scale-balances
            { owner: owner }
            { balance: (- current-balance amount) }
        )
        (ok true)
    )
)

(define-private (add-scale-balance (owner principal) (amount uint))
    (let
        (
            (current-balance (get-scale-balance owner))
        )
        (begin
            (map-set scale-balances
                { owner: owner }
                { balance: (+ current-balance amount) }
            )
            (ok true)
        )
    )
)

;; Initialize contract owner balances
(map-set sand-balances { owner: contract-owner } { balance: u1000000000000 })
(map-set scale-balances { owner: contract-owner } { balance: u1000000000000 })
