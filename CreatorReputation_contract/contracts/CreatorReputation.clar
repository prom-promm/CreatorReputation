;; title: CreatorReputation
;; version: 1.0.0
;; summary: Content creator reputation oracle measuring engagement authenticity, content quality, and audience retention
;; description: A decentralized oracle system for tracking and scoring content creator reputation with network effect multipliers

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-invalid-score (err u103))
(define-constant err-unauthorized (err u104))
(define-constant err-invalid-multiplier (err u105))

;; Score boundaries
(define-constant min-score u0)
(define-constant max-score u100)
(define-constant initial-reputation u50)

;; Network effect tiers
(define-constant tier-bronze u1)
(define-constant tier-silver u2)
(define-constant tier-gold u3)
(define-constant tier-platinum u4)

;; Data Variables
(define-data-var oracle-operators (list 10 principal) (list))
(define-data-var min-network-size uint u10)
(define-data-var base-multiplier uint u100) ;; 100 = 1.0x multiplier

;; Data Maps

;; Creator profile storing reputation metrics
(define-map creator-profiles
    principal
    {
        engagement-score: uint,
        quality-score: uint,
        retention-score: uint,
        total-reputation: uint,
        network-size: uint,
        tier: uint,
        last-updated: uint,
        is-active: bool
    }
)

;; Content submissions for quality tracking
(define-map content-submissions
    { creator: principal, content-id: uint }
    {
        engagement-authenticity: uint,
        quality-rating: uint,
        retention-rate: uint,
        timestamp: uint,
        verified: bool
    }
)

;; Creator network connections for network effect calculation
(define-map creator-network
    principal
    { connections: (list 100 principal), connection-count: uint }
)

;; Reputation history for transparency
(define-map reputation-history
    { creator: principal, block-height: uint }
    { reputation: uint, timestamp: uint }
)

;; Content ID counter per creator
(define-map content-counters principal uint)

;; Private Functions

;; Calculate composite reputation score with weighted averages
(define-private (calculate-reputation (engagement uint) (quality uint) (retention uint))
    (let
        (
            ;; Weighted: 40% engagement, 35% quality, 25% retention
            (weighted-engagement (/ (* engagement u40) u100))
            (weighted-quality (/ (* quality u35) u100))
            (weighted-retention (/ (* retention u25) u100))
        )
        (+ weighted-engagement (+ weighted-quality weighted-retention))
    )
)

;; Calculate network effect multiplier based on connections
(define-private (calculate-network-multiplier (network-size uint))
    (if (>= network-size u100)
        u150  ;; 1.5x for 100+ connections
        (if (>= network-size u50)
            u130  ;; 1.3x for 50-99 connections
            (if (>= network-size u20)
                u115  ;; 1.15x for 20-49 connections
                u100  ;; 1.0x base multiplier
            )
        )
    )
)

;; Determine tier based on reputation score
(define-private (get-tier-from-reputation (reputation uint))
    (if (>= reputation u80)
        tier-platinum
        (if (>= reputation u60)
            tier-gold
            (if (>= reputation u40)
                tier-silver
                tier-bronze
            )
        )
    )
)

;; Apply network effect to reputation score
(define-private (apply-network-effect (base-reputation uint) (multiplier uint))
    (let
        (
            (boosted-score (/ (* base-reputation multiplier) u100))
        )
        (if (> boosted-score max-score)
            max-score
            boosted-score
        )
    )
)

;; Validate score is within bounds
(define-private (is-valid-score (score uint))
    (and (>= score min-score) (<= score max-score))
)

;; Check if caller is an authorized oracle operator
(define-private (is-oracle-operator (caller principal))
    (or
        (is-eq caller contract-owner)
        (is-some (index-of (var-get oracle-operators) caller))
    )
)

;; Public Functions

;; Register a new creator profile
(define-public (register-creator)
    (let
        (
            (creator tx-sender)
        )
        (asserts! (is-none (map-get? creator-profiles creator)) err-already-exists)
        (map-set creator-profiles creator {
            engagement-score: initial-reputation,
            quality-score: initial-reputation,
            retention-score: initial-reputation,
            total-reputation: initial-reputation,
            network-size: u0,
            tier: tier-bronze,
            last-updated: stacks-block-height,
            is-active: true
        })
        (map-set creator-network creator {
            connections: (list),
            connection-count: u0
        })
        (map-set content-counters creator u0)
        (ok true)
    )
)

;; Submit content metrics (oracle operators only)
(define-public (submit-content-metrics
    (creator principal)
    (engagement-authenticity uint)
    (quality-rating uint)
    (retention-rate uint))
    (let
        (
            (profile (unwrap! (map-get? creator-profiles creator) err-not-found))
            (content-id (default-to u0 (map-get? content-counters creator)))
            (new-content-id (+ content-id u1))
        )
        (asserts! (is-oracle-operator tx-sender) err-unauthorized)
        (asserts! (is-valid-score engagement-authenticity) err-invalid-score)
        (asserts! (is-valid-score quality-rating) err-invalid-score)
        (asserts! (is-valid-score retention-rate) err-invalid-score)

        ;; Store content submission
        (map-set content-submissions
            { creator: creator, content-id: new-content-id }
            {
                engagement-authenticity: engagement-authenticity,
                quality-rating: quality-rating,
                retention-rate: retention-rate,
                timestamp: stacks-block-height,
                verified: true
            }
        )

        ;; Update content counter
        (map-set content-counters creator new-content-id)

        ;; Update creator profile scores (moving average)
        (let
            (
                (new-engagement (/ (+ (get engagement-score profile) engagement-authenticity) u2))
                (new-quality (/ (+ (get quality-score profile) quality-rating) u2))
                (new-retention (/ (+ (get retention-score profile) retention-rate) u2))
                (base-reputation (calculate-reputation new-engagement new-quality new-retention))
                (network-multiplier (calculate-network-multiplier (get network-size profile)))
                (final-reputation (apply-network-effect base-reputation network-multiplier))
                (new-tier (get-tier-from-reputation final-reputation))
            )
            (map-set creator-profiles creator (merge profile {
                engagement-score: new-engagement,
                quality-score: new-quality,
                retention-score: new-retention,
                total-reputation: final-reputation,
                tier: new-tier,
                last-updated: stacks-block-height
            }))

            ;; Record reputation history
            (map-set reputation-history
                { creator: creator, block-height: stacks-block-height }
                { reputation: final-reputation, timestamp: stacks-block-height }
            )

            (ok final-reputation)
        )
    )
)

;; Add a connection to creator's network
(define-public (add-network-connection (connection principal))
    (let
        (
            (creator tx-sender)
            (profile (unwrap! (map-get? creator-profiles creator) err-not-found))
            (network (unwrap! (map-get? creator-network creator) err-not-found))
            (current-connections (get connections network))
            (current-count (get connection-count network))
        )
        (asserts! (get is-active profile) err-unauthorized)
        (asserts! (is-some (map-get? creator-profiles connection)) err-not-found)

        ;; Add connection if not already in list
        (if (is-none (index-of current-connections connection))
            (let
                (
                    (new-connections (unwrap! (as-max-len? (append current-connections connection) u100) err-invalid-multiplier))
                    (new-count (+ current-count u1))
                    (network-multiplier (calculate-network-multiplier new-count))
                    (base-reputation (calculate-reputation
                        (get engagement-score profile)
                        (get quality-score profile)
                        (get retention-score profile)))
                    (final-reputation (apply-network-effect base-reputation network-multiplier))
                )
                (map-set creator-network creator {
                    connections: new-connections,
                    connection-count: new-count
                })
                (map-set creator-profiles creator (merge profile {
                    network-size: new-count,
                    total-reputation: final-reputation,
                    tier: (get-tier-from-reputation final-reputation),
                    last-updated: stacks-block-height
                }))
                (ok true)
            )
            (ok false) ;; Connection already exists
        )
    )
)

;; Update creator active status
(define-public (set-creator-status (creator principal) (active bool))
    (let
        (
            (profile (unwrap! (map-get? creator-profiles creator) err-not-found))
        )
        (asserts! (or (is-eq tx-sender creator) (is-oracle-operator tx-sender)) err-unauthorized)
        (map-set creator-profiles creator (merge profile { is-active: active }))
        (ok true)
    )
)

;; Add oracle operator (owner only)
(define-public (add-oracle-operator (operator principal))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (var-set oracle-operators (unwrap! (as-max-len? (append (var-get oracle-operators) operator) u10) err-invalid-multiplier))
        (ok true)
    )
)

;; Update base multiplier (owner only)
(define-public (set-base-multiplier (multiplier uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (>= multiplier u50) err-invalid-multiplier) ;; Min 0.5x
        (asserts! (<= multiplier u200) err-invalid-multiplier) ;; Max 2.0x
        (var-set base-multiplier multiplier)
        (ok true)
    )
)

;; Read-Only Functions

;; Get creator profile
(define-read-only (get-creator-profile (creator principal))
    (ok (map-get? creator-profiles creator))
)

;; Get creator reputation score
(define-read-only (get-reputation (creator principal))
    (ok (get total-reputation (default-to
        { engagement-score: u0, quality-score: u0, retention-score: u0,
          total-reputation: u0, network-size: u0, tier: u0,
          last-updated: u0, is-active: false }
        (map-get? creator-profiles creator)
    )))
)

;; Get creator tier
(define-read-only (get-creator-tier (creator principal))
    (ok (get tier (default-to
        { engagement-score: u0, quality-score: u0, retention-score: u0,
          total-reputation: u0, network-size: u0, tier: u0,
          last-updated: u0, is-active: false }
        (map-get? creator-profiles creator)
    )))
)

;; Get content submission details
(define-read-only (get-content-submission (creator principal) (content-id uint))
    (ok (map-get? content-submissions { creator: creator, content-id: content-id }))
)

;; Get creator network size
(define-read-only (get-network-size (creator principal))
    (ok (get connection-count (default-to
        { connections: (list), connection-count: u0 }
        (map-get? creator-network creator)
    )))
)

;; Get reputation history
(define-read-only (get-reputation-at-block (creator principal) (block uint))
    (ok (map-get? reputation-history { creator: creator, block-height: block }))
)

;; Get current network multiplier for a creator
(define-read-only (get-current-multiplier (creator principal))
    (let
        (
            (profile (map-get? creator-profiles creator))
        )
        (match profile
            prof (ok (calculate-network-multiplier (get network-size prof)))
            (ok u100)
        )
    )
)

;; Check if address is oracle operator
(define-read-only (is-operator (address principal))
    (ok (is-oracle-operator address))
)

;; Get all oracle operators
(define-read-only (get-oracle-operators)
    (ok (var-get oracle-operators))
)
