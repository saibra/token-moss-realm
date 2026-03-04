;; Token Moss Realm - Core Smart Contract

;; Covers:
;;   - $SPORE fungible token
;;   - $REALM governance token
;;   - Plot NFT (land parcel) minting and management
;;   - Biodiversity / ecosystem state per plot
;;   - Governance voting on realm-wide policies
;;   - Carbon offset marketplace (list / purchase offsets)

;; ============================================================
;; TRAITS
;; ============================================================

(define-trait sip-010-trait
  (
    (transfer        (uint principal principal (optional (buff 34))) (response bool uint))
    (get-name        ()                                              (response (string-ascii 32) uint))
    (get-symbol      ()                                              (response (string-ascii 32) uint))
    (get-decimals    ()                                              (response uint uint))
    (get-balance     (principal)                                     (response uint uint))
    (get-total-supply ()                                             (response uint uint))
    (get-token-uri   ()                                              (response (optional (string-utf8 256)) uint))
  )
)

;; ============================================================
;; CONSTANTS
;; ============================================================

(define-constant CONTRACT-OWNER tx-sender)

(define-constant ERR-NOT-OWNER          (err u100))
(define-constant ERR-NOT-PLOT-OWNER     (err u101))
(define-constant ERR-PLOT-NOT-FOUND     (err u102))
(define-constant ERR-ALREADY-MINTED     (err u103))
(define-constant ERR-INVALID-PARAM      (err u104))
(define-constant ERR-INSUFFICIENT-BAL  (err u105))
(define-constant ERR-PROPOSAL-NOT-FOUND (err u106))
(define-constant ERR-ALREADY-VOTED      (err u107))
(define-constant ERR-VOTING-CLOSED      (err u108))
(define-constant ERR-OFFSET-NOT-FOUND   (err u109))
(define-constant ERR-OFFSET-SOLD        (err u110))

;; Biodiversity score bounds (0 - 100)
(define-constant MAX-BIO-SCORE u100)

;; Spore reward per successful cultivation action
(define-constant SPORE-REWARD-BASE u50)

;; Voting duration in blocks (~1 week at ~10 min/block)
(define-constant VOTE-DURATION u1008)

;; Maximum plots in the realm
(define-constant MAX-PLOTS u10000)

;; ============================================================
;; FUNGIBLE TOKENS
;; ============================================================

;; $SPORE - play-to-earn token awarded for ecosystem actions
(define-fungible-token SPORE)

;; $REALM - governance token issued at plot mint
(define-fungible-token REALM)

;; ============================================================
;; NON-FUNGIBLE TOKEN  (Plot NFT)
;; ============================================================

(define-non-fungible-token moss-plot uint)

;; ============================================================
;; DATA VARS
;; ============================================================

(define-data-var last-plot-id      uint u0)
(define-data-var last-proposal-id  uint u0)
(define-data-var last-offset-id    uint u0)
(define-data-var total-spore-supply uint u0)
(define-data-var total-realm-supply uint u0)

;; ============================================================
;; DATA MAPS
;; ============================================================

;; Ecosystem state for each plot
(define-map plot-ecosystem
  { plot-id: uint }
  {
    owner:          principal,
    bio-score:      uint,     ;; 0-100 biodiversity health
    moss-species:   uint,     ;; number of distinct species
    last-cultivated: uint,    ;; block height of last action
    season:         uint,     ;; 0=spring 1=summer 2=autumn 3=winter
    rare-found:     bool
  }
)

;; Governance proposals
(define-map proposals
  { proposal-id: uint }
  {
    proposer:       principal,
    description:    (string-ascii 256),
    votes-for:      uint,
    votes-against:  uint,
    end-block:      uint,
    executed:       bool
  }
)

;; Track whether a principal has voted on a proposal
(define-map votes-cast
  { proposal-id: uint, voter: principal }
  { voted: bool }
)

;; Carbon offset listings
(define-map carbon-offsets
  { offset-id: uint }
  {
    seller:     principal,
    plot-id:    uint,
    tonnes:     uint,
    price:      uint,   ;; in microSTX
    sold:       bool
  }
)

;; ============================================================
;; SIP-010 REQUIRED FUNCTIONS  ($SPORE token)
;; ============================================================

(define-public (transfer (amount uint) (sender principal) (recipient principal) (memo (optional (buff 34))))
  (begin
    (asserts! (is-eq tx-sender sender) ERR-NOT-OWNER)
    (try! (ft-transfer? SPORE amount sender recipient))
    (ok true)
  )
)

(define-read-only (get-name)        (ok "Spore Token"))
(define-read-only (get-symbol)      (ok "SPORE"))
(define-read-only (get-decimals)    (ok u6))
(define-read-only (get-balance (who principal)) (ok (ft-get-balance SPORE who)))
(define-read-only (get-total-supply) (ok (var-get total-spore-supply)))
(define-read-only (get-token-uri)   (ok (some u"https://tokenmossrealm.io/spore-meta.json")))

;; ============================================================
;; PLOT MINTING
;; ============================================================

;; Mint a new moss-plot NFT to the caller.
;; Awards 10 $REALM governance tokens to new landowner.
(define-public (mint-plot)
  (let
    (
      (new-id (+ (var-get last-plot-id) u1))
    )
    (asserts! (< new-id MAX-PLOTS) ERR-INVALID-PARAM)
    ;; Mint the NFT
    (try! (nft-mint? moss-plot new-id tx-sender))
    ;; Initialise ecosystem state
    (map-set plot-ecosystem
      { plot-id: new-id }
      {
        owner:           tx-sender,
        bio-score:       u10,
        moss-species:    u1,
        last-cultivated: block-height,
        season:          u0,
        rare-found:      false
      }
    )
    ;; Mint 10 REALM governance tokens to the new owner
    (try! (ft-mint? REALM u10000000 tx-sender))
    (var-set total-realm-supply (+ (var-get total-realm-supply) u10000000))
    (var-set last-plot-id new-id)
    (ok new-id)
  )
)

;; ============================================================
;; ECOSYSTEM MANAGEMENT
;; ============================================================

;; Cultivate a plot: raises biodiversity score, awards $SPORE.
;; Can only be called by the plot owner.
(define-public (cultivate (plot-id uint))
  (let
    (
      (ecosystem (unwrap! (map-get? plot-ecosystem { plot-id: plot-id }) ERR-PLOT-NOT-FOUND))
      (current-score (get bio-score ecosystem))
      (new-score (if (>= current-score (- MAX-BIO-SCORE u5))
                    MAX-BIO-SCORE
                    (+ current-score u5)))
      (reward (calculate-spore-reward current-score))
    )
    (asserts! (is-eq tx-sender (get owner ecosystem)) ERR-NOT-PLOT-OWNER)
    ;; Update ecosystem
    (map-set plot-ecosystem
      { plot-id: plot-id }
      (merge ecosystem {
        bio-score:       new-score,
        last-cultivated: block-height
      })
    )
    ;; Award SPORE tokens
    (try! (ft-mint? SPORE reward tx-sender))
    (var-set total-spore-supply (+ (var-get total-spore-supply) reward))
    (ok reward)
  )
)

;; Discover a rare species on a plot (one-time event per plot).
;; Awards a bonus 200 $SPORE.
(define-public (discover-rare-species (plot-id uint))
  (let
    (
      (ecosystem (unwrap! (map-get? plot-ecosystem { plot-id: plot-id }) ERR-PLOT-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (get owner ecosystem)) ERR-NOT-PLOT-OWNER)
    (asserts! (not (get rare-found ecosystem)) ERR-ALREADY-MINTED)
    (map-set plot-ecosystem
      { plot-id: plot-id }
      (merge ecosystem { rare-found: true, moss-species: (+ (get moss-species ecosystem) u1) })
    )
    (try! (ft-mint? SPORE u200000000 tx-sender))
    (var-set total-spore-supply (+ (var-get total-spore-supply) u200000000))
    (ok true)
  )
)

;; Cross-plot pollination: two neighbouring plot owners collaborate.
;; Both plots gain +3 bio-score; each owner earns 30 $SPORE.
(define-public (cross-pollinate (plot-a uint) (plot-b uint))
  (let
    (
      (eco-a (unwrap! (map-get? plot-ecosystem { plot-id: plot-a }) ERR-PLOT-NOT-FOUND))
      (eco-b (unwrap! (map-get? plot-ecosystem { plot-id: plot-b }) ERR-PLOT-NOT-FOUND))
      (owner-a (get owner eco-a))
      (owner-b (get owner eco-b))
    )
    (asserts! (is-eq tx-sender owner-a) ERR-NOT-PLOT-OWNER)
    (asserts! (not (is-eq owner-a owner-b)) ERR-INVALID-PARAM)
    ;; Update both plots
    (map-set plot-ecosystem { plot-id: plot-a }
      (merge eco-a {
        bio-score: (min MAX-BIO-SCORE (+ (get bio-score eco-a) u3))
      })
    )
    (map-set plot-ecosystem { plot-id: plot-b }
      (merge eco-b {
        bio-score: (min MAX-BIO-SCORE (+ (get bio-score eco-b) u3))
      })
    )
    ;; Award both owners
    (try! (ft-mint? SPORE u30000000 owner-a))
    (try! (ft-mint? SPORE u30000000 owner-b))
    (var-set total-spore-supply (+ (var-get total-spore-supply) u60000000))
    (ok true)
  )
)

;; Advance a plot's season (0->1->2->3->0).
;; Can be called by anyone; simulates realm-wide seasonal cycles.
(define-public (advance-season (plot-id uint))
  (let
    (
      (ecosystem (unwrap! (map-get? plot-ecosystem { plot-id: plot-id }) ERR-PLOT-NOT-FOUND))
      (next-season (mod (+ (get season ecosystem) u1) u4))
    )
    (map-set plot-ecosystem { plot-id: plot-id }
      (merge ecosystem { season: next-season })
    )
    (ok next-season)
  )
)

;; ============================================================
;; GOVERNANCE
;; ============================================================

;; Create a realm-wide policy proposal.
;; Requires caller to hold at least 1 $REALM token.
(define-public (create-proposal (description (string-ascii 256)))
  (let
    (
      (new-id (+ (var-get last-proposal-id) u1))
      (realm-bal (ft-get-balance REALM tx-sender))
    )
    (asserts! (> realm-bal u0) ERR-INSUFFICIENT-BAL)
    (map-set proposals
      { proposal-id: new-id }
      {
        proposer:      tx-sender,
        description:   description,
        votes-for:     u0,
        votes-against: u0,
        end-block:     (+ block-height VOTE-DURATION),
        executed:      false
      }
    )
    (var-set last-proposal-id new-id)
    (ok new-id)
  )
)

;; Vote on a proposal.
;; Voting power equals the caller's $REALM balance (stewardship-weighted).
(define-public (vote (proposal-id uint) (in-favour bool))
  (let
    (
      (proposal (unwrap! (map-get? proposals { proposal-id: proposal-id }) ERR-PROPOSAL-NOT-FOUND))
      (power (ft-get-balance REALM tx-sender))
      (already-voted (default-to { voted: false } (map-get? votes-cast { proposal-id: proposal-id, voter: tx-sender })))
    )
    (asserts! (<= block-height (get end-block proposal)) ERR-VOTING-CLOSED)
    (asserts! (not (get voted already-voted)) ERR-ALREADY-VOTED)
    (asserts! (> power u0) ERR-INSUFFICIENT-BAL)
    (map-set votes-cast { proposal-id: proposal-id, voter: tx-sender } { voted: true })
    (if in-favour
      (map-set proposals { proposal-id: proposal-id }
        (merge proposal { votes-for: (+ (get votes-for proposal) power) })
      )
      (map-set proposals { proposal-id: proposal-id }
        (merge proposal { votes-against: (+ (get votes-against proposal) power) })
      )
    )
    (ok true)
  )
)

;; ============================================================
;; CARBON OFFSET MARKETPLACE
;; ============================================================

;; List a carbon offset derived from a high-biodiversity plot.
;; Requires bio-score >= 80 to qualify.
(define-public (list-carbon-offset (plot-id uint) (tonnes uint) (price uint))
  (let
    (
      (ecosystem (unwrap! (map-get? plot-ecosystem { plot-id: plot-id }) ERR-PLOT-NOT-FOUND))
      (new-id (+ (var-get last-offset-id) u1))
    )
    (asserts! (is-eq tx-sender (get owner ecosystem)) ERR-NOT-PLOT-OWNER)
    (asserts! (>= (get bio-score ecosystem) u80) ERR-INVALID-PARAM)
    (asserts! (> tonnes u0) ERR-INVALID-PARAM)
    (asserts! (> price u0) ERR-INVALID-PARAM)
    (map-set carbon-offsets
      { offset-id: new-id }
      {
        seller:  tx-sender,
        plot-id: plot-id,
        tonnes:  tonnes,
        price:   price,
        sold:    false
      }
    )
    (var-set last-offset-id new-id)
    (ok new-id)
  )
)

;; Purchase a listed carbon offset with STX.
(define-public (buy-carbon-offset (offset-id uint))
  (let
    (
      (offset (unwrap! (map-get? carbon-offsets { offset-id: offset-id }) ERR-OFFSET-NOT-FOUND))
    )
    (asserts! (not (get sold offset)) ERR-OFFSET-SOLD)
    ;; Transfer STX from buyer to seller
    (try! (stx-transfer? (get price offset) tx-sender (get seller offset)))
    ;; Mark as sold
    (map-set carbon-offsets { offset-id: offset-id }
      (merge offset { sold: true })
    )
    (ok true)
  )
)

;; ============================================================
;; READ-ONLY HELPERS
;; ============================================================

(define-read-only (get-plot-ecosystem (plot-id uint))
  (map-get? plot-ecosystem { plot-id: plot-id })
)

(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals { proposal-id: proposal-id })
)

(define-read-only (get-carbon-offset (offset-id uint))
  (map-get? carbon-offsets { offset-id: offset-id })
)

(define-read-only (get-plot-owner (plot-id uint))
  (nft-get-owner? moss-plot plot-id)
)

(define-read-only (get-realm-balance (who principal))
  (ok (ft-get-balance REALM who))
)

;; ============================================================
;; PRIVATE HELPERS
;; ============================================================

;; Spore reward scales with current biodiversity score.
(define-private (calculate-spore-reward (score uint))
  (* SPORE-REWARD-BASE (+ u1 (/ score u20)))
)

(define-private (min (a uint) (b uint))
  (if (<= a b) a b)
)
