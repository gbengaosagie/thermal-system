;; ThermalCraft Smart Contract

;; ============================================================
;; SIP-010 TRAIT (inline definition for local/testnet compatibility)
;; ============================================================

(define-trait sip-010-trait
  (
    (transfer (uint principal principal (optional (buff 34))) (response bool uint))
    (get-name () (response (string-ascii 32) uint))
    (get-symbol () (response (string-ascii 32) uint))
    (get-decimals () (response uint uint))
    (get-balance (principal) (response uint uint))
    (get-total-supply () (response uint uint))
    (get-token-uri () (response (optional (string-utf8 256)) uint))
  )
)

;; ============================================================
;; CONSTANTS
;; ============================================================

(define-constant CONTRACT-OWNER tx-sender)

;; Error codes
(define-constant ERR-NOT-AUTHORIZED        (err u100))
(define-constant ERR-ALREADY-REGISTERED   (err u101))
(define-constant ERR-NOT-REGISTERED       (err u102))
(define-constant ERR-INSUFFICIENT-BALANCE (err u103))
(define-constant ERR-INVALID-AMOUNT       (err u104))
(define-constant ERR-PROPOSAL-NOT-FOUND   (err u105))
(define-constant ERR-ALREADY-VOTED        (err u106))
(define-constant ERR-PROPOSAL-CLOSED      (err u107))
(define-constant ERR-STAKE-NOT-FOUND      (err u108))
(define-constant ERR-COOLDOWN-ACTIVE      (err u109))
(define-constant ERR-NFT-NOT-FOUND        (err u110))

;; Game parameters
(define-constant MAX-EFFICIENCY-SCORE     u100)
(define-constant BASE-REWARD-PER-BLOCK    u10)
(define-constant STAKING-APY-BPS          u1000) ;; 10% APY in basis points
(define-constant BLOCKS-PER-YEAR          u52560)
(define-constant GOVERNANCE-VOTING-PERIOD u1440) ;; ~10 days in blocks
(define-constant UNSTAKE-COOLDOWN-BLOCKS  u144)  ;; ~1 day
(define-constant CARBON-NFT-THRESHOLD     u90)   ;; min efficiency score to earn carbon NFT

;; ============================================================
;; FUNGIBLE TOKEN - THERMAL
;; ============================================================

(define-fungible-token THERMAL)

;; ============================================================
;; NON-FUNGIBLE TOKEN - Carbon Offset Credit
;; ============================================================

(define-non-fungible-token CarbonOffsetCredit uint)

(define-data-var carbon-nft-counter uint u0)

;; ============================================================
;; DATA MAPS
;; ============================================================

;; Player facility state
(define-map players
  principal
  {
    efficiency-score: uint,  ;; 0-100
    heat-level:       uint,  ;; current facility heat (arbitrary units)
    last-claim-block: uint,  ;; last block rewards were claimed
    total-earned:     uint,  ;; lifetime THERMAL earned
    registered-at:   uint   ;; block registered
  }
)

;; Staking positions
(define-map stakes
  principal
  {
    amount:          uint,
    staked-at-block: uint,
    unlock-block:    uint   ;; earliest unstake block (after cooldown)
  }
)

;; Governance proposals
(define-map proposals
  uint
  {
    proposer:      principal,
    title:         (string-ascii 64),
    description:   (string-ascii 256),
    votes-for:     uint,
    votes-against: uint,
    created-at:    uint,
    closes-at:     uint,
    executed:      bool
  }
)

(define-map votes
  { proposal-id: uint, voter: principal }
  bool  ;; true = has voted
)

(define-data-var proposal-counter uint u0)

;; Carbon NFT metadata
(define-map carbon-nft-meta
  uint
  {
    owner:            principal,
    efficiency-score: uint,
    minted-at:        uint
  }
)

;; ============================================================
;; SIP-010 FUNGIBLE TOKEN FUNCTIONS
;; ============================================================

(define-public (transfer
    (amount    uint)
    (sender    principal)
    (recipient principal)
    (memo      (optional (buff 34))))
  (begin
    (asserts! (is-eq tx-sender sender) ERR-NOT-AUTHORIZED)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (try! (ft-transfer? THERMAL amount sender recipient))
    (match memo m (begin (print m) true) true)
    (ok true)
  )
)

(define-read-only (get-name)
  (ok "ThermalCraft Token")
)

(define-read-only (get-symbol)
  (ok "THERMAL")
)

(define-read-only (get-decimals)
  (ok u6)
)

(define-read-only (get-balance (account principal))
  (ok (ft-get-balance THERMAL account))
)

(define-read-only (get-total-supply)
  (ok (ft-get-supply THERMAL))
)

(define-read-only (get-token-uri)
  (ok (some u"https://thermalcraft.io/token-metadata.json"))
)

;; ============================================================
;; PLAYER REGISTRATION
;; ============================================================

(define-public (register-player)
  (begin
    (asserts! (is-none (map-get? players tx-sender)) ERR-ALREADY-REGISTERED)
    (map-set players tx-sender {
      efficiency-score: u50,
      heat-level:       u0,
      last-claim-block: block-height,
      total-earned:     u0,
      registered-at:    block-height
    })
    (ok true)
  )
)

(define-read-only (get-player (who principal))
  (map-get? players who)
)

;; ============================================================
;; FACILITY MANAGEMENT
;; ============================================================

;; Update efficiency score from in-game action results (0-100)
(define-public (update-efficiency (new-score uint))
  (let ((player (unwrap! (map-get? players tx-sender) ERR-NOT-REGISTERED)))
    (asserts! (<= new-score MAX-EFFICIENCY-SCORE) ERR-INVALID-AMOUNT)
    (map-set players tx-sender
      (merge player { efficiency-score: new-score })
    )
    ;; Award carbon NFT when player reaches the top efficiency threshold
    (if (>= new-score CARBON-NFT-THRESHOLD)
      (begin (try! (mint-carbon-nft tx-sender new-score)) true)
      true
    )
    (ok true)
  )
)

;; Update facility heat level
(define-public (update-heat (heat uint))
  (let ((player (unwrap! (map-get? players tx-sender) ERR-NOT-REGISTERED)))
    (map-set players tx-sender
      (merge player { heat-level: heat })
    )
    (ok true)
  )
)

;; ============================================================
;; REWARD CLAIMING
;; ============================================================

;; Read-only: calculate pending rewards for any player.
;; Rate scales linearly with efficiency score:
;;   reward = blocks_elapsed * BASE_REWARD * (efficiency / 100)
(define-read-only (pending-rewards (who principal))
  (match (map-get? players who)
    player
      (let (
        (blocks-elapsed (- block-height (get last-claim-block player)))
        (efficiency     (get efficiency-score player))
        (rate           (/ (* BASE-REWARD-PER-BLOCK efficiency) u100))
        (reward         (* blocks-elapsed rate))
      )
        (ok reward)
      )
    (err u0)
  )
)

(define-public (claim-rewards)
  (let (
    (player (unwrap! (map-get? players tx-sender) ERR-NOT-REGISTERED))
    (reward (unwrap! (pending-rewards tx-sender)  ERR-NOT-REGISTERED))
  )
    (asserts! (> reward u0) ERR-INVALID-AMOUNT)
    (try! (ft-mint? THERMAL reward tx-sender))
    (map-set players tx-sender
      (merge player {
        last-claim-block: block-height,
        total-earned:     (+ (get total-earned player) reward)
      })
    )
    (ok reward)
  )
)

;; ============================================================
;; STAKING
;; ============================================================

(define-public (stake (amount uint))
  (begin
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    ;; Only one staking position per player at a time
    (asserts! (is-none (map-get? stakes tx-sender)) ERR-ALREADY-REGISTERED)
    (try! (ft-transfer? THERMAL amount tx-sender (as-contract tx-sender)))
    (map-set stakes tx-sender {
      amount:          amount,
      staked-at-block: block-height,
      unlock-block:    (+ block-height UNSTAKE-COOLDOWN-BLOCKS)
    })
    (ok true)
  )
)

;; Read-only: calculate accrued staking yield.
;; yield = amount * APY_BPS * blocks_staked / (10000 * BLOCKS_PER_YEAR)
(define-read-only (staking-yield (who principal))
  (match (map-get? stakes who)
    position
      (let (
        (blocks-staked (- block-height (get staked-at-block position)))
        (amount        (get amount position))
        (yield         (/ (* (* amount STAKING-APY-BPS) blocks-staked)
                          (* u10000 BLOCKS-PER-YEAR)))
      )
        (ok yield)
      )
    (err u0)
  )
)

(define-public (unstake)
  (let (
    (position (unwrap! (map-get? stakes tx-sender) ERR-STAKE-NOT-FOUND))
    (yield    (unwrap! (staking-yield tx-sender)   ERR-STAKE-NOT-FOUND))
    ;; Capture caller before as-contract context switch
    (caller   tx-sender)
  )
    (asserts! (>= block-height (get unlock-block position)) ERR-COOLDOWN-ACTIVE)
    (map-delete stakes caller)
    ;; Return staked principal from contract vault back to caller
    (try! (as-contract (ft-transfer? THERMAL (get amount position) tx-sender caller)))
    ;; Mint accrued yield directly to caller
    (if (> yield u0)
      (try! (ft-mint? THERMAL yield caller))
      true
    )
    (ok (+ (get amount position) yield))
  )
)

(define-read-only (get-stake (who principal))
  (map-get? stakes who)
)

;; ============================================================
;; CARBON OFFSET NFT
;; ============================================================

(define-private (mint-carbon-nft (recipient principal) (score uint))
  (let ((nft-id (+ (var-get carbon-nft-counter) u1)))
    (var-set carbon-nft-counter nft-id)
    (try! (nft-mint? CarbonOffsetCredit nft-id recipient))
    (map-set carbon-nft-meta nft-id {
      owner:            recipient,
      efficiency-score: score,
      minted-at:        block-height
    })
    (ok nft-id)
  )
)

(define-public (transfer-carbon-nft (nft-id uint) (recipient principal))
  (let ((meta (unwrap! (map-get? carbon-nft-meta nft-id) ERR-NFT-NOT-FOUND)))
    (asserts! (is-eq (get owner meta) tx-sender) ERR-NOT-AUTHORIZED)
    (try! (nft-transfer? CarbonOffsetCredit nft-id tx-sender recipient))
    (map-set carbon-nft-meta nft-id
      (merge meta { owner: recipient })
    )
    (ok true)
  )
)

(define-read-only (get-carbon-nft-meta (nft-id uint))
  (map-get? carbon-nft-meta nft-id)
)

(define-read-only (get-carbon-nft-owner (nft-id uint))
  (nft-get-owner? CarbonOffsetCredit nft-id)
)

;; ============================================================
;; GOVERNANCE
;; ============================================================

;; Any THERMAL holder can submit a proposal
(define-public (create-proposal
    (title       (string-ascii 64))
    (description (string-ascii 256)))
  (let (
    (balance (ft-get-balance THERMAL tx-sender))
    (pid     (+ (var-get proposal-counter) u1))
  )
    (asserts! (> balance u0) ERR-INSUFFICIENT-BALANCE)
    (var-set proposal-counter pid)
    (map-set proposals pid {
      proposer:      tx-sender,
      title:         title,
      description:   description,
      votes-for:     u0,
      votes-against: u0,
      created-at:    block-height,
      closes-at:     (+ block-height GOVERNANCE-VOTING-PERIOD),
      executed:      false
    })
    (ok pid)
  )
)

;; Vote for or against a proposal; voting power = token balance at time of vote
(define-public (vote (proposal-id uint) (support bool))
  (let (
    (proposal (unwrap! (map-get? proposals proposal-id) ERR-PROPOSAL-NOT-FOUND))
    (balance  (ft-get-balance THERMAL tx-sender))
    (vote-key { proposal-id: proposal-id, voter: tx-sender })
  )
    (asserts! (< block-height (get closes-at proposal)) ERR-PROPOSAL-CLOSED)
    (asserts! (is-none (map-get? votes vote-key))       ERR-ALREADY-VOTED)
    (asserts! (> balance u0)                             ERR-INSUFFICIENT-BALANCE)
    (map-set votes vote-key true)
    (if support
      (map-set proposals proposal-id
        (merge proposal { votes-for: (+ (get votes-for proposal) balance) })
      )
      (map-set proposals proposal-id
        (merge proposal { votes-against: (+ (get votes-against proposal) balance) })
      )
    )
    (ok true)
  )
)

(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals proposal-id)
)

(define-read-only (has-voted (proposal-id uint) (who principal))
  (is-some (map-get? votes { proposal-id: proposal-id, voter: who }))
)

;; ============================================================
;; ADMIN / TREASURY
;; ============================================================

;; Owner-only mint for initial treasury distribution
(define-public (admin-mint (amount uint) (recipient principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (ft-mint? THERMAL amount recipient)
  )
)

;; ============================================================
;; READ-ONLY HELPERS
;; ============================================================

(define-read-only (get-contract-owner)
  CONTRACT-OWNER
)

(define-read-only (get-proposal-count)
  (var-get proposal-counter)
)

(define-read-only (get-carbon-nft-count)
  (var-get carbon-nft-counter)
)
