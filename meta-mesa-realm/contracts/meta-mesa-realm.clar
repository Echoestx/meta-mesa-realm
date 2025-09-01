;; Meta Mesa Realm - Comprehensive Metaverse Gaming Ecosystem

;; Error Constants
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-INVALID-ASSET (err u101))
(define-constant ERR-INSUFFICIENT-BALANCE (err u102))
(define-constant ERR-ASSET-NOT-FOUND (err u103))
(define-constant ERR-INVALID-GAME-WORLD (err u104))
(define-constant ERR-GOVERNANCE-EXPIRED (err u105))
(define-constant ERR-ALREADY-VOTED (err u106))
(define-constant ERR-INSUFFICIENT-GOVERNANCE-TOKENS (err u107))
(define-constant ERR-MARKET-MANIPULATION (err u108))
(define-constant ERR-ASSET-LOCKED (err u109))
(define-constant ERR-INVALID-SKILL-LEVEL (err u110))
(define-constant ERR-RENTAL-ACTIVE (err u111))
(define-constant ERR-EVOLUTION-COOLDOWN (err u112))
(define-constant ERR-PROPOSAL-NOT-FOUND (err u113))

;; Contract Owner
(define-constant CONTRACT-OWNER tx-sender)

;; Data Variables
(define-data-var next-asset-id uint u1)
(define-data-var next-world-id uint u1)
(define-data-var next-proposal-id uint u1)
(define-data-var governance-quorum uint u1000)
(define-data-var evolution-cooldown uint u144) ;; blocks
(define-data-var market-fee-rate uint u250) ;; 2.5%
(define-data-var skill-multiplier uint u150) ;; 1.5x base rate
(define-data-var anti-whale-threshold uint u10000)

;; Dynamic Asset Structure
(define-map assets
  { asset-id: uint }
  {
    owner: principal,
    asset-type: (string-ascii 32),
    experience-points: uint,
    skill-level: uint,
    evolution-tier: uint,
    last-used: uint,
    cross-game-benefits: (list 10 uint),
    is-rentable: bool,
    rental-price: uint,
    is-locked: bool,
    creation-block: uint
  }
)

;; Asset Evolution Pathways
(define-map evolution-paths
  { asset-type: (string-ascii 32), tier: uint }
  {
    required-xp: uint,
    new-abilities: (list 5 (string-ascii 32)),
    stat-bonuses: (list 5 uint),
    unlock-requirements: (list 3 uint)
  }
)

;; Game World Registry
(define-map game-worlds
  { world-id: uint }
  {
    name: (string-ascii 64),
    genre: (string-ascii 32),
    creator: principal,
    active-players: uint,
    total-assets: uint,
    reward-multiplier: uint,
    is-active: bool,
    creation-block: uint
  }
)

;; Cross-Reality Bridge Mappings
(define-map cross-reality-benefits
  { from-world: uint, to-world: uint, asset-type: (string-ascii 32) }
  {
    benefit-type: (string-ascii 32),
    benefit-value: uint,
    requirements: (list 3 uint),
    is-active: bool
  }
)

;; Governance Proposals
(define-map governance-proposals
  { proposal-id: uint }
  {
    proposer: principal,
    proposal-type: (string-ascii 32),
    description: (string-ascii 256),
    voting-power-required: uint,
    votes-for: uint,
    votes-against: uint,
    expiry-block: uint,
    is-executed: bool,
    parameters: (list 5 uint)
  }
)

;; Player Governance Tokens
(define-map governance-tokens
  { player: principal }
  {
    balance: uint,
    earned-through-gameplay: uint,
    voting-power: uint,
    last-earned: uint,
    total-votes-cast: uint
  }
)

;; Player Skill Levels
(define-map player-skills
  { player: principal, skill-type: (string-ascii 32) }
  {
    level: uint,
    experience: uint,
    achievements: (list 10 uint),
    competency-rating: uint,
    last-updated: uint
  }
)

;; Asset Rentals
(define-map asset-rentals
  { asset-id: uint }
  {
    renter: principal,
    rental-start: uint,
    rental-duration: uint,
    rental-fee: uint,
    auto-renew: bool
  }
)

;; Market Liquidity Pools
(define-map liquidity-pools
  { asset-type: (string-ascii 32) }
  {
    total-liquidity: uint,
    price: uint,
    volume-24h: uint,
    last-trade: uint,
    whale-protection-active: bool
  }
)

;; Player Voting Records
(define-map player-votes
  { player: principal, proposal-id: uint }
  {
    vote: bool,
    voting-power-used: uint,
    timestamp: uint
  }
)

;; Helper function to calculate skill level based on XP
(define-private (calculate-skill-level (xp uint))
  (if (<= xp u100) u1
    (if (<= xp u500) u2
      (if (<= xp u1500) u3
        (if (<= xp u3500) u4
          (if (<= xp u7500) u5
            u6))))))

;; Helper function to get skill bonus
(define-private (get-skill-bonus (player principal) (skill-type (string-ascii 32)))
  (let ((skill-data (map-get? player-skills { player: player, skill-type: skill-type })))
    (match skill-data
      skill (get level skill)
      u0)))

;; Helper function to award governance tokens
(define-private (award-governance-tokens (player principal) (amount uint))
  (let ((current-tokens (default-to 
    { balance: u0, earned-through-gameplay: u0, voting-power: u0, last-earned: u0, total-votes-cast: u0 }
    (map-get? governance-tokens { player: player }))))
    (map-set governance-tokens 
      { player: player }
      (merge current-tokens {
        balance: (+ (get balance current-tokens) amount),
        earned-through-gameplay: (+ (get earned-through-gameplay current-tokens) amount),
        voting-power: (+ (get voting-power current-tokens) amount),
        last-earned: block-height
      }))
    (ok true)))

;; Create Dynamic Gaming Asset
(define-public (create-gaming-asset (asset-type (string-ascii 32)) (recipient principal))
  (let ((asset-id (var-get next-asset-id)))
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (> (len asset-type) u0) ERR-INVALID-ASSET)
    
    (map-set assets 
      { asset-id: asset-id }
      {
        owner: recipient,
        asset-type: asset-type,
        experience-points: u0,
        skill-level: u1,
        evolution-tier: u1,
        last-used: block-height,
        cross-game-benefits: (list),
        is-rentable: false,
        rental-price: u0,
        is-locked: false,
        creation-block: block-height
      }
    )
    
    (var-set next-asset-id (+ asset-id u1))
    (ok asset-id)
  )
)

;; Evolve Asset Through Gameplay
(define-public (evolve-asset (asset-id uint) (world-id uint) (xp-gained uint))
  (let (
    (asset (unwrap! (map-get? assets { asset-id: asset-id }) ERR-ASSET-NOT-FOUND))
    (world (unwrap! (map-get? game-worlds { world-id: world-id }) ERR-INVALID-GAME-WORLD))
    (current-xp (get experience-points asset))
    (new-xp (+ current-xp xp-gained))
    (skill-bonus (get-skill-bonus tx-sender (get asset-type asset)))
  )
    (asserts! (is-eq (get owner asset) tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (not (get is-locked asset)) ERR-ASSET-LOCKED)
    (asserts! (get is-active world) ERR-INVALID-GAME-WORLD)
    (asserts! (> (- block-height (get last-used asset)) (var-get evolution-cooldown)) ERR-EVOLUTION-COOLDOWN)
    
    (map-set assets 
      { asset-id: asset-id }
      (merge asset {
        experience-points: (+ new-xp skill-bonus),
        last-used: block-height,
        skill-level: (calculate-skill-level (+ new-xp skill-bonus))
      })
    )
    
    ;; Award governance tokens based on skill
    (unwrap-panic (award-governance-tokens tx-sender (* xp-gained (/ (var-get skill-multiplier) u100))))
    (ok true)
  )
)

;; Register New Game World
(define-public (register-game-world (name (string-ascii 64)) (genre (string-ascii 32)) (reward-multiplier uint))
  (let ((world-id (var-get next-world-id)))
    (asserts! (> (len name) u0) ERR-INVALID-GAME-WORLD)
    (asserts! (> reward-multiplier u0) ERR-INVALID-GAME-WORLD)
    
    (map-set game-worlds 
      { world-id: world-id }
      {
        name: name,
        genre: genre,
        creator: tx-sender,
        active-players: u0,
        total-assets: u0,
        reward-multiplier: reward-multiplier,
        is-active: true,
        creation-block: block-height
      }
    )
    
    (var-set next-world-id (+ world-id u1))
    (ok world-id)
  )
)

;; Create Governance Proposal
(define-public (create-proposal (proposal-type (string-ascii 32)) (description (string-ascii 256)) (parameters (list 5 uint)))
  (let (
    (proposal-id (var-get next-proposal-id))
    (player-tokens (default-to { balance: u0, earned-through-gameplay: u0, voting-power: u0, last-earned: u0, total-votes-cast: u0 } 
                                (map-get? governance-tokens { player: tx-sender })))
  )
    (asserts! (>= (get voting-power player-tokens) u100) ERR-INSUFFICIENT-GOVERNANCE-TOKENS)
    (asserts! (> (len description) u10) ERR-NOT-AUTHORIZED)
    
    (map-set governance-proposals 
      { proposal-id: proposal-id }
      {
        proposer: tx-sender,
        proposal-type: proposal-type,
        description: description,
        voting-power-required: (var-get governance-quorum),
        votes-for: u0,
        votes-against: u0,
        expiry-block: (+ block-height u1008), ;; ~1 week
        is-executed: false,
        parameters: parameters
      }
    )
    
    (var-set next-proposal-id (+ proposal-id u1))
    (ok proposal-id)
  )
)

;; Vote on Governance Proposal
(define-public (vote-on-proposal (proposal-id uint) (vote-for bool))
  (let (
    (proposal (unwrap! (map-get? governance-proposals { proposal-id: proposal-id }) ERR-PROPOSAL-NOT-FOUND))
    (player-tokens (unwrap! (map-get? governance-tokens { player: tx-sender }) ERR-INSUFFICIENT-GOVERNANCE-TOKENS))
    (existing-vote (map-get? player-votes { player: tx-sender, proposal-id: proposal-id }))
    (voting-power (get voting-power player-tokens))
  )
    (asserts! (is-none existing-vote) ERR-ALREADY-VOTED)
    (asserts! (< block-height (get expiry-block proposal)) ERR-GOVERNANCE-EXPIRED)
    (asserts! (> voting-power u0) ERR-INSUFFICIENT-GOVERNANCE-TOKENS)
    
    (map-set player-votes 
      { player: tx-sender, proposal-id: proposal-id }
      {
        vote: vote-for,
        voting-power-used: voting-power,
        timestamp: block-height
      }
    )
    
    (if vote-for
      (map-set governance-proposals 
        { proposal-id: proposal-id }
        (merge proposal { votes-for: (+ (get votes-for proposal) voting-power) }))
      (map-set governance-proposals 
        { proposal-id: proposal-id }
        (merge proposal { votes-against: (+ (get votes-against proposal) voting-power) })))
    
    ;; Update player's total votes cast
    (map-set governance-tokens 
      { player: tx-sender }
      (merge player-tokens { total-votes-cast: (+ (get total-votes-cast player-tokens) u1) }))
    
    (ok true)
  )
)

;; Get asset information
(define-read-only (get-asset (asset-id uint))
  (map-get? assets { asset-id: asset-id })
)

;; Get game world information
(define-read-only (get-game-world (world-id uint))
  (map-get? game-worlds { world-id: world-id })
)

;; Get governance proposal information
(define-read-only (get-proposal (proposal-id uint))
  (map-get? governance-proposals { proposal-id: proposal-id })
)

;; Get player governance tokens
(define-read-only (get-governance-tokens (player principal))
  (map-get? governance-tokens { player: player })
)

;; Get player skills
(define-read-only (get-player-skill (player principal) (skill-type (string-ascii 32)))
  (map-get? player-skills { player: player, skill-type: skill-type })
)