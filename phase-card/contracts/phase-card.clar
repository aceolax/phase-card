;; PhaseZen - Cross-Dimensional Gaming Ecosystem

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-insufficient-balance (err u102))
(define-constant err-invalid-phase (err u103))
(define-constant err-already-exists (err u104))
(define-constant err-unauthorized (err u105))

;; Data Variables
(define-data-var zen-token-supply uint u0)
(define-data-var total-universes uint u0)
(define-data-var phase-transition-fee uint u100)

;; Data Maps
(define-map zen-balances principal uint)
(define-map asset-registry 
  uint 
  {
    owner: principal,
    current-phase: uint,
    rarity-level: uint,
    evolution-count: uint,
    last-transition: uint
  }
)

(define-map universe-data
  uint
  {
    name: (string-ascii 50),
    creator: principal,
    active: bool,
    total-assets: uint,
    dimension-traffic: uint
  }
)

(define-map player-stats
  principal
  {
    total-transitions: uint,
    universes-visited: uint,
    zen-earned: uint,
    is-architect: bool
  }
)

(define-map bridge-records
  {asset-id: uint, from-phase: uint, to-phase: uint}
  {
    timestamp: uint,
    successful: bool,
    entropy: uint
  }
)

;; Read-only functions
(define-read-only (get-zen-balance (account principal))
  (default-to u0 (map-get? zen-balances account))
)

(define-read-only (get-asset-info (asset-id uint))
  (map-get? asset-registry asset-id)
)

(define-read-only (get-universe-info (universe-id uint))
  (map-get? universe-data universe-id)
)

(define-read-only (get-player-stats (player principal))
  (map-get? player-stats player)
)

(define-read-only (get-total-supply)
  (ok (var-get zen-token-supply))
)

(define-read-only (get-transition-fee)
  (ok (var-get phase-transition-fee))
)

;; Private functions
(define-private (mint-zen (recipient principal) (amount uint))
  (begin
    (map-set zen-balances 
      recipient 
      (+ (get-zen-balance recipient) amount)
    )
    (var-set zen-token-supply (+ (var-get zen-token-supply) amount))
    true
  )
)

(define-private (calculate-entropy (asset-id uint) (from-phase uint) (to-phase uint))
  (let
    (
      (phase-diff (if (> to-phase from-phase) 
                     (- to-phase from-phase) 
                     (- from-phase to-phase)))
    )
    (+ (* phase-diff u10) (mod asset-id u100))
  )
)

(define-private (update-player-stats-internal (player principal) (zen-reward uint))
  (let
    (
      (current-stats (default-to 
        {total-transitions: u0, universes-visited: u0, zen-earned: u0, is-architect: false}
        (map-get? player-stats player)
      ))
    )
    (map-set player-stats player
      {
        total-transitions: (+ (get total-transitions current-stats) u1),
        universes-visited: (get universes-visited current-stats),
        zen-earned: (+ (get zen-earned current-stats) zen-reward),
        is-architect: (>= (+ (get total-transitions current-stats) u1) u10)
      }
    )
    true
  )
)

;; Public functions
(define-public (create-universe (name (string-ascii 50)))
  (let
    (
      (new-universe-id (+ (var-get total-universes) u1))
    )
    (asserts! (is-none (map-get? universe-data new-universe-id)) err-already-exists)
    (map-set universe-data new-universe-id
      {
        name: name,
        creator: tx-sender,
        active: true,
        total-assets: u0,
        dimension-traffic: u0
      }
    )
    (var-set total-universes new-universe-id)
    (mint-zen tx-sender u1000)
    (ok new-universe-id)
  )
)

(define-public (mint-asset (phase uint))
  (let
    (
      (asset-id (+ (var-get zen-token-supply) block-height))
    )
    (asserts! (is-none (map-get? asset-registry asset-id)) err-already-exists)
    (map-set asset-registry asset-id
      {
        owner: tx-sender,
        current-phase: phase,
        rarity-level: u1,
        evolution-count: u0,
        last-transition: block-height
      }
    )
    (ok asset-id)
  )
)

(define-public (phase-transition (asset-id uint) (target-phase uint))
  (let
    (
      (asset (unwrap! (map-get? asset-registry asset-id) err-not-found))
      (current-phase (get current-phase asset))
      (entropy (calculate-entropy asset-id current-phase target-phase))
      (zen-reward (/ entropy u5))
    )
    (asserts! (is-eq (get owner asset) tx-sender) err-unauthorized)
    (asserts! (not (is-eq current-phase target-phase)) err-invalid-phase)
    (asserts! (>= (get-zen-balance tx-sender) (var-get phase-transition-fee)) err-insufficient-balance)
    
    ;; Deduct transition fee
    (map-set zen-balances tx-sender 
      (- (get-zen-balance tx-sender) (var-get phase-transition-fee))
    )
    
    ;; Update asset
    (map-set asset-registry asset-id
      (merge asset {
        current-phase: target-phase,
        evolution-count: (+ (get evolution-count asset) u1),
        last-transition: block-height
      })
    )
    
    ;; Record bridge transaction
    (map-set bridge-records
      {asset-id: asset-id, from-phase: current-phase, to-phase: target-phase}
      {timestamp: block-height, successful: true, entropy: entropy}
    )
    
    ;; Update universe traffic
    (match (map-get? universe-data target-phase)
      universe (map-set universe-data target-phase
        (merge universe {dimension-traffic: (+ (get dimension-traffic universe) u1)})
      )
      true
    )
    
    ;; Reward player
    (mint-zen tx-sender zen-reward)
    (update-player-stats-internal tx-sender zen-reward)
    
    (ok {new-phase: target-phase, entropy: entropy, reward: zen-reward})
  )
)

(define-public (evolve-asset (asset-id uint))
  (let
    (
      (asset (unwrap! (map-get? asset-registry asset-id) err-not-found))
      (evolution-cost u500)
    )
    (asserts! (is-eq (get owner asset) tx-sender) err-unauthorized)
    (asserts! (>= (get-zen-balance tx-sender) evolution-cost) err-insufficient-balance)
    
    ;; Deduct evolution cost
    (map-set zen-balances tx-sender 
      (- (get-zen-balance tx-sender) evolution-cost)
    )
    
    ;; Evolve asset
    (map-set asset-registry asset-id
      (merge asset {
        rarity-level: (+ (get rarity-level asset) u1)
      })
    )
    
    (ok (+ (get rarity-level asset) u1))
  )
)

(define-public (transfer-asset (asset-id uint) (recipient principal))
  (let
    (
      (asset (unwrap! (map-get? asset-registry asset-id) err-not-found))
    )
    (asserts! (is-eq (get owner asset) tx-sender) err-unauthorized)
    
    (map-set asset-registry asset-id
      (merge asset {owner: recipient})
    )
    
    (ok true)
  )
)

(define-public (set-transition-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set phase-transition-fee new-fee)
    (ok true)
  )
)