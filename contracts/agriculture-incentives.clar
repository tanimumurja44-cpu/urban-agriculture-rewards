;; Urban Agriculture Incentive System
;; A smart contract for rewarding rooftop and backyard gardens that meet sustainability goals

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-invalid-input (err u104))
(define-constant err-insufficient-balance (err u105))
(define-constant err-garden-inactive (err u106))
(define-constant err-already-verified (err u107))
(define-constant err-not-inspector (err u108))
(define-constant err-invalid-tier (err u109))
(define-constant err-submission-too-soon (err u110))

;; Token reward amounts
(define-constant base-reward u100)
(define-constant bronze-multiplier u150)
(define-constant silver-multiplier u200)
(define-constant gold-multiplier u250)
(define-constant platinum-multiplier u300)
(define-constant longevity-bonus-percent u10)

;; Minimum metric thresholds for rewards
(define-constant min-carbon-sequestered u50)
(define-constant min-water-saved u100)
(define-constant min-waste-composted u20)
(define-constant min-food-produced u30)

;; Time constants (in blocks, ~10 minutes per block)
(define-constant submission-cooldown u1440) ;; ~10 days

;; Data Variables
(define-data-var total-gardens uint u0)
(define-data-var total-tokens-distributed uint u0)
(define-data-var total-carbon-captured uint u0)
(define-data-var total-water-saved uint u0)
(define-data-var total-food-produced uint u0)
(define-data-var contract-paused bool false)

;; Garden tier levels: 0=none, 1=bronze, 2=silver, 3=gold, 4=platinum
(define-map gardens
  { garden-id: uint }
  {
    owner: principal,
    location-hash: (string-ascii 64),
    square-meters: uint,
    garden-type: (string-ascii 20),
    active: bool,
    registration-block: uint,
    tier: uint,
    total-submissions: uint,
    consecutive-seasons: uint,
    lifetime-carbon: uint,
    lifetime-water: uint,
    lifetime-food: uint,
    last-submission-block: uint
  }
)

;; Token balances per garden
(define-map garden-tokens
  { garden-id: uint }
  { balance: uint }
)

;; Sustainability metric submissions
(define-map metric-submissions
  { garden-id: uint, submission-id: uint }
  {
    carbon-sequestered: uint,
    water-saved: uint,
    waste-composted: uint,
    food-produced: uint,
    native-species-count: uint,
    submission-block: uint,
    verified: bool,
    verification-block: uint,
    inspector: (optional principal),
    reward-amount: uint
  }
)

;; Inspector authorization
(define-map inspectors
  { inspector: principal }
  { 
    authorized: bool,
    verification-count: uint,
    authorization-block: uint
  }
)

;; Achievement tracking
(define-map achievements
  { garden-id: uint, achievement-type: (string-ascii 30) }
  { 
    unlocked: bool,
    unlock-block: uint,
    bonus-tokens: uint
  }
)

;; Garden owner lookup
(define-map owner-gardens
  { owner: principal }
  { garden-ids: (list 50 uint) }
)

;; Read-only functions

(define-read-only (get-garden-info (garden-id uint))
  (map-get? gardens { garden-id: garden-id })
)

(define-read-only (get-garden-tokens (garden-id uint))
  (default-to { balance: u0 }
    (map-get? garden-tokens { garden-id: garden-id })
  )
)

(define-read-only (get-metric-submission (garden-id uint) (submission-id uint))
  (map-get? metric-submissions { garden-id: garden-id, submission-id: submission-id })
)

(define-read-only (is-inspector (address principal))
  (match (map-get? inspectors { inspector: address })
    inspector-data (get authorized inspector-data)
    false
  )
)

(define-read-only (get-inspector-stats (address principal))
  (map-get? inspectors { inspector: address })
)

(define-read-only (get-achievement (garden-id uint) (achievement-type (string-ascii 30)))
  (map-get? achievements { garden-id: garden-id, achievement-type: achievement-type })
)

(define-read-only (get-total-gardens)
  (var-get total-gardens)
)

(define-read-only (get-total-tokens-distributed)
  (var-get total-tokens-distributed)
)

(define-read-only (get-total-carbon-captured)
  (var-get total-carbon-captured)
)

(define-read-only (get-total-water-saved)
  (var-get total-water-saved)
)

(define-read-only (get-total-food-produced)
  (var-get total-food-produced)
)

(define-read-only (is-contract-paused)
  (var-get contract-paused)
)

(define-read-only (get-owner-gardens (owner principal))
  (default-to { garden-ids: (list) }
    (map-get? owner-gardens { owner: owner })
  )
)

(define-read-only (calculate-reward (carbon uint) (water uint) (waste uint) (food uint) (tier uint) (consecutive-seasons uint))
  (let
    (
      (meets-minimums (and 
        (>= carbon min-carbon-sequestered)
        (>= water min-water-saved)
        (>= waste min-waste-composted)
        (>= food min-food-produced)
      ))
      (tier-multiplier (get-tier-multiplier tier))
      (base (if meets-minimums base-reward u0))
      (performance-bonus (/ (* base tier-multiplier) u100))
      (longevity-bonus (/ (* performance-bonus longevity-bonus-percent consecutive-seasons) u100))
    )
    (ok (+ performance-bonus longevity-bonus))
  )
)

(define-read-only (get-tier-multiplier (tier uint))
  (if (is-eq tier u1)
    bronze-multiplier
    (if (is-eq tier u2)
      silver-multiplier
      (if (is-eq tier u3)
        gold-multiplier
        (if (is-eq tier u4)
          platinum-multiplier
          u100
        )
      )
    )
  )
)

;; Private functions

(define-private (add-garden-to-owner (owner principal) (garden-id uint))
  (let
    (
      (current-gardens (get garden-ids (get-owner-gardens owner)))
    )
    (map-set owner-gardens
      { owner: owner }
      { garden-ids: (unwrap-panic (as-max-len? (append current-gardens garden-id) u50)) }
    )
  )
)

(define-private (update-global-stats (carbon uint) (water uint) (food uint))
  (begin
    (var-set total-carbon-captured (+ (var-get total-carbon-captured) carbon))
    (var-set total-water-saved (+ (var-get total-water-saved) water))
    (var-set total-food-produced (+ (var-get total-food-produced) food))
    true
  )
)

(define-private (calculate-tier-from-lifetime (carbon uint) (water uint) (food uint))
  (let
    (
      (total-score (+ (+ carbon water) food))
    )
    (if (>= total-score u10000)
      u4  ;; Platinum
      (if (>= total-score u5000)
        u3  ;; Gold
        (if (>= total-score u2000)
          u2  ;; Silver
          (if (>= total-score u500)
            u1  ;; Bronze
            u0  ;; None
          )
        )
      )
    )
  )
)

;; Public functions

(define-public (register-garden (location-hash (string-ascii 64)) (square-meters uint) (garden-type (string-ascii 20)))
  (let
    (
      (garden-id (+ (var-get total-gardens) u1))
    )
    (asserts! (not (var-get contract-paused)) err-owner-only)
    (asserts! (> square-meters u0) err-invalid-input)
    (asserts! (> (len garden-type) u0) err-invalid-input)
    
    (map-set gardens
      { garden-id: garden-id }
      {
        owner: tx-sender,
        location-hash: location-hash,
        square-meters: square-meters,
        garden-type: garden-type,
        active: true,
        registration-block: stacks-block-height,
        tier: u0,
        total-submissions: u0,
        consecutive-seasons: u0,
        lifetime-carbon: u0,
        lifetime-water: u0,
        lifetime-food: u0,
        last-submission-block: u0
      }
    )
    
    (map-set garden-tokens
      { garden-id: garden-id }
      { balance: u0 }
    )
    
    (add-garden-to-owner tx-sender garden-id)
    (var-set total-gardens garden-id)
    (ok garden-id)
  )
)

(define-public (submit-metrics 
  (garden-id uint)
  (carbon-sequestered uint)
  (water-saved uint)
  (waste-composted uint)
  (food-produced uint)
  (native-species-count uint)
)
  (let
    (
      (garden (unwrap! (map-get? gardens { garden-id: garden-id }) err-not-found))
      (submission-id (+ (get total-submissions garden) u1))
      (blocks-since-last (- stacks-block-height (get last-submission-block garden)))
    )
    (asserts! (not (var-get contract-paused)) err-owner-only)
    (asserts! (is-eq tx-sender (get owner garden)) err-unauthorized)
    (asserts! (get active garden) err-garden-inactive)
    (asserts! (or (is-eq (get last-submission-block garden) u0) (>= blocks-since-last submission-cooldown)) err-submission-too-soon)
    
    (map-set metric-submissions
      { garden-id: garden-id, submission-id: submission-id }
      {
        carbon-sequestered: carbon-sequestered,
        water-saved: water-saved,
        waste-composted: waste-composted,
        food-produced: food-produced,
        native-species-count: native-species-count,
        submission-block: stacks-block-height,
        verified: false,
        verification-block: u0,
        inspector: none,
        reward-amount: u0
      }
    )
    
    (map-set gardens
      { garden-id: garden-id }
      (merge garden {
        total-submissions: submission-id,
        last-submission-block: stacks-block-height
      })
    )
    
    (ok submission-id)
  )
)

(define-public (verify-submission (garden-id uint) (submission-id uint) (approved bool))
  (let
    (
      (garden (unwrap! (map-get? gardens { garden-id: garden-id }) err-not-found))
      (submission (unwrap! (map-get? metric-submissions { garden-id: garden-id, submission-id: submission-id }) err-not-found))
      (inspector-data (unwrap! (map-get? inspectors { inspector: tx-sender }) err-not-inspector))
    )
    (asserts! (get authorized inspector-data) err-not-inspector)
    (asserts! (not (get verified submission)) err-already-verified)
    
    (if approved
      (let
        (
          (reward (unwrap-panic (calculate-reward
            (get carbon-sequestered submission)
            (get water-saved submission)
            (get waste-composted submission)
            (get food-produced submission)
            (get tier garden)
            (get consecutive-seasons garden)
          )))
          (new-lifetime-carbon (+ (get lifetime-carbon garden) (get carbon-sequestered submission)))
          (new-lifetime-water (+ (get lifetime-water garden) (get water-saved submission)))
          (new-lifetime-food (+ (get lifetime-food garden) (get food-produced submission)))
          (new-tier (calculate-tier-from-lifetime new-lifetime-carbon new-lifetime-water new-lifetime-food))
          (current-balance (get balance (get-garden-tokens garden-id)))
        )
        (map-set metric-submissions
          { garden-id: garden-id, submission-id: submission-id }
          (merge submission {
            verified: true,
            verification-block: stacks-block-height,
            inspector: (some tx-sender),
            reward-amount: reward
          })
        )
        
        (map-set garden-tokens
          { garden-id: garden-id }
          { balance: (+ current-balance reward) }
        )
        
        (map-set gardens
          { garden-id: garden-id }
          (merge garden {
            consecutive-seasons: (+ (get consecutive-seasons garden) u1),
            lifetime-carbon: new-lifetime-carbon,
            lifetime-water: new-lifetime-water,
            lifetime-food: new-lifetime-food,
            tier: new-tier
          })
        )
        
        (map-set inspectors
          { inspector: tx-sender }
          (merge inspector-data {
            verification-count: (+ (get verification-count inspector-data) u1)
          })
        )
        
        (update-global-stats 
          (get carbon-sequestered submission)
          (get water-saved submission)
          (get food-produced submission)
        )
        
        (var-set total-tokens-distributed (+ (var-get total-tokens-distributed) reward))
        (ok reward)
      )
      (begin
        (map-set metric-submissions
          { garden-id: garden-id, submission-id: submission-id }
          (merge submission {
            verified: true,
            verification-block: stacks-block-height,
            inspector: (some tx-sender),
            reward-amount: u0
          })
        )
        
        (map-set gardens
          { garden-id: garden-id }
          (merge garden { consecutive-seasons: u0 })
        )
        
        (ok u0)
      )
    )
  )
)

(define-public (authorize-inspector (inspector principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set inspectors
      { inspector: inspector }
      {
        authorized: true,
        verification-count: u0,
        authorization-block: stacks-block-height
      }
    )
    (ok true)
  )
)

(define-public (revoke-inspector (inspector principal))
  (let
    (
      (inspector-data (unwrap! (map-get? inspectors { inspector: inspector }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set inspectors
      { inspector: inspector }
      (merge inspector-data { authorized: false })
    )
    (ok true)
  )
)

(define-public (update-garden-status (garden-id uint) (active bool))
  (let
    (
      (garden (unwrap! (map-get? gardens { garden-id: garden-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get owner garden)) err-unauthorized)
    
    (map-set gardens
      { garden-id: garden-id }
      (merge garden { active: active })
    )
    (ok true)
  )
)

(define-public (unlock-achievement (garden-id uint) (achievement-type (string-ascii 30)) (bonus-tokens uint))
  (let
    (
      (garden (unwrap! (map-get? gardens { garden-id: garden-id }) err-not-found))
      (current-balance (get balance (get-garden-tokens garden-id)))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set achievements
      { garden-id: garden-id, achievement-type: achievement-type }
      {
        unlocked: true,
        unlock-block: stacks-block-height,
        bonus-tokens: bonus-tokens
      }
    )
    
    (map-set garden-tokens
      { garden-id: garden-id }
      { balance: (+ current-balance bonus-tokens) }
    )
    
    (var-set total-tokens-distributed (+ (var-get total-tokens-distributed) bonus-tokens))
    (ok true)
  )
)

(define-public (withdraw-tokens (garden-id uint) (amount uint))
  (let
    (
      (garden (unwrap! (map-get? gardens { garden-id: garden-id }) err-not-found))
      (current-balance (get balance (get-garden-tokens garden-id)))
    )
    (asserts! (is-eq tx-sender (get owner garden)) err-unauthorized)
    (asserts! (>= current-balance amount) err-insufficient-balance)
    
    (map-set garden-tokens
      { garden-id: garden-id }
      { balance: (- current-balance amount) }
    )
    (ok amount)
  )
)

(define-public (pause-contract)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set contract-paused true)
    (ok true)
  )
)

(define-public (resume-contract)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set contract-paused false)
    (ok true)
  )
)

;; title: agriculture-incentives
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

