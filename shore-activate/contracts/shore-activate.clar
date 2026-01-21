;; Shore Activate - Island NFT & Resource Management Contract

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-insufficient-resources (err u104))
(define-constant err-invalid-price (err u105))

;; Data Variables
(define-data-var last-island-id uint u0)
(define-data-var conservation-fund uint u0)

;; Island NFT Structure
(define-map islands
  { island-id: uint }
  {
    owner: principal,
    name: (string-ascii 50),
    elevation: uint,
    x-coord: int,
    y-coord: int,
    resource-level: uint,
    last-harvest: uint
  }
)

;; Resource Balances
(define-map resource-balances
  { owner: principal }
  { amount: uint }
)

;; Trade Listings
(define-map trade-listings
  { listing-id: uint }
  {
    seller: principal,
    island-id: uint,
    price: uint,
    active: bool
  }
)

(define-data-var last-listing-id uint u0)

;; Island Metadata (for additional properties)
(define-map island-metadata
  { island-id: uint }
  {
    island-type: (string-ascii 20),
    development-level: uint,
    sustainability-score: uint
  }
)

;; Read-only functions

(define-read-only (get-island (island-id uint))
  (map-get? islands { island-id: island-id })
)

(define-read-only (get-island-owner (island-id uint))
  (match (map-get? islands { island-id: island-id })
    island (ok (get owner island))
    (err err-not-found)
  )
)

(define-read-only (get-resource-balance (owner principal))
  (default-to { amount: u0 }
    (map-get? resource-balances { owner: owner })
  )
)

(define-read-only (get-conservation-fund)
  (ok (var-get conservation-fund))
)

(define-read-only (get-trade-listing (listing-id uint))
  (map-get? trade-listings { listing-id: listing-id })
)

(define-read-only (calculate-resource-yield (island-id uint) (blocks-elapsed uint))
  (match (map-get? islands { island-id: island-id })
    island
    (let
      (
        (base-yield u10)
        (elevation-bonus (/ (get elevation island) u10))
        (resource-multiplier (get resource-level island))
        (total-yield (* (+ base-yield elevation-bonus) resource-multiplier blocks-elapsed))
      )
      (ok total-yield)
    )
    (err err-not-found)
  )
)

;; Public functions

(define-public (mint-island (name (string-ascii 50)) (elevation uint) (x-coord int) (y-coord int))
  (let
    (
      (new-island-id (+ (var-get last-island-id) u1))
    )
    (asserts! (> elevation u0) (err err-invalid-price))
    (map-set islands
      { island-id: new-island-id }
      {
        owner: tx-sender,
        name: name,
        elevation: elevation,
        x-coord: x-coord,
        y-coord: y-coord,
        resource-level: u1,
        last-harvest: block-height
      }
    )
    (map-set island-metadata
      { island-id: new-island-id }
      {
        island-type: "basic",
        development-level: u1,
        sustainability-score: u100
      }
    )
    (var-set last-island-id new-island-id)
    (ok new-island-id)
  )
)

(define-public (harvest-resources (island-id uint))
  (let
    (
      (island (unwrap! (map-get? islands { island-id: island-id }) (err err-not-found)))
      (blocks-elapsed (- block-height (get last-harvest island)))
      (yield (unwrap! (calculate-resource-yield island-id blocks-elapsed) (err err-not-found)))
      (current-balance (get amount (get-resource-balance tx-sender)))
      (conservation-fee (/ yield u100))
    )
    (asserts! (is-eq tx-sender (get owner island)) (err err-unauthorized))
    (asserts! (> blocks-elapsed u0) (err err-invalid-price))
    
    ;; Update resource balance
    (map-set resource-balances
      { owner: tx-sender }
      { amount: (+ current-balance (- yield conservation-fee)) }
    )
    
    ;; Add to conservation fund
    (var-set conservation-fund (+ (var-get conservation-fund) conservation-fee))
    
    ;; Update last harvest time
    (map-set islands
      { island-id: island-id }
      (merge island { last-harvest: block-height })
    )
    
    (ok yield)
  )
)

(define-public (create-trade-listing (island-id uint) (price uint))
  (let
    (
      (island (unwrap! (map-get? islands { island-id: island-id }) (err err-not-found)))
      (new-listing-id (+ (var-get last-listing-id) u1))
    )
    (asserts! (is-eq tx-sender (get owner island)) (err err-unauthorized))
    (asserts! (> price u0) (err err-invalid-price))
    
    (map-set trade-listings
      { listing-id: new-listing-id }
      {
        seller: tx-sender,
        island-id: island-id,
        price: price,
        active: true
      }
    )
    (var-set last-listing-id new-listing-id)
    (ok new-listing-id)
  )
)

(define-public (purchase-island (listing-id uint))
  (let
    (
      (listing (unwrap! (map-get? trade-listings { listing-id: listing-id }) (err err-not-found)))
      (island (unwrap! (map-get? islands { island-id: (get island-id listing) }) (err err-not-found)))
      (buyer-balance (get amount (get-resource-balance tx-sender)))
      (seller-balance (get amount (get-resource-balance (get seller listing))))
    )
    (asserts! (get active listing) (err err-not-found))
    (asserts! (>= buyer-balance (get price listing)) (err err-insufficient-resources))
    
    ;; Transfer resources
    (map-set resource-balances
      { owner: tx-sender }
      { amount: (- buyer-balance (get price listing)) }
    )
    (map-set resource-balances
      { owner: (get seller listing) }
      { amount: (+ seller-balance (get price listing)) }
    )
    
    ;; Transfer island ownership
    (map-set islands
      { island-id: (get island-id listing) }
      (merge island { owner: tx-sender })
    )
    
    ;; Deactivate listing
    (map-set trade-listings
      { listing-id: listing-id }
      (merge listing { active: false })
    )
    
    (ok true)
  )
)

(define-public (upgrade-island (island-id uint))
  (let
    (
      (island (unwrap! (map-get? islands { island-id: island-id }) (err err-not-found)))
      (metadata (unwrap! (map-get? island-metadata { island-id: island-id }) (err err-not-found)))
      (upgrade-cost u100)
      (current-balance (get amount (get-resource-balance tx-sender)))
    )
    (asserts! (is-eq tx-sender (get owner island)) (err err-unauthorized))
    (asserts! (>= current-balance upgrade-cost) (err err-insufficient-resources))
    
    ;; Deduct upgrade cost
    (map-set resource-balances
      { owner: tx-sender }
      { amount: (- current-balance upgrade-cost) }
    )
    
    ;; Upgrade island
    (map-set islands
      { island-id: island-id }
      (merge island { resource-level: (+ (get resource-level island) u1) })
    )
    
    (map-set island-metadata
      { island-id: island-id }
      (merge metadata { development-level: (+ (get development-level metadata) u1) })
    )
    
    (ok true)
  )
)

;; Admin function to distribute conservation funds
(define-public (distribute-conservation-funds (recipient principal) (amount uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) (err err-owner-only))
    (asserts! (<= amount (var-get conservation-fund)) (err err-insufficient-resources))
    
    (var-set conservation-fund (- (var-get conservation-fund) amount))
    
    (let
      (
        (recipient-balance (get amount (get-resource-balance recipient)))
      )
      (map-set resource-balances
        { owner: recipient }
        { amount: (+ recipient-balance amount) }
      )
    )
    (ok true)
  )
)