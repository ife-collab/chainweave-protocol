;; ChainWeave - Product Journey Token Smart Contract
;; Decentralized supply chain platform with blockchain-powered verification

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-verified (err u103))
(define-constant err-invalid-stage (err u104))
(define-constant err-insufficient-validators (err u105))

;; Data Variables
(define-data-var next-product-id uint u1)
(define-data-var min-validators uint u3)

;; Product Journey Token Structure
(define-map products
  { product-id: uint }
  {
    owner: principal,
    name: (string-ascii 50),
    current-stage: (string-ascii 30),
    sustainability-score: uint,
    carbon-footprint: uint,
    is-active: bool,
    created-at: uint
  }
)

;; Journey Stages - tracks product movement through supply chain
(define-map journey-stages
  { product-id: uint, stage-index: uint }
  {
    stage-name: (string-ascii 30),
    location: (string-ascii 100),
    timestamp: uint,
    verifier: principal,
    impact-score: uint,
    verified: bool
  }
)

;; Verification Records - community validator attestations
(define-map verification-records
  { product-id: uint, stage-index: uint, validator: principal }
  {
    timestamp: uint,
    verification-hash: (buff 32),
    verified: bool
  }
)

;; Validator Reputation System
(define-map validators
  { validator: principal }
  {
    total-verifications: uint,
    successful-verifications: uint,
    reputation-score: uint,
    is-active: bool
  }
)

;; Legacy Token Distribution - rewards for sustainability
(define-map legacy-distributions
  { product-id: uint, participant: principal }
  {
    tokens-earned: uint,
    impact-contribution: uint,
    last-claim: uint
  }
)

;; Regenerative Supply DAO Proposals
(define-map dao-proposals
  { proposal-id: uint }
  {
    proposer: principal,
    title: (string-ascii 100),
    funding-target: uint,
    current-funding: uint,
    votes-for: uint,
    votes-against: uint,
    is-active: bool,
    created-at: uint
  }
)

(define-data-var next-proposal-id uint u1)

;; Read-only functions

(define-read-only (get-product (product-id uint))
  (map-get? products { product-id: product-id })
)

(define-read-only (get-journey-stage (product-id uint) (stage-index uint))
  (map-get? journey-stages { product-id: product-id, stage-index: stage-index })
)

(define-read-only (get-validator-info (validator principal))
  (map-get? validators { validator: validator })
)

(define-read-only (get-legacy-distribution (product-id uint) (participant principal))
  (map-get? legacy-distributions { product-id: product-id, participant: participant })
)

(define-read-only (get-dao-proposal (proposal-id uint))
  (map-get? dao-proposals { proposal-id: proposal-id })
)

(define-read-only (calculate-product-value (product-id uint))
  (let
    (
      (product (unwrap! (get-product product-id) u0))
      (sustainability (get sustainability-score product))
      (base-value u1000)
    )
    ;; Value increases with sustainability score
    (+ base-value (* sustainability u10))
  )
)

;; Public functions

;; Register a new product in the supply chain
(define-public (register-product (name (string-ascii 50)))
  (let
    (
      (product-id (var-get next-product-id))
    )
    (map-set products
      { product-id: product-id }
      {
        owner: tx-sender,
        name: name,
        current-stage: "raw-material",
        sustainability-score: u50,
        carbon-footprint: u0,
        is-active: true,
        created-at: block-height
      }
    )
    (var-set next-product-id (+ product-id u1))
    (ok product-id)
  )
)

;; Add a journey stage to product lifecycle
(define-public (add-journey-stage 
  (product-id uint)
  (stage-name (string-ascii 30))
  (location (string-ascii 100))
  (impact-score uint))
  (let
    (
      (product (unwrap! (get-product product-id) err-not-found))
      (stage-index block-height)
    )
    (asserts! (get is-active product) err-invalid-stage)
    (map-set journey-stages
      { product-id: product-id, stage-index: stage-index }
      {
        stage-name: stage-name,
        location: location,
        timestamp: block-height,
        verifier: tx-sender,
        impact-score: impact-score,
        verified: false
      }
    )
    (map-set products
      { product-id: product-id }
      (merge product { current-stage: stage-name })
    )
    (ok stage-index)
  )
)

;; Register as a validator
(define-public (register-validator)
  (begin
    (map-set validators
      { validator: tx-sender }
      {
        total-verifications: u0,
        successful-verifications: u0,
        reputation-score: u100,
        is-active: true
      }
    )
    (ok true)
  )
)

;; Verify a journey stage
(define-public (verify-stage 
  (product-id uint)
  (stage-index uint)
  (verification-hash (buff 32)))
  (let
    (
      (stage (unwrap! (get-journey-stage product-id stage-index) err-not-found))
      (validator-info (unwrap! (get-validator-info tx-sender) err-unauthorized))
    )
    (asserts! (get is-active validator-info) err-unauthorized)
    (map-set verification-records
      { product-id: product-id, stage-index: stage-index, validator: tx-sender }
      {
        timestamp: block-height,
        verification-hash: verification-hash,
        verified: true
      }
    )
    ;; Update validator stats
    (map-set validators
      { validator: tx-sender }
      (merge validator-info 
        { 
          total-verifications: (+ (get total-verifications validator-info) u1),
          successful-verifications: (+ (get successful-verifications validator-info) u1)
        }
      )
    )
    (ok true)
  )
)

;; Update sustainability score based on verified stages
(define-public (update-sustainability-score (product-id uint) (new-score uint))
  (let
    (
      (product (unwrap! (get-product product-id) err-not-found))
    )
    (asserts! (is-eq (get owner product) tx-sender) err-unauthorized)
    (map-set products
      { product-id: product-id }
      (merge product { sustainability-score: new-score })
    )
    (ok true)
  )
)

;; Distribute legacy tokens to journey participants
(define-public (distribute-legacy-tokens 
  (product-id uint)
  (participant principal)
  (tokens uint)
  (impact uint))
  (let
    (
      (product (unwrap! (get-product product-id) err-not-found))
      (existing (default-to 
        { tokens-earned: u0, impact-contribution: u0, last-claim: u0 }
        (get-legacy-distribution product-id participant)))
    )
    (asserts! (is-eq (get owner product) tx-sender) err-unauthorized)
    (map-set legacy-distributions
      { product-id: product-id, participant: participant }
      {
        tokens-earned: (+ (get tokens-earned existing) tokens),
        impact-contribution: (+ (get impact-contribution existing) impact),
        last-claim: block-height
      }
    )
    (ok true)
  )
)

;; Create a DAO proposal for regenerative initiatives
(define-public (create-dao-proposal 
  (title (string-ascii 100))
  (funding-target uint))
  (let
    (
      (proposal-id (var-get next-proposal-id))
    )
    (map-set dao-proposals
      { proposal-id: proposal-id }
      {
        proposer: tx-sender,
        title: title,
        funding-target: funding-target,
        current-funding: u0,
        votes-for: u0,
        votes-against: u0,
        is-active: true,
        created-at: block-height
      }
    )
    (var-set next-proposal-id (+ proposal-id u1))
    (ok proposal-id)
  )
)

;; Vote on a DAO proposal
(define-public (vote-on-proposal (proposal-id uint) (vote-for bool))
  (let
    (
      (proposal (unwrap! (get-dao-proposal proposal-id) err-not-found))
    )
    (asserts! (get is-active proposal) err-invalid-stage)
    (if vote-for
      (map-set dao-proposals
        { proposal-id: proposal-id }
        (merge proposal { votes-for: (+ (get votes-for proposal) u1) })
      )
      (map-set dao-proposals
        { proposal-id: proposal-id }
        (merge proposal { votes-against: (+ (get votes-against proposal) u1) })
      )
    )
    (ok true)
  )
)

;; Update carbon footprint
(define-public (update-carbon-footprint (product-id uint) (footprint uint))
  (let
    (
      (product (unwrap! (get-product product-id) err-not-found))
    )
    (asserts! (is-eq (get owner product) tx-sender) err-unauthorized)
    (map-set products
      { product-id: product-id }
      (merge product { carbon-footprint: footprint })
    )
    (ok true)
  )
)

;; Deactivate a product (end of lifecycle)
(define-public (deactivate-product (product-id uint))
  (let
    (
      (product (unwrap! (get-product product-id) err-not-found))
    )
    (asserts! (is-eq (get owner product) tx-sender) err-unauthorized)
    (map-set products
      { product-id: product-id }
      (merge product { is-active: false })
    )
    (ok true)
  )
)
