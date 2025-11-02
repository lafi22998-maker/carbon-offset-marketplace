;; Carbon Credit Exchange Smart Contract
;; Register carbon reduction projects, mint verified credits, facilitate trading,
;; track offset usage, and audit environmental impact

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-insufficient-balance (err u103))
(define-constant err-invalid-amount (err u104))
(define-constant err-not-verified (err u105))
(define-constant err-already-exists (err u106))
(define-constant err-already-retired (err u107))
(define-constant err-listing-inactive (err u108))
(define-constant err-invalid-price (err u109))

;; Data Variables
(define-data-var next-project-id uint u1)
(define-data-var next-credit-batch-id uint u1)
(define-data-var next-listing-id uint u1)
(define-data-var next-retirement-id uint u1)
(define-data-var total-credits-minted uint u0)
(define-data-var total-credits-retired uint u0)
(define-data-var total-co2-offset uint u0) ;; in tons

;; Data Maps

;; Carbon reduction projects
(define-map projects
  uint ;; project-id
  {
    owner: principal,
    project-type: (string-ascii 50),
    location: (string-ascii 100),
    description: (string-ascii 200),
    verification-status: (string-ascii 20), ;; "pending", "verified", "rejected"
    verifier: (optional principal),
    credits-minted: uint,
    co2-reduced: uint, ;; in tons
    reputation-score: uint,
    registered-at: uint
  }
)

;; Credit batches minted from projects
(define-map credit-batches
  uint ;; batch-id
  {
    project-id: uint,
    owner: principal,
    total-credits: uint,
    available-credits: uint,
    co2-equivalent: uint, ;; tons per credit
    vintage-year: uint,
    minted-at: uint,
    is-retired: bool
  }
)

;; Marketplace listings
(define-map listings
  uint ;; listing-id
  {
    seller: principal,
    batch-id: uint,
    credits-for-sale: uint,
    price-per-credit: uint, ;; in micro-STX
    is-active: bool,
    created-at: uint
  }
)

;; Credit retirements (for offset claims)
(define-map retirements
  uint ;; retirement-id
  {
    batch-id: uint,
    retired-by: principal,
    credits-retired: uint,
    co2-offset: uint,
    reason: (string-ascii 200),
    retired-at: uint
  }
)

;; User credit balances per batch
(define-map user-balances
  { user: principal, batch-id: uint }
  uint ;; credits owned
)

;; Project ownership tracking
(define-map project-owners
  { owner: principal, index: uint }
  uint ;; project-id
)

(define-map owner-project-count
  principal
  uint
)

;; Read-only functions

(define-read-only (get-project (project-id uint))
  (map-get? projects project-id)
)

(define-read-only (get-credit-batch (batch-id uint))
  (map-get? credit-batches batch-id)
)

(define-read-only (get-listing (listing-id uint))
  (map-get? listings listing-id)
)

(define-read-only (get-retirement (retirement-id uint))
  (map-get? retirements retirement-id)
)

(define-read-only (get-user-balance (user principal) (batch-id uint))
  (ok (default-to u0 (map-get? user-balances { user: user, batch-id: batch-id })))
)

(define-read-only (get-total-credits-minted)
  (ok (var-get total-credits-minted))
)

(define-read-only (get-total-credits-retired)
  (ok (var-get total-credits-retired))
)

(define-read-only (get-total-co2-offset)
  (ok (var-get total-co2-offset))
)

(define-read-only (get-project-count (owner principal))
  (ok (default-to u0 (map-get? owner-project-count owner)))
)

;; Public functions

;; Register a carbon reduction project
(define-public (register-project
  (project-type (string-ascii 50))
  (location (string-ascii 100))
  (description (string-ascii 200))
)
  (let
    (
      (project-id (var-get next-project-id))
      (owner-count (default-to u0 (map-get? owner-project-count tx-sender)))
    )
    (map-set projects project-id {
      owner: tx-sender,
      project-type: project-type,
      location: location,
      description: description,
      verification-status: "pending",
      verifier: none,
      credits-minted: u0,
      co2-reduced: u0,
      reputation-score: u100,
      registered-at: stacks-block-height
    })
    
    (map-set project-owners { owner: tx-sender, index: owner-count } project-id)
    (map-set owner-project-count tx-sender (+ owner-count u1))
    
    (var-set next-project-id (+ project-id u1))
    (ok project-id)
  )
)

;; Verify a project (admin/verifier only)
(define-public (verify-project (project-id uint) (status (string-ascii 20)))
  (let
    (
      (project (unwrap! (map-get? projects project-id) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set projects project-id (merge project {
      verification-status: status,
      verifier: (some tx-sender)
    }))
    (ok true)
  )
)

;; Mint carbon credits for verified project
(define-public (mint-credits
  (project-id uint)
  (credits-amount uint)
  (co2-per-credit uint)
  (vintage-year uint)
)
  (let
    (
      (project (unwrap! (map-get? projects project-id) err-not-found))
      (batch-id (var-get next-credit-batch-id))
      (total-co2 (* credits-amount co2-per-credit))
    )
    (asserts! (is-eq tx-sender (get owner project)) err-unauthorized)
    (asserts! (is-eq (get verification-status project) "verified") err-not-verified)
    (asserts! (> credits-amount u0) err-invalid-amount)
    
    ;; Create credit batch
    (map-set credit-batches batch-id {
      project-id: project-id,
      owner: tx-sender,
      total-credits: credits-amount,
      available-credits: credits-amount,
      co2-equivalent: co2-per-credit,
      vintage-year: vintage-year,
      minted-at: stacks-block-height,
      is-retired: false
    })
    
    ;; Update user balance
    (map-set user-balances { user: tx-sender, batch-id: batch-id } credits-amount)
    
    ;; Update project stats
    (map-set projects project-id (merge project {
      credits-minted: (+ (get credits-minted project) credits-amount),
      co2-reduced: (+ (get co2-reduced project) total-co2),
      reputation-score: (+ (get reputation-score project) u10)
    }))
    
    ;; Update global stats
    (var-set total-credits-minted (+ (var-get total-credits-minted) credits-amount))
    (var-set next-credit-batch-id (+ batch-id u1))
    
    (ok batch-id)
  )
)

;; List credits for sale
(define-public (create-listing
  (batch-id uint)
  (credits-amount uint)
  (price-per-credit uint)
)
  (let
    (
      (batch (unwrap! (map-get? credit-batches batch-id) err-not-found))
      (user-balance (default-to u0 (map-get? user-balances { user: tx-sender, batch-id: batch-id })))
      (listing-id (var-get next-listing-id))
    )
    (asserts! (>= user-balance credits-amount) err-insufficient-balance)
    (asserts! (> credits-amount u0) err-invalid-amount)
    (asserts! (> price-per-credit u0) err-invalid-price)
    (asserts! (not (get is-retired batch)) err-already-retired)
    
    (map-set listings listing-id {
      seller: tx-sender,
      batch-id: batch-id,
      credits-for-sale: credits-amount,
      price-per-credit: price-per-credit,
      is-active: true,
      created-at: stacks-block-height
    })
    
    (var-set next-listing-id (+ listing-id u1))
    (ok listing-id)
  )
)

;; Purchase credits from listing
(define-public (purchase-credits (listing-id uint) (credits-amount uint))
  (let
    (
      (listing (unwrap! (map-get? listings listing-id) err-not-found))
      (batch (unwrap! (map-get? credit-batches (get batch-id listing)) err-not-found))
      (seller-balance (default-to u0 (map-get? user-balances { user: (get seller listing), batch-id: (get batch-id listing) })))
      (buyer-balance (default-to u0 (map-get? user-balances { user: tx-sender, batch-id: (get batch-id listing) })))
      (total-price (* credits-amount (get price-per-credit listing)))
    )
    (asserts! (get is-active listing) err-listing-inactive)
    (asserts! (<= credits-amount (get credits-for-sale listing)) err-insufficient-balance)
    (asserts! (>= seller-balance credits-amount) err-insufficient-balance)
    (asserts! (> credits-amount u0) err-invalid-amount)
    
    ;; Transfer payment
    (try! (stx-transfer? total-price tx-sender (get seller listing)))
    
    ;; Update balances
    (map-set user-balances { user: (get seller listing), batch-id: (get batch-id listing) }
      (- seller-balance credits-amount))
    (map-set user-balances { user: tx-sender, batch-id: (get batch-id listing) }
      (+ buyer-balance credits-amount))
    
    ;; Update listing
    (let
      ((remaining-credits (- (get credits-for-sale listing) credits-amount)))
      (map-set listings listing-id (merge listing {
        credits-for-sale: remaining-credits,
        is-active: (> remaining-credits u0)
      }))
    )
    
    (ok true)
  )
)

;; Transfer credits between users
(define-public (transfer-credits (recipient principal) (batch-id uint) (amount uint))
  (let
    (
      (sender-balance (default-to u0 (map-get? user-balances { user: tx-sender, batch-id: batch-id })))
      (recipient-balance (default-to u0 (map-get? user-balances { user: recipient, batch-id: batch-id })))
      (batch (unwrap! (map-get? credit-batches batch-id) err-not-found))
    )
    (asserts! (>= sender-balance amount) err-insufficient-balance)
    (asserts! (> amount u0) err-invalid-amount)
    (asserts! (not (get is-retired batch)) err-already-retired)
    
    (map-set user-balances { user: tx-sender, batch-id: batch-id } (- sender-balance amount))
    (map-set user-balances { user: recipient, batch-id: batch-id } (+ recipient-balance amount))
    
    (ok true)
  )
)

;; Retire credits for carbon offsetting
(define-public (retire-credits (batch-id uint) (amount uint) (reason (string-ascii 200)))
  (let
    (
      (batch (unwrap! (map-get? credit-batches batch-id) err-not-found))
      (user-balance (default-to u0 (map-get? user-balances { user: tx-sender, batch-id: batch-id })))
      (retirement-id (var-get next-retirement-id))
      (co2-offset (* amount (get co2-equivalent batch)))
    )
    (asserts! (>= user-balance amount) err-insufficient-balance)
    (asserts! (> amount u0) err-invalid-amount)
    (asserts! (not (get is-retired batch)) err-already-retired)
    
    ;; Update user balance
    (map-set user-balances { user: tx-sender, batch-id: batch-id } (- user-balance amount))
    
    ;; Update batch
    (map-set credit-batches batch-id (merge batch {
      available-credits: (- (get available-credits batch) amount),
      is-retired: (is-eq (- (get available-credits batch) amount) u0)
    }))
    
    ;; Record retirement
    (map-set retirements retirement-id {
      batch-id: batch-id,
      retired-by: tx-sender,
      credits-retired: amount,
      co2-offset: co2-offset,
      reason: reason,
      retired-at: stacks-block-height
    })
    
    ;; Update global stats
    (var-set total-credits-retired (+ (var-get total-credits-retired) amount))
    (var-set total-co2-offset (+ (var-get total-co2-offset) co2-offset))
    (var-set next-retirement-id (+ retirement-id u1))
    
    (ok retirement-id)
  )
)

;; Cancel active listing
(define-public (cancel-listing (listing-id uint))
  (let
    (
      (listing (unwrap! (map-get? listings listing-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get seller listing)) err-unauthorized)
    (map-set listings listing-id (merge listing { is-active: false }))
    (ok true)
  )
)

;; Update project reputation (admin only)
(define-public (update-project-reputation (project-id uint) (new-score uint))
  (let
    (
      (project (unwrap! (map-get? projects project-id) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set projects project-id (merge project { reputation-score: new-score }))
    (ok true)
  )
)

;; title: carbon-credit-exchange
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

