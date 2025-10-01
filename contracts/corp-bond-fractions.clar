;; Corporate Bond Fractionalization Contract
;; Enables tokenization of corporate bonds into fractional shares
;; with automated interest payments and secondary market trading

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-insufficient-balance (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-bond-not-active (err u104))
(define-constant err-unauthorized (err u105))
(define-constant err-invalid-price (err u106))
(define-constant err-transfer-failed (err u107))
(define-constant err-already-exists (err u108))
(define-constant err-invalid-parameters (err u109))
(define-constant err-insufficient-payment (err u110))

;; Data Variables
(define-data-var next-bond-id uint u1)
(define-data-var platform-fee-rate uint u250) ;; 2.5% in basis points
(define-data-var min-bond-amount uint u1000000) ;; Minimum bond amount in micro-units

;; Data Maps
(define-map bonds
  uint
  {
    issuer: principal,
    face-value: uint,
    coupon-rate: uint, ;; Annual coupon rate in basis points
    maturity-date: uint,
    total-supply: uint,
    circulating-supply: uint,
    interest-pool: uint,
    is-active: bool,
    credit-rating: (string-ascii 4),
    bond-name: (string-ascii 50)
  }
)

(define-map bond-balances
  {bond-id: uint, holder: principal}
  uint
)

(define-map interest-payments
  {bond-id: uint, payment-round: uint}
  {
    total-amount: uint,
    payment-date: uint,
    per-token-amount: uint
  }
)

(define-map user-interest-claims
  {bond-id: uint, holder: principal, payment-round: uint}
  bool
)

(define-map market-orders
  uint
  {
    seller: principal,
    bond-id: uint,
    amount: uint,
    price-per-token: uint,
    is-active: bool,
    created-at: uint
  }
)

(define-map bond-metadata
  uint
  {
    description: (string-ascii 200),
    sector: (string-ascii 30),
    risk-level: uint, ;; 1-10 scale
    minimum-purchase: uint
  }
)

(define-data-var next-order-id uint u1)
(define-data-var next-payment-round uint u1)

;; Read-only functions
(define-read-only (get-bond-info (bond-id uint))
  (map-get? bonds bond-id)
)

(define-read-only (get-bond-balance (bond-id uint) (holder principal))
  (default-to u0 (map-get? bond-balances {bond-id: bond-id, holder: holder}))
)

(define-read-only (get-bond-metadata (bond-id uint))
  (map-get? bond-metadata bond-id)
)

(define-read-only (get-market-order (order-id uint))
  (map-get? market-orders order-id)
)

(define-read-only (get-interest-payment-info (bond-id uint) (payment-round uint))
  (map-get? interest-payments {bond-id: bond-id, payment-round: payment-round})
)

(define-read-only (has-claimed-interest (bond-id uint) (holder principal) (payment-round uint))
  (default-to false (map-get? user-interest-claims {bond-id: bond-id, holder: holder, payment-round: payment-round}))
)

(define-read-only (calculate-interest-owed (bond-id uint) (holder principal) (payment-round uint))
  (let (
    (balance (get-bond-balance bond-id holder))
    (payment-info (get-interest-payment-info bond-id payment-round))
  )
    (match payment-info
      payment-data (* balance (get per-token-amount payment-data))
      u0
    )
  )
)

(define-read-only (get-platform-fee-rate)
  (var-get platform-fee-rate)
)

(define-read-only (get-total-bond-value (bond-id uint))
  (match (get-bond-info bond-id)
    bond-info (get face-value bond-info)
    u0
  )
)

;; Public functions
(define-public (create-bond 
    (face-value uint)
    (coupon-rate uint)
    (maturity-date uint)
    (credit-rating (string-ascii 4))
    (bond-name (string-ascii 50))
    (description (string-ascii 200))
    (sector (string-ascii 30))
    (risk-level uint)
    (minimum-purchase uint)
  )
  (let (
    (bond-id (var-get next-bond-id))
  )
    (asserts! (>= face-value (var-get min-bond-amount)) err-invalid-amount)
    (asserts! (<= risk-level u10) err-invalid-parameters)
    (asserts! (> maturity-date stacks-block-height) err-invalid-parameters)
    
    (map-set bonds bond-id {
      issuer: tx-sender,
      face-value: face-value,
      coupon-rate: coupon-rate,
      maturity-date: maturity-date,
      total-supply: face-value,
      circulating-supply: u0,
      interest-pool: u0,
      is-active: true,
      credit-rating: credit-rating,
      bond-name: bond-name
    })
    
    (map-set bond-metadata bond-id {
      description: description,
      sector: sector,
      risk-level: risk-level,
      minimum-purchase: minimum-purchase
    })
    
    (var-set next-bond-id (+ bond-id u1))
    (ok bond-id)
  )
)

(define-public (purchase-bond-tokens (bond-id uint) (amount uint))
  (let (
    (bond-info (unwrap! (get-bond-info bond-id) err-not-found))
    (current-balance (get-bond-balance bond-id tx-sender))
    (metadata (unwrap! (get-bond-metadata bond-id) err-not-found))
  )
    (asserts! (get is-active bond-info) err-bond-not-active)
    (asserts! (>= amount (get minimum-purchase metadata)) err-invalid-amount)
    (asserts! (<= (+ (get circulating-supply bond-info) amount) (get total-supply bond-info)) err-insufficient-balance)
    
    ;; Update bond balance for user
    (map-set bond-balances 
      {bond-id: bond-id, holder: tx-sender}
      (+ current-balance amount)
    )
    
    ;; Update circulating supply
    (map-set bonds bond-id 
      (merge bond-info {circulating-supply: (+ (get circulating-supply bond-info) amount)})
    )
    
    (ok amount)
  )
)

(define-public (transfer-bond-tokens (bond-id uint) (amount uint) (recipient principal))
  (let (
    (sender-balance (get-bond-balance bond-id tx-sender))
    (recipient-balance (get-bond-balance bond-id recipient))
  )
    (asserts! (>= sender-balance amount) err-insufficient-balance)
    (asserts! (> amount u0) err-invalid-amount)
    
    ;; Update sender balance
    (map-set bond-balances
      {bond-id: bond-id, holder: tx-sender}
      (- sender-balance amount)
    )
    
    ;; Update recipient balance
    (map-set bond-balances
      {bond-id: bond-id, holder: recipient}
      (+ recipient-balance amount)
    )
    
    (ok amount)
  )
)

(define-public (distribute-interest (bond-id uint))
  (let (
    (bond-info (unwrap! (get-bond-info bond-id) err-not-found))
    (payment-round (var-get next-payment-round))
    (annual-interest (/ (* (get face-value bond-info) (get coupon-rate bond-info)) u10000))
    (quarterly-interest (/ annual-interest u4))
    (per-token-rate (/ quarterly-interest (get circulating-supply bond-info)))
  )
    (asserts! (is-eq tx-sender (get issuer bond-info)) err-unauthorized)
    (asserts! (get is-active bond-info) err-bond-not-active)
    (asserts! (> (get circulating-supply bond-info) u0) err-invalid-amount)
    
    (map-set interest-payments
      {bond-id: bond-id, payment-round: payment-round}
      {
        total-amount: quarterly-interest,
        payment-date: stacks-block-height,
        per-token-amount: per-token-rate
      }
    )
    
    ;; Update interest pool
    (map-set bonds bond-id
      (merge bond-info {interest-pool: (+ (get interest-pool bond-info) quarterly-interest)})
    )
    
    (var-set next-payment-round (+ payment-round u1))
    (ok payment-round)
  )
)

(define-public (claim-interest (bond-id uint) (payment-round uint))
  (let (
    (balance (get-bond-balance bond-id tx-sender))
    (payment-info (unwrap! (get-interest-payment-info bond-id payment-round) err-not-found))
    (interest-amount (* balance (get per-token-amount payment-info)))
    (bond-info (unwrap! (get-bond-info bond-id) err-not-found))
  )
    (asserts! (> balance u0) err-insufficient-balance)
    (asserts! (not (has-claimed-interest bond-id tx-sender payment-round)) err-already-exists)
    (asserts! (>= (get interest-pool bond-info) interest-amount) err-insufficient-balance)
    
    ;; Mark as claimed
    (map-set user-interest-claims
      {bond-id: bond-id, holder: tx-sender, payment-round: payment-round}
      true
    )
    
    ;; Update interest pool
    (map-set bonds bond-id
      (merge bond-info {interest-pool: (- (get interest-pool bond-info) interest-amount)})
    )
    
    (ok interest-amount)
  )
)

(define-public (create-sell-order (bond-id uint) (amount uint) (price-per-token uint))
  (let (
    (order-id (var-get next-order-id))
    (balance (get-bond-balance bond-id tx-sender))
  )
    (asserts! (>= balance amount) err-insufficient-balance)
    (asserts! (> amount u0) err-invalid-amount)
    (asserts! (> price-per-token u0) err-invalid-price)
    
    (map-set market-orders order-id {
      seller: tx-sender,
      bond-id: bond-id,
      amount: amount,
      price-per-token: price-per-token,
      is-active: true,
      created-at: stacks-block-height
    })
    
    (var-set next-order-id (+ order-id u1))
    (ok order-id)
  )
)

(define-public (execute-buy-order (order-id uint) (amount uint))
  (let (
    (order (unwrap! (get-market-order order-id) err-not-found))
    (total-cost (* amount (get price-per-token order)))
    (seller-balance (get-bond-balance (get bond-id order) (get seller order)))
    (buyer-balance (get-bond-balance (get bond-id order) tx-sender))
  )
    (asserts! (get is-active order) err-bond-not-active)
    (asserts! (<= amount (get amount order)) err-invalid-amount)
    (asserts! (>= seller-balance amount) err-insufficient-balance)
    
    ;; Transfer tokens from seller to buyer
    (map-set bond-balances
      {bond-id: (get bond-id order), holder: (get seller order)}
      (- seller-balance amount)
    )
    
    (map-set bond-balances
      {bond-id: (get bond-id order), holder: tx-sender}
      (+ buyer-balance amount)
    )
    
    ;; Update or close order
    (if (is-eq amount (get amount order))
      (map-set market-orders order-id (merge order {is-active: false}))
      (map-set market-orders order-id (merge order {amount: (- (get amount order) amount)}))
    )
    
    (ok total-cost)
  )
)

(define-public (cancel-sell-order (order-id uint))
  (let (
    (order (unwrap! (get-market-order order-id) err-not-found))
  )
    (asserts! (is-eq tx-sender (get seller order)) err-unauthorized)
    (asserts! (get is-active order) err-bond-not-active)
    
    (map-set market-orders order-id (merge order {is-active: false}))
    (ok true)
  )
)

;; Admin functions
(define-public (set-platform-fee-rate (new-rate uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-rate u1000) err-invalid-parameters) ;; Max 10%
    (var-set platform-fee-rate new-rate)
    (ok new-rate)
  )
)

(define-public (deactivate-bond (bond-id uint))
  (let (
    (bond-info (unwrap! (get-bond-info bond-id) err-not-found))
  )
    (asserts! (or (is-eq tx-sender contract-owner) (is-eq tx-sender (get issuer bond-info))) err-unauthorized)
    
    (map-set bonds bond-id (merge bond-info {is-active: false}))
    (ok true)
  )
)

(define-public (update-minimum-bond-amount (new-amount uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set min-bond-amount new-amount)
    (ok new-amount)
  )
)

