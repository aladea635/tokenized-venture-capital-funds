;; title: VC Fund Tokens
;; version: 1.0.0
;; summary: Tokenize venture capital fund shares for retail access with secondary market liquidity
;; description: This contract enables tokenization of VC fund shares, manages startup investment portfolios,
;;             distributes returns from exits and dividends, and provides secondary market liquidity

;; traits
(define-trait ft-trait
  (
    (transfer (uint principal principal (optional (buff 34))) (response bool uint))
    (get-name () (response (string-ascii 32) uint))
    (get-symbol () (response (string-ascii 32) uint))
    (get-decimals () (response uint uint))
    (get-balance (principal) (response uint uint))
    (get-total-supply () (response uint uint))
  )
)

;; token definitions
(define-fungible-token vc-fund-token u1000000000000)

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-insufficient-balance (err u101))
(define-constant err-invalid-amount (err u102))
(define-constant err-fund-not-found (err u103))
(define-constant err-portfolio-not-found (err u104))
(define-constant err-unauthorized (err u105))
(define-constant err-invalid-recipient (err u106))
(define-constant err-distribution-failed (err u107))
(define-constant err-trading-suspended (err u108))
(define-constant err-minimum-investment (err u109))
(define-constant minimum-investment u1000000) ;; 1 STX minimum
(define-constant management-fee-rate u200) ;; 2% in basis points

;; data vars
(define-data-var token-name (string-ascii 32) "VC Fund Token")
(define-data-var token-symbol (string-ascii 32) "VCFT")
(define-data-var token-decimals uint u6)
(define-data-var total-funds-created uint u0)
(define-data-var total-aum uint u0) ;; Assets Under Management
(define-data-var trading-enabled bool true)
(define-data-var fund-manager principal contract-owner)

;; data maps
(define-map funds
  { fund-id: uint }
  {
    name: (string-ascii 50),
    manager: principal,
    total-committed: uint,
    total-invested: uint,
    total-returned: uint,
    token-supply: uint,
    nav-per-token: uint, ;; Net Asset Value per token
    created-at: uint,
    status: (string-ascii 20) ;; "active", "closed", "liquidating"
  }
)

(define-map fund-investors
  { fund-id: uint, investor: principal }
  {
    tokens-held: uint,
    total-invested: uint,
    total-returned: uint,
    last-activity: uint
  }
)

(define-map portfolio-companies
  { fund-id: uint, company-id: uint }
  {
    name: (string-ascii 50),
    investment-amount: uint,
    current-valuation: uint,
    investment-date: uint,
    status: (string-ascii 20), ;; "active", "exited", "failed"
    exit-value: uint
  }
)

(define-map fund-performance
  { fund-id: uint }
  {
    total-investments: uint,
    active-investments: uint,
    successful-exits: uint,
    failed-investments: uint,
    total-exit-value: uint,
    irr: uint, ;; Internal Rate of Return in basis points
    multiple: uint ;; Investment multiple in basis points
  }
)

(define-map pending-distributions
  { fund-id: uint, distribution-id: uint }
  {
    amount-per-token: uint,
    distribution-date: uint,
    claimed-amount: uint,
    total-eligible-tokens: uint
  }
)

(define-map investor-claims
  { fund-id: uint, distribution-id: uint, investor: principal }
  { claimed: bool, claim-date: uint }
)

;; public functions

;; Create a new VC fund
(define-public (create-fund (name (string-ascii 50)) (target-size uint))
  (let
    (
      (fund-id (+ (var-get total-funds-created) u1))
      (current-block block-height)
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> target-size u0) err-invalid-amount)
    
    (map-set funds
      { fund-id: fund-id }
      {
        name: name,
        manager: tx-sender,
        total-committed: target-size,
        total-invested: u0,
        total-returned: u0,
        token-supply: u0,
        nav-per-token: u1000000, ;; Initial NAV = 1 STX
        created-at: current-block,
        status: "active"
      }
    )
    
    (map-set fund-performance
      { fund-id: fund-id }
      {
        total-investments: u0,
        active-investments: u0,
        successful-exits: u0,
        failed-investments: u0,
        total-exit-value: u0,
        irr: u0,
        multiple: u10000 ;; 1x multiple initially
      }
    )
    
    (var-set total-funds-created fund-id)
    (ok fund-id)
  )
)

;; Invest in a fund and receive tokens
(define-public (invest-in-fund (fund-id uint) (amount uint))
  (let
    (
      (fund (unwrap! (map-get? funds { fund-id: fund-id }) err-fund-not-found))
      (nav-per-token (get nav-per-token fund))
      (tokens-to-mint (/ (* amount u1000000) nav-per-token))
      (investor-data (default-to
        { tokens-held: u0, total-invested: u0, total-returned: u0, last-activity: u0 }
        (map-get? fund-investors { fund-id: fund-id, investor: tx-sender })
      ))
    )
    (asserts! (>= amount minimum-investment) err-minimum-investment)
    (asserts! (is-eq (get status fund) "active") err-fund-not-found)
    (asserts! (var-get trading-enabled) err-trading-suspended)
    
    ;; Transfer STX to contract
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    ;; Mint tokens to investor
    (try! (ft-mint? vc-fund-token tokens-to-mint tx-sender))
    
    ;; Update fund data
    (map-set funds
      { fund-id: fund-id }
      (merge fund {
        total-invested: (+ (get total-invested fund) amount),
        token-supply: (+ (get token-supply fund) tokens-to-mint)
      })
    )
    
    ;; Update investor data
    (map-set fund-investors
      { fund-id: fund-id, investor: tx-sender }
      {
        tokens-held: (+ (get tokens-held investor-data) tokens-to-mint),
        total-invested: (+ (get total-invested investor-data) amount),
        total-returned: (get total-returned investor-data),
        last-activity: block-height
      }
    )
    
    ;; Update total AUM
    (var-set total-aum (+ (var-get total-aum) amount))
    
    (ok tokens-to-mint)
  )
)

;; Add a portfolio company investment
(define-public (add-portfolio-investment 
  (fund-id uint) 
  (company-id uint)
  (company-name (string-ascii 50))
  (investment-amount uint)
  (initial-valuation uint)
)
  (let
    (
      (fund (unwrap! (map-get? funds { fund-id: fund-id }) err-fund-not-found))
    )
    (asserts! (is-eq tx-sender (get manager fund)) err-unauthorized)
    (asserts! (>= (get total-invested fund) investment-amount) err-insufficient-balance)
    
    (map-set portfolio-companies
      { fund-id: fund-id, company-id: company-id }
      {
        name: company-name,
        investment-amount: investment-amount,
        current-valuation: initial-valuation,
        investment-date: block-height,
        status: "active",
        exit-value: u0
      }
    )
    
    ;; Update fund performance
    (let
      (
        (performance (unwrap! (map-get? fund-performance { fund-id: fund-id }) err-fund-not-found))
      )
      (map-set fund-performance
        { fund-id: fund-id }
        (merge performance {
          total-investments: (+ (get total-investments performance) u1),
          active-investments: (+ (get active-investments performance) u1)
        })
      )
    )
    
    (ok true)
  )
)

;; Record an exit from a portfolio company
(define-public (record-exit (fund-id uint) (company-id uint) (exit-value uint))
  (let
    (
      (fund (unwrap! (map-get? funds { fund-id: fund-id }) err-fund-not-found))
      (company (unwrap! (map-get? portfolio-companies { fund-id: fund-id, company-id: company-id }) err-portfolio-not-found))
      (performance (unwrap! (map-get? fund-performance { fund-id: fund-id }) err-fund-not-found))
    )
    (asserts! (is-eq tx-sender (get manager fund)) err-unauthorized)
    (asserts! (is-eq (get status company) "active") err-portfolio-not-found)
    
    ;; Update company status
    (map-set portfolio-companies
      { fund-id: fund-id, company-id: company-id }
      (merge company {
        status: "exited",
        exit-value: exit-value
      })
    )
    
    ;; Update performance metrics
    (map-set fund-performance
      { fund-id: fund-id }
      (merge performance {
        active-investments: (- (get active-investments performance) u1),
        successful-exits: (+ (get successful-exits performance) u1),
        total-exit-value: (+ (get total-exit-value performance) exit-value)
      })
    )
    
    ;; Update fund returns
    (map-set funds
      { fund-id: fund-id }
      (merge fund {
        total-returned: (+ (get total-returned fund) exit-value)
      })
    )
    
    (ok true)
  )
)

;; Distribute returns to token holders
(define-public (create-distribution (fund-id uint) (amount-per-token uint) (distribution-id uint))
  (let
    (
      (fund (unwrap! (map-get? funds { fund-id: fund-id }) err-fund-not-found))
    )
    (asserts! (is-eq tx-sender (get manager fund)) err-unauthorized)
    (asserts! (> amount-per-token u0) err-invalid-amount)
    
    (map-set pending-distributions
      { fund-id: fund-id, distribution-id: distribution-id }
      {
        amount-per-token: amount-per-token,
        distribution-date: block-height,
        claimed-amount: u0,
        total-eligible-tokens: (get token-supply fund)
      }
    )
    
    (ok true)
  )
)

;; Claim distribution
(define-public (claim-distribution (fund-id uint) (distribution-id uint))
  (let
    (
      (distribution (unwrap! (map-get? pending-distributions { fund-id: fund-id, distribution-id: distribution-id }) err-distribution-failed))
      (investor-data (unwrap! (map-get? fund-investors { fund-id: fund-id, investor: tx-sender }) err-unauthorized))
      (claim-record (default-to { claimed: false, claim-date: u0 } 
                     (map-get? investor-claims { fund-id: fund-id, distribution-id: distribution-id, investor: tx-sender })))
      (payout-amount (* (get tokens-held investor-data) (get amount-per-token distribution)))
    )
    (asserts! (not (get claimed claim-record)) err-distribution-failed)
    (asserts! (> (get tokens-held investor-data) u0) err-insufficient-balance)
    
    ;; Transfer payout
    (try! (as-contract (stx-transfer? payout-amount tx-sender tx-sender)))
    
    ;; Mark as claimed
    (map-set investor-claims
      { fund-id: fund-id, distribution-id: distribution-id, investor: tx-sender }
      { claimed: true, claim-date: block-height }
    )
    
    ;; Update distribution tracking
    (map-set pending-distributions
      { fund-id: fund-id, distribution-id: distribution-id }
      (merge distribution {
        claimed-amount: (+ (get claimed-amount distribution) payout-amount)
      })
    )
    
    ;; Update investor returns
    (map-set fund-investors
      { fund-id: fund-id, investor: tx-sender }
      (merge investor-data {
        total-returned: (+ (get total-returned investor-data) payout-amount)
      })
    )
    
    (ok payout-amount)
  )
)

;; Transfer tokens between users
(define-public (transfer (amount uint) (sender principal) (recipient principal) (memo (optional (buff 34))))
  (begin
    (asserts! (or (is-eq tx-sender sender) (is-eq contract-caller sender)) err-unauthorized)
    (asserts! (not (is-eq sender recipient)) err-invalid-recipient)
    (asserts! (var-get trading-enabled) err-trading-suspended)
    (ft-transfer? vc-fund-token amount sender recipient)
  )
)

;; read only functions

(define-read-only (get-name)
  (ok (var-get token-name))
)

(define-read-only (get-symbol)
  (ok (var-get token-symbol))
)

(define-read-only (get-decimals)
  (ok (var-get token-decimals))
)

(define-read-only (get-balance (who principal))
  (ok (ft-get-balance vc-fund-token who))
)

(define-read-only (get-total-supply)
  (ok (ft-get-supply vc-fund-token))
)

(define-read-only (get-fund-details (fund-id uint))
  (map-get? funds { fund-id: fund-id })
)

(define-read-only (get-investor-position (fund-id uint) (investor principal))
  (map-get? fund-investors { fund-id: fund-id, investor: investor })
)

(define-read-only (get-portfolio-company (fund-id uint) (company-id uint))
  (map-get? portfolio-companies { fund-id: fund-id, company-id: company-id })
)

(define-read-only (get-fund-performance (fund-id uint))
  (map-get? fund-performance { fund-id: fund-id })
)

(define-read-only (get-total-aum)
  (var-get total-aum)
)

(define-read-only (get-total-funds)
  (var-get total-funds-created)
)

(define-read-only (calculate-nav (fund-id uint))
  (let
    (
      (fund (unwrap! (map-get? funds { fund-id: fund-id }) (err u0)))
      (performance (unwrap! (map-get? fund-performance { fund-id: fund-id }) (err u0)))
      (total-value (+ (get total-invested fund) (get total-exit-value performance)))
      (total-tokens (get token-supply fund))
    )
    (if (> total-tokens u0)
      (ok (/ (* total-value u1000000) total-tokens))
      (ok u1000000)
    )
  )
)

;; private functions

(define-private (update-fund-nav (fund-id uint))
  (let
    (
      (fund (unwrap! (map-get? funds { fund-id: fund-id }) (err u0)))
      (new-nav (unwrap! (calculate-nav fund-id) (err u0)))
    )
    (map-set funds
      { fund-id: fund-id }
      (merge fund { nav-per-token: new-nav })
    )
    (ok new-nav)
  )
)

(define-private (calculate-management-fee (amount uint))
  (/ (* amount management-fee-rate) u10000)
)
