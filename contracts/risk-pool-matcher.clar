;; Risk Pool Matcher Smart Contract
;; Analyzes risk profiles, matches to pools, coordinates underwriting, manages policies, settles claims

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-insufficient-capacity (err u103))
(define-constant err-policy-expired (err u104))
(define-constant err-claim-denied (err u105))

;; Policy Status
(define-constant status-pending u1)
(define-constant status-active u2)
(define-constant status-expired u3)
(define-constant status-claimed u4)

;; Data Variables
(define-data-var pool-nonce uint u0)
(define-data-var policy-nonce uint u0)
(define-data-var claim-nonce uint u0)

;; Data Maps

;; Risk Pools
(define-map risk-pools
  { pool-id: uint }
  {
    underwriter: principal,
    pool-name: (string-ascii 100),
    risk-category: (string-ascii 50),
    total-capacity: uint,
    available-capacity: uint,
    min-premium: uint,
    active: bool,
    policies-underwritten: uint,
    claims-paid: uint
  }
)

;; Policies
(define-map policies
  { policy-id: uint }
  {
    policyholder: principal,
    pool-id: uint,
    coverage-amount: uint,
    premium-amount: uint,
    risk-score: uint,
    start-date: uint,
    end-date: uint,
    status: uint,
    terms: (string-ascii 500)
  }
)

;; Claims
(define-map claims
  { claim-id: uint }
  {
    policy-id: uint,
    claimant: principal,
    claim-amount: uint,
    description: (string-ascii 500),
    approved: bool,
    paid: bool,
    filed-at: uint,
    processed-at: (optional uint)
  }
)

;; Pool Capital
(define-map pool-capital
  { pool-id: uint, investor: principal }
  { amount: uint, returns: uint }
)

;; Read-only functions

(define-read-only (get-pool (pool-id uint))
  (map-get? risk-pools { pool-id: pool-id })
)

(define-read-only (get-policy (policy-id uint))
  (map-get? policies { policy-id: policy-id })
)

(define-read-only (get-claim (claim-id uint))
  (map-get? claims { claim-id: claim-id })
)

(define-read-only (get-pool-capacity (pool-id uint))
  (match (map-get? risk-pools { pool-id: pool-id })
    pool (ok (get available-capacity pool))
    err-not-found
  )
)

;; Public functions

;; Create risk pool
(define-public (create-risk-pool
    (pool-name (string-ascii 100))
    (risk-category (string-ascii 50))
    (total-capacity uint)
    (min-premium uint)
  )
  (let
    (
      (new-pool-id (+ (var-get pool-nonce) u1))
    )
    (map-set risk-pools
      { pool-id: new-pool-id }
      {
        underwriter: tx-sender,
        pool-name: pool-name,
        risk-category: risk-category,
        total-capacity: total-capacity,
        available-capacity: total-capacity,
        min-premium: min-premium,
        active: true,
        policies-underwritten: u0,
        claims-paid: u0
      }
    )
    
    (var-set pool-nonce new-pool-id)
    (ok new-pool-id)
  )
)

;; Add capital to pool
(define-public (add-pool-capital (pool-id uint) (amount uint))
  (let
    (
      (pool (unwrap! (map-get? risk-pools { pool-id: pool-id }) err-not-found))
      (existing-capital (default-to { amount: u0, returns: u0 }
        (map-get? pool-capital { pool-id: pool-id, investor: tx-sender })))
    )
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    (map-set pool-capital
      { pool-id: pool-id, investor: tx-sender }
      {
        amount: (+ (get amount existing-capital) amount),
        returns: (get returns existing-capital)
      }
    )
    
    (map-set risk-pools
      { pool-id: pool-id }
      (merge pool {
        total-capacity: (+ (get total-capacity pool) amount),
        available-capacity: (+ (get available-capacity pool) amount)
      })
    )
    
    (ok true)
  )
)

;; Request policy (matches to pool)
(define-public (request-policy
    (pool-id uint)
    (coverage-amount uint)
    (risk-score uint)
    (duration uint)
    (terms (string-ascii 500))
  )
  (let
    (
      (pool (unwrap! (map-get? risk-pools { pool-id: pool-id }) err-not-found))
      (new-policy-id (+ (var-get policy-nonce) u1))
      (premium (/ (* coverage-amount risk-score) u1000))
    )
    (asserts! (get active pool) err-not-found)
    (asserts! (>= premium (get min-premium pool)) err-unauthorized)
    (asserts! (>= (get available-capacity pool) coverage-amount) err-insufficient-capacity)
    
    ;; Pay premium
    (try! (stx-transfer? premium tx-sender (as-contract tx-sender)))
    
    (map-set policies
      { policy-id: new-policy-id }
      {
        policyholder: tx-sender,
        pool-id: pool-id,
        coverage-amount: coverage-amount,
        premium-amount: premium,
        risk-score: risk-score,
        start-date: block-height,
        end-date: (+ block-height duration),
        status: status-active,
        terms: terms
      }
    )
    
    ;; Update pool
    (map-set risk-pools
      { pool-id: pool-id }
      (merge pool {
        available-capacity: (- (get available-capacity pool) coverage-amount),
        policies-underwritten: (+ (get policies-underwritten pool) u1)
      })
    )
    
    (var-set policy-nonce new-policy-id)
    (ok new-policy-id)
  )
)

;; File claim
(define-public (file-claim
    (policy-id uint)
    (claim-amount uint)
    (description (string-ascii 500))
  )
  (let
    (
      (policy (unwrap! (map-get? policies { policy-id: policy-id }) err-not-found))
      (new-claim-id (+ (var-get claim-nonce) u1))
    )
    (asserts! (is-eq tx-sender (get policyholder policy)) err-unauthorized)
    (asserts! (is-eq (get status policy) status-active) err-policy-expired)
    (asserts! (< block-height (get end-date policy)) err-policy-expired)
    (asserts! (<= claim-amount (get coverage-amount policy)) err-unauthorized)
    
    (map-set claims
      { claim-id: new-claim-id }
      {
        policy-id: policy-id,
        claimant: tx-sender,
        claim-amount: claim-amount,
        description: description,
        approved: false,
        paid: false,
        filed-at: block-height,
        processed-at: none
      }
    )
    
    (var-set claim-nonce new-claim-id)
    (ok new-claim-id)
  )
)

;; Process claim (underwriter)
(define-public (process-claim (claim-id uint) (approved bool))
  (let
    (
      (claim (unwrap! (map-get? claims { claim-id: claim-id }) err-not-found))
      (policy (unwrap! (map-get? policies { policy-id: (get policy-id claim) }) err-not-found))
      (pool (unwrap! (map-get? risk-pools { pool-id: (get pool-id policy) }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get underwriter pool)) err-unauthorized)
    
    (if approved
      (begin
        ;; Pay claim
        (try! (as-contract (stx-transfer? 
          (get claim-amount claim)
          tx-sender
          (get claimant claim)
        )))
        
        ;; Update claim
        (map-set claims
          { claim-id: claim-id }
          (merge claim {
            approved: true,
            paid: true,
            processed-at: (some block-height)
          })
        )
        
        ;; Update policy
        (map-set policies
          { policy-id: (get policy-id claim) }
          (merge policy { status: status-claimed })
        )
        
        ;; Update pool
        (map-set risk-pools
          { pool-id: (get pool-id policy) }
          (merge pool {
            available-capacity: (+ (get available-capacity pool) 
              (- (get coverage-amount policy) (get claim-amount claim))),
            claims-paid: (+ (get claims-paid pool) u1)
          })
        )
        
        (ok true)
      )
      (begin
        ;; Deny claim
        (map-set claims
          { claim-id: claim-id }
          (merge claim {
            approved: false,
            processed-at: (some block-height)
          })
        )
        (ok false)
      )
    )
  )
)

;; Cancel policy
(define-public (cancel-policy (policy-id uint))
  (let
    (
      (policy (unwrap! (map-get? policies { policy-id: policy-id }) err-not-found))
      (pool (unwrap! (map-get? risk-pools { pool-id: (get pool-id policy) }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get policyholder policy)) err-unauthorized)
    (asserts! (is-eq (get status policy) status-active) err-policy-expired)
    
    (map-set policies
      { policy-id: policy-id }
      (merge policy { status: status-expired })
    )
    
    ;; Restore capacity
    (map-set risk-pools
      { pool-id: (get pool-id policy) }
      (merge pool {
        available-capacity: (+ (get available-capacity pool) (get coverage-amount policy))
      })
    )
    
    (ok true)
  )
)


;; title: risk-pool-matcher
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

