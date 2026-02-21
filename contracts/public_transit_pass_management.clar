;; title: public_transit_pass_management
;; version: 1.0.0
;; summary: Smart contract for Public Transit Pass Management

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-PASS-NOT-FOUND (err u101))
(define-constant ERR-INSUFFICIENT-BALANCE (err u102))
(define-constant ERR-PASS-EXPIRED (err u103))
(define-constant ERR-INVALID-AMOUNT (err u104))
(define-constant ERR-ALREADY-REGISTERED (err u105))
(define-constant ERR-INVALID-OPERATOR (err u106))

(define-data-var next-pass-id uint u0)
(define-data-var total-passes uint u0)
(define-data-var platform-fee uint u100)

(define-map passes
  { pass-id: uint }
  {
    owner: principal,
    pass-type: (string-ascii 32),
    balance: uint,
    created-at: uint,
    expires-at: uint,
    is-active: bool
  }
)

(define-map user-passes
  { user: principal }
  { pass-ids: (list 50 uint) }
)

(define-map transit-operators
  { operator: principal }
  {
    name: (string-ascii 64),
    is-approved: bool,
    total-transactions: uint
  }
)

(define-map pass-transactions
  { transaction-id: uint }
  {
    pass-id: uint,
    operator: principal,
    amount: uint,
    timestamp: uint,
    transaction-type: (string-ascii 16)
  }
)

(define-data-var next-transaction-id uint u0)

(define-read-only (get-pass-details (pass-id uint))
  (map-get? passes { pass-id: pass-id })
)

(define-read-only (get-user-passes (user principal))
  (map-get? user-passes { user: user })
)

(define-read-only (get-operator-info (operator principal))
  (map-get? transit-operators { operator: operator })
)

(define-read-only (is-pass-valid (pass-id uint))
  (let (
    (pass (map-get? passes { pass-id: pass-id }))
  )
    (if (is-none pass)
      false
      (let (
        (pass-data (unwrap-panic pass))
      )
        (and
          (get is-active pass-data)
          (< burn-block-height (get expires-at pass-data))
        )
      )
    )
  )
)

(define-read-only (get-pass-balance (pass-id uint))
  (let (
    (pass (map-get? passes { pass-id: pass-id }))
  )
    (if (is-none pass)
      (err u0)
      (ok (get balance (unwrap-panic pass)))
    )
  )
)

(define-public (issue-pass (pass-type (string-ascii 32)) (initial-balance uint) (validity-period uint))
  (let (
    (new-pass-id (var-get next-pass-id))
    (expiration-height (+ burn-block-height validity-period))
  )
    (asserts! (> initial-balance u0) ERR-INVALID-AMOUNT)
    (asserts! (> validity-period u0) ERR-INVALID-AMOUNT)
    (map-set passes
      { pass-id: new-pass-id }
      {
        owner: tx-sender,
        pass-type: pass-type,
        balance: initial-balance,
        created-at: burn-block-height,
        expires-at: expiration-height,
        is-active: true
      }
    )
    (let (
      (existing-passes (default-to { pass-ids: (list) } (map-get? user-passes { user: tx-sender })))
    )
      (map-set user-passes
        { user: tx-sender }
        { pass-ids: (unwrap! (as-max-len? (append (get pass-ids existing-passes) new-pass-id) u50) ERR-INVALID-AMOUNT) }
      )
    )
    (var-set next-pass-id (+ new-pass-id u1))
    (var-set total-passes (+ (var-get total-passes) u1))
    (ok new-pass-id)
  )
)

(define-public (register-operator (operator principal) (name (string-ascii 64)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (asserts! (is-none (map-get? transit-operators { operator: operator })) ERR-ALREADY-REGISTERED)
    (map-set transit-operators
      { operator: operator }
      {
        name: name,
        is-approved: true,
        total-transactions: u0
      }
    )
    (ok true)
  )
)

(define-public (use-pass (pass-id uint) (operator principal) (amount uint))
  (let (
    (pass (unwrap! (map-get? passes { pass-id: pass-id }) ERR-PASS-NOT-FOUND))
    (operator-info (unwrap! (map-get? transit-operators { operator: operator }) ERR-INVALID-OPERATOR))
  )
    (asserts! (is-eq (get is-active pass) true) ERR-UNAUTHORIZED)
    (asserts! (< burn-block-height (get expires-at pass)) ERR-PASS-EXPIRED)
    (asserts! (>= (get balance pass) amount) ERR-INSUFFICIENT-BALANCE)
    (asserts! (get is-approved operator-info) ERR-INVALID-OPERATOR)
    (let (
      (new-balance (- (get balance pass) amount))
      (transaction-id (var-get next-transaction-id))
    )
      (map-set passes
        { pass-id: pass-id }
        (merge pass { balance: new-balance })
      )
      (map-set pass-transactions
        { transaction-id: transaction-id }
        {
          pass-id: pass-id,
          operator: operator,
          amount: amount,
          timestamp: burn-block-height,
          transaction-type: "fare"
        }
      )
      (map-set transit-operators
        { operator: operator }
        (merge operator-info { total-transactions: (+ (get total-transactions operator-info) u1) })
      )
      (var-set next-transaction-id (+ transaction-id u1))
      (ok transaction-id)
    )
  )
)

(define-public (top-up-pass (pass-id uint) (amount uint))
  (let (
    (pass (unwrap! (map-get? passes { pass-id: pass-id }) ERR-PASS-NOT-FOUND))
  )
    (asserts! (is-eq (get owner pass) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (asserts! (< burn-block-height (get expires-at pass)) ERR-PASS-EXPIRED)
    (let (
      (new-balance (+ (get balance pass) amount))
    )
      (map-set passes
        { pass-id: pass-id }
        (merge pass { balance: new-balance })
      )
      (ok new-balance)
    )
  )
)

(define-public (revoke-pass (pass-id uint))
  (let (
    (pass (unwrap! (map-get? passes { pass-id: pass-id }) ERR-PASS-NOT-FOUND))
  )
    (asserts! (is-eq (get owner pass) tx-sender) ERR-UNAUTHORIZED)
    (map-set passes
      { pass-id: pass-id }
      (merge pass { is-active: false })
    )
    (ok true)
  )
)
