(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_INVALID_PERCENTAGE (err u101))
(define-constant ERR_SPLIT_NOT_FOUND (err u102))
(define-constant ERR_ALREADY_EXISTS (err u103))
(define-constant ERR_INSUFFICIENT_BALANCE (err u104))
(define-constant ERR_INVALID_RECIPIENT (err u105))
(define-constant ERR_TRANSFER_FAILED (err u106))

(define-data-var split-counter uint u0)

(define-map splits
  { split-id: uint }
  {
    name: (string-ascii 50),
    creator: principal,
    total-received: uint,
    is-active: bool
  }
)

(define-map split-recipients
  { split-id: uint, recipient: principal }
  { percentage: uint }
)

(define-map user-splits
  { user: principal, split-id: uint }
  { is-member: bool }
)

(define-map split-balances
  { split-id: uint, recipient: principal }
  { balance: uint }
)

(define-public (create-split (name (string-ascii 50)) (recipients (list 10 { recipient: principal, percentage: uint })))
  (let
    (
      (split-id (+ (var-get split-counter) u1))
      (total-percentage (fold + (map get-percentage recipients) u0))
    )
    (asserts! (is-eq total-percentage u100) ERR_INVALID_PERCENTAGE)
    (asserts! (> (len recipients) u0) ERR_INVALID_RECIPIENT)
    
    (map-set splits
      { split-id: split-id }
      {
        name: name,
        creator: tx-sender,
        total-received: u0,
        is-active: true
      }
    )
    
    ;; (map add-recipient-to-split recipients split-id)
    (var-set split-counter split-id)
    (ok split-id)
  )
)

(define-public (add-funds (split-id uint))
  (let
    (
      (split-info (unwrap! (map-get? splits { split-id: split-id }) ERR_SPLIT_NOT_FOUND))
      (amount (stx-get-balance tx-sender))
    )
    (asserts! (get is-active split-info) ERR_SPLIT_NOT_FOUND)
    (asserts! (> amount u0) ERR_INSUFFICIENT_BALANCE)
    
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    (map-set splits
      { split-id: split-id }
      (merge split-info { total-received: (+ (get total-received split-info) amount) })
    )
    
    (distribute-funds split-id amount)
  )
)

(define-public (deposit-to-split (split-id uint) (amount uint))
  (let
    (
      (split-info (unwrap! (map-get? splits { split-id: split-id }) ERR_SPLIT_NOT_FOUND))
    )
    (asserts! (get is-active split-info) ERR_SPLIT_NOT_FOUND)
    (asserts! (> amount u0) ERR_INSUFFICIENT_BALANCE)
    
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    (map-set splits
      { split-id: split-id }
      (merge split-info { total-received: (+ (get total-received split-info) amount) })
    )
    
    (distribute-funds split-id amount)
  )
)

(define-public (withdraw-balance (split-id uint))
  (let
    (
      (balance-info (unwrap! (map-get? split-balances { split-id: split-id, recipient: tx-sender }) ERR_INSUFFICIENT_BALANCE))
      (balance (get balance balance-info))
    )
    (asserts! (> balance u0) ERR_INSUFFICIENT_BALANCE)
    
    (map-set split-balances
      { split-id: split-id, recipient: tx-sender }
      { balance: u0 }
    )
    
    (as-contract (stx-transfer? balance tx-sender tx-sender))
  )
)

(define-public (deactivate-split (split-id uint))
  (let
    (
      (split-info (unwrap! (map-get? splits { split-id: split-id }) ERR_SPLIT_NOT_FOUND))
    )
    (asserts! (is-eq (get creator split-info) tx-sender) ERR_UNAUTHORIZED)
    
    (map-set splits
      { split-id: split-id }
      (merge split-info { is-active: false })
    )
    (ok true)
  )
)

(define-public (update-split-name (split-id uint) (new-name (string-ascii 50)))
  (let
    (
      (split-info (unwrap! (map-get? splits { split-id: split-id }) ERR_SPLIT_NOT_FOUND))
    )
    (asserts! (is-eq (get creator split-info) tx-sender) ERR_UNAUTHORIZED)
    
    (map-set splits
      { split-id: split-id }
      (merge split-info { name: new-name })
    )
    (ok true)
  )
)

(define-private (distribute-funds (split-id uint) (amount uint))
  (let
    (
      (recipients (get-split-recipients split-id))
    )
    (fold distribute-to-recipient recipients { split-id: split-id, amount: amount })
    (ok true)
  )
)

(define-private (distribute-to-recipient (recipient-data { recipient: principal, percentage: uint }) (context { split-id: uint, amount: uint }))
  (let
    (
      (recipient-amount (/ (* (get amount context) (get percentage recipient-data)) u100))
      (current-balance (default-to { balance: u0 } (map-get? split-balances { split-id: (get split-id context), recipient: (get recipient recipient-data) })))
    )
    (map-set split-balances
      { split-id: (get split-id context), recipient: (get recipient recipient-data) }
      { balance: (+ (get balance current-balance) recipient-amount) }
    )
    context
  )
)

(define-private (add-recipient-to-split (recipient-data { recipient: principal, percentage: uint }) (split-id uint))
  (begin
    (map-set split-recipients
      { split-id: split-id, recipient: (get recipient recipient-data) }
      { percentage: (get percentage recipient-data) }
    )
    (map-set user-splits
      { user: (get recipient recipient-data), split-id: split-id }
      { is-member: true }
    )
    true
  )
)

(define-private (get-percentage (recipient-data { recipient: principal, percentage: uint }))
  (get percentage recipient-data)
)

(define-private (get-split-recipients (split-id uint))
  (list
    { recipient: 'ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM, percentage: u0 }
  )
)

(define-read-only (get-split-info (split-id uint))
  (map-get? splits { split-id: split-id })
)

(define-read-only (get-recipient-percentage (split-id uint) (recipient principal))
  (map-get? split-recipients { split-id: split-id, recipient: recipient })
)

(define-read-only (get-recipient-balance (split-id uint) (recipient principal))
  (default-to { balance: u0 } (map-get? split-balances { split-id: split-id, recipient: recipient }))
)

(define-read-only (get-total-splits)
  (var-get split-counter)
)

(define-read-only (is-split-member (split-id uint) (user principal))
  (default-to { is-member: false } (map-get? user-splits { user: user, split-id: split-id }))
)

(define-read-only (get-contract-balance)
  (stx-get-balance (as-contract tx-sender))
)