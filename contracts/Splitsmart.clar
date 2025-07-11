(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_INVALID_PERCENTAGE (err u101))
(define-constant ERR_SPLIT_NOT_FOUND (err u102))
(define-constant ERR_ALREADY_EXISTS (err u103))
(define-constant ERR_INSUFFICIENT_BALANCE (err u104))
(define-constant ERR_INVALID_RECIPIENT (err u105))
(define-constant ERR_TRANSFER_FAILED (err u106))
(define-constant ERR_ESCROW_NOT_FOUND (err u107))
(define-constant ERR_MILESTONE_NOT_FOUND (err u108))
(define-constant ERR_ESCROW_COMPLETED (err u109))
(define-constant ERR_MILESTONE_COMPLETED (err u110))
(define-constant ERR_INVALID_MILESTONE (err u111))
(define-constant ERR_DISPUTE_ACTIVE (err u112))
(define-constant ERR_ESCROW_EXPIRED (err u113))
(define-constant ERR_INVALID_PARTIES (err u114))

(define-data-var split-counter uint u0)
(define-data-var escrow-counter uint u0)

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

(define-map escrow-agreements
  { escrow-id: uint }
  {
    payer: principal,
    payee: principal,
    total-amount: uint,
    locked-amount: uint,
    description: (string-ascii 100),
    deadline: uint,
    is-active: bool,
    is-completed: bool,
    dispute-active: bool,
    dispute-resolver: (optional principal)
  }
)

(define-map escrow-milestones
  { escrow-id: uint, milestone-id: uint }
  {
    description: (string-ascii 100),
    amount: uint,
    is-completed: bool,
    completion-time: (optional uint),
    approved-by-payer: bool,
    approved-by-payee: bool
  }
)

(define-map escrow-disputes
  { escrow-id: uint }
  {
    initiated-by: principal,
    reason: (string-ascii 200),
    initiated-at: uint,
    resolved: bool,
    resolution: (optional (string-ascii 200))
  }
)

(define-public (create-escrow (payee principal) (total-amount uint) (description (string-ascii 100)) (deadline uint) (milestones (list 10 { description: (string-ascii 100), amount: uint })))
  (let
    (
      (escrow-id (+ (var-get escrow-counter) u1))
      (total-milestone-amount (fold + (map get-milestone-amount milestones) u0))
    )
    (asserts! (not (is-eq tx-sender payee)) ERR_INVALID_PARTIES)
    (asserts! (is-eq total-milestone-amount total-amount) ERR_INVALID_MILESTONE)
    (asserts! (> deadline stacks-block-height) ERR_ESCROW_EXPIRED)
    (asserts! (> (len milestones) u0) ERR_INVALID_MILESTONE)
    (asserts! (>= (stx-get-balance tx-sender) total-amount) ERR_INSUFFICIENT_BALANCE)
    
    (try! (stx-transfer? total-amount tx-sender (as-contract tx-sender)))
    
    (map-set escrow-agreements
      { escrow-id: escrow-id }
      {
        payer: tx-sender,
        payee: payee,
        total-amount: total-amount,
        locked-amount: total-amount,
        description: description,
        deadline: deadline,
        is-active: true,
        is-completed: false,
        dispute-active: false,
        dispute-resolver: none
      }
    )
    
    (fold create-milestone-entry milestones { escrow-id: escrow-id, milestone-counter: u0 })
    (var-set escrow-counter escrow-id)
    (ok escrow-id)
  )
)

(define-public (complete-milestone (escrow-id uint) (milestone-id uint))
  (let
    (
      (escrow-info (unwrap! (map-get? escrow-agreements { escrow-id: escrow-id }) ERR_ESCROW_NOT_FOUND))
      (milestone-info (unwrap! (map-get? escrow-milestones { escrow-id: escrow-id, milestone-id: milestone-id }) ERR_MILESTONE_NOT_FOUND))
    )
    (asserts! (get is-active escrow-info) ERR_ESCROW_COMPLETED)
    (asserts! (not (get is-completed milestone-info)) ERR_MILESTONE_COMPLETED)
    (asserts! (not (get dispute-active escrow-info)) ERR_DISPUTE_ACTIVE)
    (asserts! (or (is-eq tx-sender (get payer escrow-info)) (is-eq tx-sender (get payee escrow-info))) ERR_UNAUTHORIZED)
    (asserts! (< stacks-block-height (get deadline escrow-info)) ERR_ESCROW_EXPIRED)
    
    (map-set escrow-milestones
      { escrow-id: escrow-id, milestone-id: milestone-id }
      (merge milestone-info 
        {
          is-completed: true,
          completion-time: (some stacks-block-height),
          approved-by-payer: (if (is-eq tx-sender (get payer escrow-info)) true (get approved-by-payer milestone-info)),
          approved-by-payee: (if (is-eq tx-sender (get payee escrow-info)) true (get approved-by-payee milestone-info))
        }
      )
    )
    (ok true)
  )
)

(define-public (release-milestone-funds (escrow-id uint) (milestone-id uint))
  (let
    (
      (escrow-info (unwrap! (map-get? escrow-agreements { escrow-id: escrow-id }) ERR_ESCROW_NOT_FOUND))
      (milestone-info (unwrap! (map-get? escrow-milestones { escrow-id: escrow-id, milestone-id: milestone-id }) ERR_MILESTONE_NOT_FOUND))
    )
    (asserts! (get is-active escrow-info) ERR_ESCROW_COMPLETED)
    (asserts! (get is-completed milestone-info) ERR_MILESTONE_COMPLETED)
    (asserts! (get approved-by-payer milestone-info) ERR_UNAUTHORIZED)
    (asserts! (get approved-by-payee milestone-info) ERR_UNAUTHORIZED)
    (asserts! (not (get dispute-active escrow-info)) ERR_DISPUTE_ACTIVE)
    (asserts! (>= (get locked-amount escrow-info) (get amount milestone-info)) ERR_INSUFFICIENT_BALANCE)
    
    (try! (as-contract (stx-transfer? (get amount milestone-info) tx-sender (get payee escrow-info))))
    
    (map-set escrow-agreements
      { escrow-id: escrow-id }
      (merge escrow-info { locked-amount: (- (get locked-amount escrow-info) (get amount milestone-info)) })
    )
    
    (let
      (
        (updated-escrow (unwrap! (map-get? escrow-agreements { escrow-id: escrow-id }) ERR_ESCROW_NOT_FOUND))
      )
      (if (is-eq (get locked-amount updated-escrow) u0)
        (map-set escrow-agreements
          { escrow-id: escrow-id }
          (merge updated-escrow { is-completed: true, is-active: false })
        )
        true
      )
    )
    (ok true)
  )
)

(define-public (initiate-dispute (escrow-id uint) (reason (string-ascii 200)))
  (let
    (
      (escrow-info (unwrap! (map-get? escrow-agreements { escrow-id: escrow-id }) ERR_ESCROW_NOT_FOUND))
    )
    (asserts! (get is-active escrow-info) ERR_ESCROW_COMPLETED)
    (asserts! (not (get dispute-active escrow-info)) ERR_DISPUTE_ACTIVE)
    (asserts! (or (is-eq tx-sender (get payer escrow-info)) (is-eq tx-sender (get payee escrow-info))) ERR_UNAUTHORIZED)
    
    (map-set escrow-disputes
      { escrow-id: escrow-id }
      {
        initiated-by: tx-sender,
        reason: reason,
        initiated-at: stacks-block-height,
        resolved: false,
        resolution: none
      }
    )
    
    (map-set escrow-agreements
      { escrow-id: escrow-id }
      (merge escrow-info { dispute-active: true })
    )
    (ok true)
  )
)

(define-public (resolve-dispute (escrow-id uint) (resolution (string-ascii 200)) (refund-percentage uint))
  (let
    (
      (escrow-info (unwrap! (map-get? escrow-agreements { escrow-id: escrow-id }) ERR_ESCROW_NOT_FOUND))
      (dispute-info (unwrap! (map-get? escrow-disputes { escrow-id: escrow-id }) ERR_ESCROW_NOT_FOUND))
    )
    (asserts! (get dispute-active escrow-info) ERR_DISPUTE_ACTIVE)
    (asserts! (not (get resolved dispute-info)) ERR_ESCROW_COMPLETED)
    (asserts! (or (is-eq tx-sender (get payer escrow-info)) (is-eq tx-sender (get payee escrow-info))) ERR_UNAUTHORIZED)
    (asserts! (<= refund-percentage u100) ERR_INVALID_PERCENTAGE)
    
    (let
      (
        (refund-amount (/ (* (get locked-amount escrow-info) refund-percentage) u100))
        (payee-amount (- (get locked-amount escrow-info) refund-amount))
      )
      (if (> refund-amount u0)
        (try! (as-contract (stx-transfer? refund-amount tx-sender (get payer escrow-info))))
        true
      )
      (if (> payee-amount u0)
        (try! (as-contract (stx-transfer? payee-amount tx-sender (get payee escrow-info))))
        true
      )
    )
    
    (map-set escrow-disputes
      { escrow-id: escrow-id }
      (merge dispute-info { resolved: true, resolution: (some resolution) })
    )
    
    (map-set escrow-agreements
      { escrow-id: escrow-id }
      (merge escrow-info { dispute-active: false, is-completed: true, is-active: false, locked-amount: u0 })
    )
    (ok true)
  )
)

(define-public (cancel-escrow (escrow-id uint))
  (let
    (
      (escrow-info (unwrap! (map-get? escrow-agreements { escrow-id: escrow-id }) ERR_ESCROW_NOT_FOUND))
    )
    (asserts! (get is-active escrow-info) ERR_ESCROW_COMPLETED)
    (asserts! (not (get dispute-active escrow-info)) ERR_DISPUTE_ACTIVE)
    (asserts! (or (is-eq tx-sender (get payer escrow-info)) (>= stacks-block-height (get deadline escrow-info))) ERR_UNAUTHORIZED)
    
    (try! (as-contract (stx-transfer? (get locked-amount escrow-info) tx-sender (get payer escrow-info))))
    
    (map-set escrow-agreements
      { escrow-id: escrow-id }
      (merge escrow-info { is-active: false, is-completed: true, locked-amount: u0 })
    )
    (ok true)
  )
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

(define-private (get-milestone-amount (milestone-data { description: (string-ascii 100), amount: uint }))
  (get amount milestone-data)
)

(define-private (create-milestone-entry (milestone-data { description: (string-ascii 100), amount: uint }) (context { escrow-id: uint, milestone-counter: uint }))
  (let
    (
      (milestone-id (+ (get milestone-counter context) u1))
    )
    (map-set escrow-milestones
      { escrow-id: (get escrow-id context), milestone-id: milestone-id }
      {
        description: (get description milestone-data),
        amount: (get amount milestone-data),
        is-completed: false,
        completion-time: none,
        approved-by-payer: false,
        approved-by-payee: false
      }
    )
    { escrow-id: (get escrow-id context), milestone-counter: milestone-id }
  )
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

(define-read-only (get-escrow-info (escrow-id uint))
  (map-get? escrow-agreements { escrow-id: escrow-id })
)

(define-read-only (get-milestone-info (escrow-id uint) (milestone-id uint))
  (map-get? escrow-milestones { escrow-id: escrow-id, milestone-id: milestone-id })
)

(define-read-only (get-dispute-info (escrow-id uint))
  (map-get? escrow-disputes { escrow-id: escrow-id })
)

(define-read-only (get-total-escrows)
  (var-get escrow-counter)
)

(define-read-only (is-escrow-expired (escrow-id uint))
  (match (map-get? escrow-agreements { escrow-id: escrow-id })
    escrow-info (>= stacks-block-height (get deadline escrow-info))
    true
  )
)

(define-read-only (get-escrow-status (escrow-id uint))
  (match (map-get? escrow-agreements { escrow-id: escrow-id })
    escrow-info 
    {
      is-active: (get is-active escrow-info),
      is-completed: (get is-completed escrow-info),
      dispute-active: (get dispute-active escrow-info),
      locked-amount: (get locked-amount escrow-info),
      is-expired: (>= stacks-block-height (get deadline escrow-info))
    }
    {
      is-active: false,
      is-completed: false,
      dispute-active: false,
      locked-amount: u0,
      is-expired: true
    }
  )
)