;; Payment Processor Contract
;; Handles payment processing, escrow, and revenue distribution

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-INVALID-AMOUNT (err u101))
(define-constant ERR-INSUFFICIENT-BALANCE (err u102))
(define-constant ERR-TRANSFER-FAILED (err u103))
(define-constant ERR-NOT-FOUND (err u106))
(define-constant ERR-INVALID-INPUT (err u107))
(define-constant ERR-PAYMENT-FAILED (err u400))
(define-constant ERR-INSUFFICIENT-PAYMENT (err u401))
(define-constant ERR-PAYMENT-ALREADY-PROCESSED (err u402))
(define-constant ERR-REFUND-FAILED (err u404))
(define-constant ERR-PLATFORM-PAUSED (err u500))

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ESCROW-PERIOD u144) ;; ~24 hours in blocks
(define-constant MAX-REFUND-PERIOD u1008) ;; ~7 days in blocks

;; Data structures
(define-map payments uint {
  content-id: uint,
  buyer: principal,
  creator: principal,
  amount: uint,
  platform-fee: uint,
  creator-amount: uint,
  status: (string-ascii 20), ;; PENDING, COMPLETED, REFUNDED, DISPUTED
  created-at: uint,
  completed-at: (optional uint),
  escrow-release: uint
})

(define-map escrow-balances principal uint)
(define-map refund-requests uint {
  payment-id: uint,
  reason: (string-utf8 500),
  requested-at: uint,
  status: (string-ascii 20) ;; PENDING, APPROVED, REJECTED
})

(define-map revenue-shares principal {
  total-earned: uint,
  total-withdrawn: uint,
  available-balance: uint,
  last-withdrawal: uint
})

;; Data variables
(define-data-var next-payment-id uint u1)
(define-data-var next-refund-id uint u1)
(define-data-var platform-treasury uint u0)
(define-data-var total-volume uint u0)
(define-data-var emergency-paused bool false)

;; Events
(define-map payment-events uint {
  event-type: (string-ascii 30),
  payment-id: uint,
  actor: principal,
  timestamp: uint,
  amount: uint,
  data: (optional (string-utf8 200))
})
(define-data-var next-payment-event-id uint u0)

;; Private functions
(define-private (emit-payment-event 
    (event-type (string-ascii 30)) 
    (payment-id uint) 
    (actor principal) 
    (amount uint)
    (data (optional (string-utf8 200))))
  (let ((event-id (var-get next-payment-event-id)))
    (map-set payment-events event-id {
      event-type: event-type,
      payment-id: payment-id,
      actor: actor,
      timestamp: stacks-block-height,
      amount: amount,
      data: data
    })
    (var-set next-payment-event-id (+ event-id u1))
    event-id))

(define-private (update-creator-revenue (creator principal) (amount uint))
  (let ((current-share (default-to {
          total-earned: u0,
          total-withdrawn: u0,
          available-balance: u0,
          last-withdrawal: u0
        } (map-get? revenue-shares creator))))
    (map-set revenue-shares creator {
      total-earned: (+ (get total-earned current-share) amount),
      total-withdrawn: (get total-withdrawn current-share),
      available-balance: (+ (get available-balance current-share) amount),
      last-withdrawal: (get last-withdrawal current-share)
    })))

(define-private (can-process-refund (payment-id uint))
  (match (map-get? payments payment-id)
    payment (let ((time-since-payment (- stacks-block-height (get created-at payment))))
      (and 
        (is-eq (get status payment) "COMPLETED")
        (< time-since-payment MAX-REFUND-PERIOD)))
    false))

;; Read-only functions
(define-read-only (get-payment (payment-id uint))
  (map-get? payments payment-id))

(define-read-only (get-creator-revenue (creator principal))
  (map-get? revenue-shares creator))

(define-read-only (get-escrow-balance (principal-addr principal))
  (default-to u0 (map-get? escrow-balances principal-addr)))

(define-read-only (get-platform-treasury)
  (var-get platform-treasury))

(define-read-only (get-total-volume)
  (var-get total-volume))

(define-read-only (get-refund-request (refund-id uint))
  (map-get? refund-requests refund-id))

(define-read-only (is-emergency-paused)
  (var-get emergency-paused))

(define-read-only (get-payment-stats)
  {
    total-payments: (- (var-get next-payment-id) u1),
    total-volume: (var-get total-volume),
    platform-treasury: (var-get platform-treasury)
  })

;; Public functions
(define-public (process-content-payment 
    (content-id uint) 
    (buyer principal) 
    (creator principal) 
    (total-amount uint) 
    (platform-fee uint))
  (let ((payment-id (var-get next-payment-id))
        (creator-amount (- total-amount platform-fee))
        (escrow-release-block (+ stacks-block-height ESCROW-PERIOD)))
    
    ;; Security checks
    (asserts! (not (var-get emergency-paused)) ERR-PLATFORM-PAUSED)
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED) ;; Only owner can process payments
    (asserts! (> total-amount u0) ERR-INVALID-AMOUNT)
    (asserts! (< platform-fee total-amount) ERR-INVALID-AMOUNT)
    
    ;; Transfer sBTC from buyer to this contract (escrow)
    (try! (contract-call? 'SM3VDXK3WZZSA84XXFKAFAF15NNZX32CTSG82JFQ4.sbtc-token transfer total-amount buyer (as-contract tx-sender) none))
    
    ;; Create payment record
    (map-set payments payment-id {
      content-id: content-id,
      buyer: buyer,
      creator: creator,
      amount: total-amount,
      platform-fee: platform-fee,
      creator-amount: creator-amount,
      status: "PENDING",
      created-at: stacks-block-height,
      completed-at: none,
      escrow-release: escrow-release-block
    })
    
    ;; Update escrow balance
    (map-set escrow-balances (as-contract tx-sender) 
             (+ (get-escrow-balance (as-contract tx-sender)) total-amount))
    
    ;; Update total volume
    (var-set total-volume (+ (var-get total-volume) total-amount))
    (var-set next-payment-id (+ payment-id u1))
    
    ;; Emit event
    (emit-payment-event "PAYMENT_CREATED" payment-id buyer total-amount none)
    
    (ok payment-id)))

(define-public (complete-payment (payment-id uint))
  (match (map-get? payments payment-id)
    payment (begin
      ;; Check if escrow period has passed or creator/buyer wants to release early
      (let ((can-complete (or 
                           (>= stacks-block-height (get escrow-release payment))
                           (is-eq tx-sender (get creator payment))
                           (is-eq tx-sender (get buyer payment)))))
        
        (asserts! can-complete ERR-NOT-AUTHORIZED)
        (asserts! (is-eq (get status payment) "PENDING") ERR-INVALID-INPUT)
        
        ;; Release payments
        (let ((creator (get creator payment))
              (creator-amount (get creator-amount payment))
              (platform-fee (get platform-fee payment)))
          
          ;; Transfer creator amount
          (try! (as-contract (contract-call? 'SM3VDXK3WZZSA84XXFKAFAF15NNZX32CTSG82JFQ4.sbtc-token transfer 
                                           creator-amount (as-contract tx-sender) creator none)))
          
          ;; Update platform treasury
          (var-set platform-treasury (+ (var-get platform-treasury) platform-fee))
          
          ;; Update creator revenue tracking
          (update-creator-revenue creator creator-amount)
          
          ;; Update payment status
          (map-set payments payment-id (merge payment {
            status: "COMPLETED",
            completed-at: (some stacks-block-height)
          }))
          
          ;; Update escrow balance
          (map-set escrow-balances (as-contract tx-sender)
                   (- (get-escrow-balance (as-contract tx-sender)) (get amount payment)))
          
          ;; Emit event
          (emit-payment-event "PAYMENT_COMPLETED" payment-id tx-sender creator-amount none)
          (ok true))))
    ERR-NOT-FOUND))

(define-public (request-refund (payment-id uint) (reason (string-utf8 500)))
  (let ((refund-id (var-get next-refund-id)))
    (match (map-get? payments payment-id)
      payment (begin
        ;; Only buyer can request refund
        (asserts! (is-eq tx-sender (get buyer payment)) ERR-NOT-AUTHORIZED)
        
        ;; Check if refund is possible
        (asserts! (can-process-refund payment-id) ERR-INVALID-INPUT)
        
        ;; Create refund request
        (map-set refund-requests refund-id {
          payment-id: payment-id,
          reason: reason,
          requested-at: stacks-block-height,
          status: "PENDING"
        })
        
        (var-set next-refund-id (+ refund-id u1))
        
        ;; Emit event
        (emit-payment-event "REFUND_REQUESTED" payment-id tx-sender (get amount payment) none)
        (ok refund-id))
      ERR-NOT-FOUND)))

(define-public (process-refund (refund-id uint) (approve bool))
  (begin
    ;; Only platform owner can process refunds
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    
    (match (map-get? refund-requests refund-id)
      refund-request (begin
        (asserts! (is-eq (get status refund-request) "PENDING") ERR-INVALID-INPUT)
        
        (let ((payment-id (get payment-id refund-request)))
          (match (map-get? payments payment-id)
            payment (if approve
              ;; Approve refund
              (begin
                ;; Transfer full amount back to buyer
                (try! (as-contract (contract-call? 'SM3VDXK3WZZSA84XXFKAFAF15NNZX32CTSG82JFQ4.sbtc-token transfer 
                                                 (get amount payment) 
                                                 (as-contract tx-sender) 
                                                 (get buyer payment) 
                                                 none)))
                
                ;; Update payment status
                (map-set payments payment-id (merge payment { status: "REFUNDED" }))
                
                ;; Update refund request status
                (map-set refund-requests refund-id (merge refund-request { status: "APPROVED" }))
                
                ;; Update escrow balance
                (map-set escrow-balances (as-contract tx-sender)
                         (- (get-escrow-balance (as-contract tx-sender)) (get amount payment)))
                
                (emit-payment-event "REFUND_APPROVED" payment-id CONTRACT-OWNER (get amount payment) none)
                (ok true))
              ;; Reject refund
              (begin
                (map-set refund-requests refund-id (merge refund-request { status: "REJECTED" }))
                (emit-payment-event "REFUND_REJECTED" payment-id CONTRACT-OWNER u0 none)
                (ok true)))
            ERR-NOT-FOUND)))
      ERR-NOT-FOUND)))

(define-public (withdraw-earnings (amount uint))
  (let ((creator tx-sender))
    (match (map-get? revenue-shares creator)
      shares (begin
        (asserts! (>= (get available-balance shares) amount) ERR-INSUFFICIENT-BALANCE)
        (asserts! (> amount u0) ERR-INVALID-AMOUNT)
        
        ;; Update creator revenue shares
        (map-set revenue-shares creator (merge shares {
          total-withdrawn: (+ (get total-withdrawn shares) amount),
          available-balance: (- (get available-balance shares) amount),
          last-withdrawal: stacks-block-height
        }))
        
        ;; Transfer sBTC to creator
        (try! (as-contract (contract-call? 'SM3VDXK3WZZSA84XXFKAFAF15NNZX32CTSG82JFQ4.sbtc-token transfer amount (as-contract tx-sender) creator none)))
        
        ;; Emit event
        (emit-payment-event "EARNINGS_WITHDRAWN" u0 creator amount none)
        (ok true))
      ERR-NOT-FOUND)))

;; Admin functions
(define-public (withdraw-platform-fees (amount uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (<= amount (var-get platform-treasury)) ERR-INSUFFICIENT-BALANCE)
    
    (try! (as-contract (contract-call? 'SM3VDXK3WZZSA84XXFKAFAF15NNZX32CTSG82JFQ4.sbtc-token transfer amount (as-contract tx-sender) CONTRACT-OWNER none)))
    (var-set platform-treasury (- (var-get platform-treasury) amount))
    
    (ok true)))

(define-public (emergency-pause (pause bool))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (var-set emergency-paused pause)
    (ok true)))

(define-public (emergency-release-funds (payment-id uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (try! (complete-payment payment-id))
    (ok true)))