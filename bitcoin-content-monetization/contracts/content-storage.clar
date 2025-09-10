;; Content Storage Contract
;; Manages content metadata, access control, and content lifecycle

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-INVALID-AMOUNT (err u101))
(define-constant ERR-ALREADY-EXISTS (err u105))
(define-constant ERR-NOT-FOUND (err u106))
(define-constant ERR-INVALID-INPUT (err u107))
(define-constant ERR-CONTENT-NOT-FOUND (err u200))
(define-constant ERR-CONTENT-NOT-ACTIVE (err u202))
(define-constant ERR-ACCESS-DENIED (err u203))
(define-constant ERR-INVALID-CONTENT-TYPE (err u205))
(define-constant ERR-CREATOR-NOT-REGISTERED (err u300))

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant MAX-TITLE-LENGTH u200)
(define-constant MAX-DESCRIPTION-LENGTH u1000)
(define-constant MAX-TAGS u10)
(define-constant MIN-PRICE u1000) ;; 0.00001 sBTC minimum
(define-constant MAX-PRICE u100000000000) ;; 1000 sBTC maximum

;; Content types
(define-constant CONTENT-TYPE-ARTICLE u1)
(define-constant CONTENT-TYPE-VIDEO u2)
(define-constant CONTENT-TYPE-AUDIO u3)
(define-constant CONTENT-TYPE-IMAGE u4)
(define-constant CONTENT-TYPE-PDF u5)
(define-constant CONTENT-TYPE-COURSE u6)

;; Data structures
(define-map content uint {
  creator: principal,
  title: (string-utf8 200),
  description: (string-utf8 1000),
  content-type: uint,
  price: uint,
  currency: (string-ascii 10),
  content-hash: (string-ascii 64), ;; IPFS hash or similar
  preview-hash: (optional (string-ascii 64)),
  tags: (list 10 (string-ascii 30)),
  created-at: uint,
  updated-at: uint,
  active: bool,
  total-purchases: uint,
  total-revenue: uint,
  access-duration: (optional uint), ;; Duration in blocks, none for permanent
  rating: uint, ;; Average rating * 100 (for 2 decimal precision)
  rating-count: uint
})

(define-map content-access {content-id: uint, buyer: principal} {
  purchased-at: uint,
  access-expires: (optional uint),
  rating: (optional uint)
})

(define-map content-reviews {content-id: uint, reviewer: principal} {
  rating: uint,
  review: (string-utf8 500),
  created-at: uint
})

;; Data variables
(define-data-var next-content-id uint u1)
(define-data-var platform-fee-bps uint u250) ;; 2.5% platform fee
(define-data-var total-content uint u0)
(define-data-var creator-registry-contract (optional principal) none)
(define-data-var payment-processor-contract (optional principal) none)

;; Events
(define-map content-events uint {
  event-type: (string-ascii 20),
  content-id: uint,
  actor: principal,
  timestamp: uint,
  data: (optional (string-utf8 200))
})
(define-data-var next-event-id uint u0)

;; Private functions
(define-private (emit-content-event (event-type (string-ascii 20)) (content-id uint) (actor principal) (data (optional (string-utf8 200))))
  (let ((event-id (var-get next-event-id)))
    (map-set content-events event-id {
      event-type: event-type,
      content-id: content-id,
      actor: actor,
      timestamp: stacks-block-height,
      data: data
    })
    (var-set next-event-id (+ event-id u1))
    event-id))

(define-private (is-valid-content-type (content-type uint))
  (and (>= content-type CONTENT-TYPE-ARTICLE) (<= content-type CONTENT-TYPE-COURSE)))

(define-private (is-valid-price (price uint))
  (and (>= price MIN-PRICE) (<= price MAX-PRICE)))

(define-private (calculate-platform-fee (amount uint))
  (/ (* amount (var-get platform-fee-bps)) u10000))

;; Read-only functions
(define-read-only (get-content (content-id uint))
  (map-get? content content-id))

(define-read-only (get-content-access (content-id uint) (buyer principal))
  (map-get? content-access {content-id: content-id, buyer: buyer}))

(define-read-only (has-access (content-id uint) (buyer principal))
  (match (map-get? content-access {content-id: content-id, buyer: buyer})
    access (match (get access-expires access)
      expires (< stacks-block-height expires)
      true) ;; Permanent access
    false))

(define-read-only (get-total-content)
  (var-get total-content))

(define-read-only (get-next-content-id)
  (var-get next-content-id))

(define-read-only (get-platform-fee-bps)
  (var-get platform-fee-bps))

(define-read-only (get-content-review (content-id uint) (reviewer principal))
  (map-get? content-reviews {content-id: content-id, reviewer: reviewer}))

(define-read-only (is-content-active (content-id uint))
  (match (map-get? content content-id)
    content-data (get active content-data)
    false))

;; Simple creator check function (to be called by owner until registry is linked)
(define-read-only (is-creator-registered-simple (creator principal))
  ;; For now, any principal can be a creator - will be updated when registry is linked
  true)

;; Admin functions to set contract dependencies
(define-public (set-creator-registry (registry-contract principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (var-set creator-registry-contract (some registry-contract))
    (ok true)))

(define-public (set-payment-processor (processor-contract principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (var-set payment-processor-contract (some processor-contract))
    (ok true)))

;; Public functions
(define-public (create-content 
    (title (string-utf8 200))
    (description (string-utf8 1000))
    (content-type uint)
    (price uint)
    (content-hash (string-ascii 64))
    (preview-hash (optional (string-ascii 64)))
    (tags (list 10 (string-ascii 30)))
    (access-duration (optional uint)))
  (let ((content-id (var-get next-content-id))
        (creator tx-sender))
    
    ;; Simple creator validation (can be enhanced later)
    (asserts! (is-creator-registered-simple creator) ERR-CREATOR-NOT-REGISTERED)
    
    ;; Validate inputs
    (asserts! (> (len title) u0) ERR-INVALID-INPUT)
    (asserts! (<= (len title) MAX-TITLE-LENGTH) ERR-INVALID-INPUT)
    (asserts! (<= (len description) MAX-DESCRIPTION-LENGTH) ERR-INVALID-INPUT)
    (asserts! (is-valid-content-type content-type) ERR-INVALID-CONTENT-TYPE)
    (asserts! (is-valid-price price) ERR-INVALID-AMOUNT)
    (asserts! (> (len content-hash) u0) ERR-INVALID-INPUT)
    (asserts! (<= (len tags) MAX-TAGS) ERR-INVALID-INPUT)
    
    ;; Create content record
    (map-set content content-id {
      creator: creator,
      title: title,
      description: description,
      content-type: content-type,
      price: price,
      currency: "sBTC",
      content-hash: content-hash,
      preview-hash: preview-hash,
      tags: tags,
      created-at: stacks-block-height,
      updated-at: stacks-block-height,
      active: true,
      total-purchases: u0,
      total-revenue: u0,
      access-duration: access-duration,
      rating: u0,
      rating-count: u0
    })
    
    ;; Update counters
    (var-set next-content-id (+ content-id u1))
    (var-set total-content (+ (var-get total-content) u1))
    
    ;; Emit event
    (emit-content-event "CONTENT_CREATED" content-id creator (some title))
    
    (ok content-id)))

(define-public (update-content 
    (content-id uint)
    (title (string-utf8 200))
    (description (string-utf8 1000))
    (price uint)
    (tags (list 10 (string-ascii 30)))
    (active bool))
  (let ((creator tx-sender))
    (match (map-get? content content-id)
      content-data (begin
        ;; Verify ownership
        (asserts! (is-eq creator (get creator content-data)) ERR-NOT-AUTHORIZED)
        
        ;; Validate inputs
        (asserts! (> (len title) u0) ERR-INVALID-INPUT)
        (asserts! (<= (len title) MAX-TITLE-LENGTH) ERR-INVALID-INPUT)
        (asserts! (<= (len description) MAX-DESCRIPTION-LENGTH) ERR-INVALID-INPUT)
        (asserts! (is-valid-price price) ERR-INVALID-AMOUNT)
        (asserts! (<= (len tags) MAX-TAGS) ERR-INVALID-INPUT)
        
        ;; Update content
        (map-set content content-id (merge content-data {
          title: title,
          description: description,
          price: price,
          tags: tags,
          updated-at: stacks-block-height,
          active: active
        }))
        
        (emit-content-event "CONTENT_UPDATED" content-id creator none)
        (ok true))
      ERR-CONTENT-NOT-FOUND)))

(define-public (purchase-content (content-id uint))
  (let ((buyer tx-sender))
    (match (map-get? content content-id)
      content-data (begin
        ;; Validate content is active
        (asserts! (get active content-data) ERR-CONTENT-NOT-ACTIVE)
        
        ;; Check if buyer already has access
        (asserts! (not (has-access content-id buyer)) ERR-ALREADY-EXISTS)
        
        ;; Calculate fees
        (let ((price (get price content-data))
              (creator (get creator content-data))
              (platform-fee (calculate-platform-fee price))
              (creator-amount (- price platform-fee)))
          
          ;; Process direct sBTC payment
          (try! (contract-call? 'SM3VDXK3WZZSA84XXFKAFAF15NNZX32CTSG82JFQ4.sbtc-token transfer price buyer (as-contract tx-sender) none))
          
          ;; Transfer creator amount
          (try! (as-contract (contract-call? 'SM3VDXK3WZZSA84XXFKAFAF15NNZX32CTSG82JFQ4.sbtc-token transfer creator-amount (as-contract tx-sender) creator none)))
          
          ;; Grant access
          (let ((access-expires (match (get access-duration content-data)
                                  duration (some (+ stacks-block-height duration))
                                  none)))
            (map-set content-access {content-id: content-id, buyer: buyer} {
              purchased-at: stacks-block-height,
              access-expires: access-expires,
              rating: none
            }))
          
          ;; Update content stats
          (map-set content content-id (merge content-data {
            total-purchases: (+ (get total-purchases content-data) u1),
            total-revenue: (+ (get total-revenue content-data) price)
          }))
          
          ;; Emit event
          (emit-content-event "CONTENT_PURCHASED" content-id buyer none)
          (ok true)))
      ERR-CONTENT-NOT-FOUND)))

(define-public (rate-content (content-id uint) (rating uint) (review (string-utf8 500)))
  (let ((reviewer tx-sender))
    ;; Validate rating
    (asserts! (and (>= rating u1) (<= rating u5)) ERR-INVALID-INPUT)
    
    ;; Check if reviewer has access to content
    (asserts! (has-access content-id reviewer) ERR-ACCESS-DENIED)
    
    ;; Check if review already exists
    (match (map-get? content-reviews {content-id: content-id, reviewer: reviewer})
      existing-review ERR-ALREADY-EXISTS
      (begin
        ;; Create review
        (map-set content-reviews {content-id: content-id, reviewer: reviewer} {
          rating: rating,
          review: review,
          created-at: stacks-block-height
        })
        
        ;; Update access record with rating
        (match (map-get? content-access {content-id: content-id, buyer: reviewer})
          access-data (map-set content-access {content-id: content-id, buyer: reviewer}
                              (merge access-data { rating: (some rating) }))
          false)
        
        ;; Update content rating
        (match (map-get? content content-id)
          content-data (let ((current-rating (get rating content-data))
                            (rating-count (get rating-count content-data))
                            (total-rating-points (+ (* current-rating rating-count) (* rating u100)))
                            (new-rating-count (+ rating-count u1))
                            (new-average-rating (/ total-rating-points new-rating-count)))
            (map-set content content-id (merge content-data {
              rating: new-average-rating,
              rating-count: new-rating-count
            }))
            
            (emit-content-event "CONTENT_RATED" content-id reviewer none)
            (ok true))
          ERR-CONTENT-NOT-FOUND)))))

(define-public (deactivate-content (content-id uint))
  (let ((creator tx-sender))
    (match (map-get? content content-id)
      content-data (begin
        (asserts! (is-eq creator (get creator content-data)) ERR-NOT-AUTHORIZED)
        (map-set content content-id (merge content-data { 
          active: false,
          updated-at: stacks-block-height 
        }))
        (emit-content-event "CONTENT_DEACTIVATED" content-id creator none)
        (ok true))
      ERR-CONTENT-NOT-FOUND)))

(define-public (reactivate-content (content-id uint))
  (let ((creator tx-sender))
    (match (map-get? content content-id)
      content-data (begin
        (asserts! (is-eq creator (get creator content-data)) ERR-NOT-AUTHORIZED)
        (map-set content content-id (merge content-data { 
          active: true,
          updated-at: stacks-block-height 
        }))
        (emit-content-event "REACTIVATED" content-id creator none)
        (ok true))
      ERR-CONTENT-NOT-FOUND)))

;; Admin functions
(define-public (set-platform-fee (new-fee-bps uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (<= new-fee-bps u1000) ERR-INVALID-AMOUNT) ;; Max 10%
    (var-set platform-fee-bps new-fee-bps)
    (ok true)))

(define-public (emergency-deactivate-content (content-id uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (match (map-get? content content-id)
      content-data (begin
        (map-set content content-id (merge content-data { 
          active: false,
          updated-at: stacks-block-height 
        }))
        (emit-content-event "EMERGENCY_DEACTIVE" content-id CONTRACT-OWNER none)
        (ok true))
      ERR-CONTENT-NOT-FOUND)))

;; Withdraw platform fees (kept in contract)
(define-public (withdraw-platform-fees (amount uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (try! (as-contract (contract-call? 'SM3VDXK3WZZSA84XXFKAFAF15NNZX32CTSG82JFQ4.sbtc-token transfer amount (as-contract tx-sender) CONTRACT-OWNER none)))
    (ok true)))

;; Helper functions for other contracts
(define-read-only (get-content-creator (content-id uint))
  (match (map-get? content content-id)
    content-data (some (get creator content-data))
    none))

(define-read-only (get-content-price (content-id uint))
  (match (map-get? content content-id)
    content-data (some (get price content-data))
    none))