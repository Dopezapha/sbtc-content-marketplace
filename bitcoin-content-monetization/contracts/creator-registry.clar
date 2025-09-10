;; Creator Registry Contract
;; Manages creator profiles, verification, and reputation

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-INVALID-AMOUNT (err u101))
(define-constant ERR-INSUFFICIENT-BALANCE (err u102))
(define-constant ERR-ALREADY-EXISTS (err u105))
(define-constant ERR-NOT-FOUND (err u106))
(define-constant ERR-INVALID-INPUT (err u107))
(define-constant ERR-CREATOR-NOT-REGISTERED (err u300))
(define-constant ERR-CREATOR-ALREADY-REGISTERED (err u301))
(define-constant ERR-INVALID-CREATOR-DATA (err u303))

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant MAX-USERNAME-LENGTH u50)
(define-constant MAX-BIO-LENGTH u500)
(define-constant MIN-REPUTATION u0)
(define-constant MAX-REPUTATION u1000)

;; Data structures
(define-map creators principal {
  username: (string-ascii 50),
  bio: (string-utf8 500),
  verified: bool,
  reputation: uint,
  total-content: uint,
  total-earnings: uint,
  created-at: uint,
  last-active: uint,
  social-links: (optional (string-utf8 200)),
  category: (string-ascii 20)
})

(define-map usernames (string-ascii 50) principal)
(define-map verification-requests principal {
  requested-at: uint,
  documents: (string-utf8 200),
  status: (string-ascii 10)
})

;; Data variables
(define-data-var total-creators uint u0)
(define-data-var verification-fee uint u1000000) ;; 0.01 sBTC in micro-units

;; Events
(define-map creator-events uint {
  event-type: (string-ascii 20),
  creator: principal,
  timestamp: uint,
  data: (optional (string-utf8 500))
})
(define-data-var next-event-id uint u0)

;; Private functions
(define-private (emit-event (event-type (string-ascii 20)) (creator principal) (data (optional (string-utf8 500))))
  (let ((event-id (var-get next-event-id)))
    (map-set creator-events event-id {
      event-type: event-type,
      creator: creator,
      timestamp: stacks-block-height,
      data: data
    })
    (var-set next-event-id (+ event-id u1))
    event-id))

(define-private (min-uint (a uint) (b uint))
  (if (< a b) a b))

(define-private (max-uint (a uint) (b uint))
  (if (> a b) a b))

(define-private (is-valid-username (username (string-ascii 50)))
  (and
    (> (len username) u0)
    (<= (len username) MAX-USERNAME-LENGTH)
    (not (is-eq username ""))))

(define-private (username-available (username (string-ascii 50)))
  (is-none (map-get? usernames username)))

;; Read-only functions
(define-read-only (get-creator (creator-addr principal))
  (map-get? creators creator-addr))

(define-read-only (get-creator-by-username (username (string-ascii 50)))
  (match (map-get? usernames username)
    creator-addr (map-get? creators creator-addr)
    none))

(define-read-only (is-creator-registered (creator-addr principal))
  (is-some (map-get? creators creator-addr)))

(define-read-only (is-creator-verified (creator-addr principal))
  (match (map-get? creators creator-addr)
    creator (get verified creator)
    false))

(define-read-only (get-total-creators)
  (var-get total-creators))

(define-read-only (get-verification-status (creator-addr principal))
  (map-get? verification-requests creator-addr))

(define-read-only (get-verification-fee)
  (var-get verification-fee))

(define-read-only (get-creator-stats (creator-addr principal))
  (match (map-get? creators creator-addr)
    creator (some {
      total-content: (get total-content creator),
      total-earnings: (get total-earnings creator),
      reputation: (get reputation creator),
      verified: (get verified creator)
    })
    none))

;; Public functions
(define-public (register-creator (username (string-ascii 50)) (bio (string-utf8 500)) (category (string-ascii 20)) (social-links (optional (string-utf8 200))))
  (let ((creator-addr tx-sender))
    ;; Validate inputs
    (asserts! (is-valid-username username) ERR-INVALID-INPUT)
    (asserts! (username-available username) ERR-ALREADY-EXISTS)
    (asserts! (not (is-creator-registered creator-addr)) ERR-CREATOR-ALREADY-REGISTERED)
    (asserts! (<= (len bio) MAX-BIO-LENGTH) ERR-INVALID-INPUT)
    
    ;; Register creator
    (map-set creators creator-addr {
      username: username,
      bio: bio,
      verified: false,
      reputation: u500, ;; Start with neutral reputation
      total-content: u0,
      total-earnings: u0,
      created-at: stacks-block-height,
      last-active: stacks-block-height,
      social-links: social-links,
      category: category
    })
    
    ;; Reserve username
    (map-set usernames username creator-addr)
    
    ;; Update counters
    (var-set total-creators (+ (var-get total-creators) u1))
    
    ;; Emit event
    (emit-event "CREATOR_REGISTERED" creator-addr (some bio))
    
    (ok true)))

(define-public (update-creator-profile (bio (string-utf8 500)) (social-links (optional (string-utf8 200))))
  (let ((creator-addr tx-sender))
    (asserts! (is-creator-registered creator-addr) ERR-CREATOR-NOT-REGISTERED)
    (asserts! (<= (len bio) MAX-BIO-LENGTH) ERR-INVALID-INPUT)
    
    (match (map-get? creators creator-addr)
      creator (begin
        (map-set creators creator-addr (merge creator {
          bio: bio,
          social-links: social-links,
          last-active: stacks-block-height
        }))
        (emit-event "PROFILE_UPDATED" creator-addr none)
        (ok true))
      ERR-CREATOR-NOT-REGISTERED)))

(define-public (request-verification (documents (string-utf8 200)))
  (let ((creator-addr tx-sender))
    (asserts! (is-creator-registered creator-addr) ERR-CREATOR-NOT-REGISTERED)
    (asserts! (not (is-creator-verified creator-addr)) ERR-ALREADY-EXISTS)
    
    ;; Check if there's already a pending request
    (match (map-get? verification-requests creator-addr)
      request (asserts! (is-eq (get status request) "REJECTED") ERR-ALREADY-EXISTS)
      true)
    
    ;; Process verification fee payment using direct sBTC contract call
    (try! (contract-call? 'SM3VDXK3WZZSA84XXFKAFAF15NNZX32CTSG82JFQ4.sbtc-token transfer (var-get verification-fee) creator-addr CONTRACT-OWNER none))
    
    ;; Create verification request
    (map-set verification-requests creator-addr {
      requested-at: stacks-block-height,
      documents: documents,
      status: "PENDING"
    })
    
    (emit-event "VERIFICATION_REQ" creator-addr none)
    (ok true)))

(define-public (approve-verification (creator-addr principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (is-creator-registered creator-addr) ERR-CREATOR-NOT-REGISTERED)
    
    (match (map-get? verification-requests creator-addr)
      request (begin
        (asserts! (is-eq (get status request) "PENDING") ERR-INVALID-INPUT)
        
        ;; Update creator verification status
        (match (map-get? creators creator-addr)
          creator (begin
            (map-set creators creator-addr (merge creator { verified: true }))
            (map-set verification-requests creator-addr (merge request { status: "APPROVED" }))
            (emit-event "VERIFICATION_APP" creator-addr none)
            (ok true))
          ERR-CREATOR-NOT-REGISTERED))
      ERR-NOT-FOUND)))

(define-public (reject-verification (creator-addr principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    
    (match (map-get? verification-requests creator-addr)
      request (begin
        (asserts! (is-eq (get status request) "PENDING") ERR-INVALID-INPUT)
        (map-set verification-requests creator-addr (merge request { status: "REJECTED" }))
        (emit-event "VER_REJ" creator-addr none)
        (ok true))
      ERR-NOT-FOUND)))

;; Functions for cross-contract calls (will be called by deployer/platform)
(define-public (update-creator-stats (creator-addr principal) (earnings-delta uint) (content-delta uint))
  (begin
    ;; Allow contract owner and platform to update stats
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    
    (match (map-get? creators creator-addr)
      creator (begin
        (map-set creators creator-addr (merge creator {
          total-content: (+ (get total-content creator) content-delta),
          total-earnings: (+ (get total-earnings creator) earnings-delta),
          last-active: stacks-block-height
        }))
        (ok true))
      ERR-CREATOR-NOT-REGISTERED)))

(define-public (update-reputation (creator-addr principal) (reputation-change int))
  (begin
    ;; Allow contract owner and platform to update reputation
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    
    (match (map-get? creators creator-addr)
      creator (let ((current-rep (get reputation creator))
                    (new-rep (if (> reputation-change 0)
                               (min-uint MAX-REPUTATION (+ current-rep (to-uint reputation-change)))
                               (max-uint MIN-REPUTATION (- current-rep (to-uint (- reputation-change)))))))
        (map-set creators creator-addr (merge creator { reputation: new-rep }))
        (ok new-rep))
      ERR-CREATOR-NOT-REGISTERED)))

;; Admin functions
(define-public (set-verification-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (var-set verification-fee new-fee)
    (ok true)))