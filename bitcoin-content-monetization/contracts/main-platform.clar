;; Main Platform Contract
;; Orchestrates all platform operations and provides unified interface

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-INVALID-AMOUNT (err u101))
(define-constant ERR-PLATFORM-PAUSED (err u500))

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant PLATFORM-VERSION "1.0.0")

;; Platform state
(define-data-var platform-active bool true)
(define-data-var maintenance-mode bool false)

;; Contract references (to be set after deployment)
(define-data-var creator-registry-contract (optional principal) none)
(define-data-var content-storage-contract (optional principal) none)
(define-data-var payment-processor-contract (optional principal) none)

;; Platform statistics
(define-data-var platform-stats {
  total-creators: uint,
  total-content: uint,
  total-transactions: uint,
  total-volume: uint
} {
  total-creators: u0,
  total-content: u0,
  total-transactions: u0,
  total-volume: u0
})

;; Feature flags
(define-map feature-flags (string-ascii 30) bool)

;; Platform events
(define-map platform-events uint {
  event-type: (string-ascii 30),
  actor: principal,
  timestamp: uint,
  data: (optional (string-utf8 500))
})
(define-data-var next-platform-event-id uint u0)

;; Private functions
(define-private (emit-platform-event 
    (event-type (string-ascii 30)) 
    (actor principal) 
    (data (optional (string-utf8 500))))
  (let ((event-id (var-get next-platform-event-id)))
    (map-set platform-events event-id {
      event-type: event-type,
      actor: actor,
      timestamp: stacks-block-height,
      data: data
    })
    (var-set next-platform-event-id (+ event-id u1))
    event-id))

(define-private (is-platform-operational)
  (and 
    (var-get platform-active)
    (not (var-get maintenance-mode))))

;; Read-only functions
(define-read-only (get-platform-info)
  {
    version: PLATFORM-VERSION,
    active: (var-get platform-active),
    maintenance: (var-get maintenance-mode),
    owner: CONTRACT-OWNER
  })

(define-read-only (get-platform-stats)
  (var-get platform-stats))

(define-read-only (is-feature-enabled (feature (string-ascii 30)))
  (default-to true (map-get? feature-flags feature)))

(define-read-only (get-platform-health)
  {
    operational: (is-platform-operational),
    active: (var-get platform-active),
    maintenance: (var-get maintenance-mode),
    block-height: stacks-block-height,
    stats: (get-platform-stats)
  })

;; Contract setup functions
(define-public (set-creator-registry (registry-contract principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (var-set creator-registry-contract (some registry-contract))
    (ok true)))

(define-public (set-content-storage (storage-contract principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (var-set content-storage-contract (some storage-contract))
    (ok true)))

(define-public (set-payment-processor (processor-contract principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (var-set payment-processor-contract (some processor-contract))
    (ok true)))

;; Public functions - Simplified wrappers
(define-public (create-content-simple
    (title (string-utf8 200))
    (description (string-utf8 1000))
    (content-type uint)
    (price uint)
    (content-hash (string-ascii 64))
    (tags (list 10 (string-ascii 30))))
  (begin
    (asserts! (is-platform-operational) ERR-PLATFORM-PAUSED)
    (asserts! (is-feature-enabled "CONTENT_CREATION") ERR-PLATFORM-PAUSED)
    
    ;; For now, direct creation without cross-contract calls
    ;; This will be enhanced once all contracts are deployed
    (emit-platform-event "CONTENT_CREATE_REQUESTED" tx-sender (some title))
    (ok true)))

(define-public (register-as-creator 
    (username (string-ascii 50)) 
    (bio (string-utf8 500)) 
    (category (string-ascii 20)))
  (begin
    (asserts! (is-platform-operational) ERR-PLATFORM-PAUSED)
    
    ;; For now, simple registration
    (emit-platform-event "CREATOR_REG_REQUESTED" tx-sender (some bio))
    (ok true)))

;; Admin functions - Platform Management
(define-public (set-platform-status (active bool) (maintenance bool))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    
    (var-set platform-active active)
    (var-set maintenance-mode maintenance)
    
    (emit-platform-event "PLATFORM_STATUS_CHANGED" CONTRACT-OWNER 
                        (if active (some u"ACTIVE") (some u"INACTIVE")))
    
    (ok true)))

(define-public (toggle-feature (feature (string-ascii 30)) (enabled bool))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    
    (map-set feature-flags feature enabled)
    
    (emit-platform-event "FEATURE_TOGGLED" CONTRACT-OWNER 
                        (if enabled (some u"ENABLED") (some u"DISABLED")))
    
    (ok true)))

(define-public (update-platform-stats (creators uint) (content uint) (transactions uint) (volume uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    
    (var-set platform-stats {
      total-creators: creators,
      total-content: content,
      total-transactions: transactions,
      total-volume: volume
    })
    
    (ok true)))

;; Emergency controls
(define-public (emergency-pause-all)
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    
    (var-set platform-active false)
    (var-set maintenance-mode true)
    
    (emit-platform-event "EMERGENCY_PAUSE_ACTIVATED" CONTRACT-OWNER none)
    
    (ok true)))

(define-public (emergency-resume)
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    
    (var-set platform-active true)
    (var-set maintenance-mode false)
    
    (emit-platform-event "EMERGENCY_PAUSE_DEACTIVATED" CONTRACT-OWNER none)
    
    (ok true)))

;; Initialize platform features
(map-set feature-flags "CONTENT_CREATION" true)
(map-set feature-flags "CONTENT_PURCHASE" true)
(map-set feature-flags "VERIFICATION" true)
(map-set feature-flags "EARNINGS_WITHDRAWAL" true)