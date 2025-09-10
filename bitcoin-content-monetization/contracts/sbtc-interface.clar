;; sBTC Interface Contract
;; Interface for interacting with the sBTC token contract

;; sBTC contract reference
(define-constant SBTC-CONTRACT 'SM3VDXK3WZZSA84XXFKAFAF15NNZX32CTSG82JFQ4.sbtc-token)

;; Get sBTC balance of a principal
(define-read-only (get-sbtc-balance (account principal))
  (contract-call? 'SM3VDXK3WZZSA84XXFKAFAF15NNZX32CTSG82JFQ4.sbtc-token get-balance account))

;; Transfer sBTC from sender to recipient
(define-public (transfer-sbtc (amount uint) (sender principal) (recipient principal) (memo (optional (buff 34))))
  (contract-call? 'SM3VDXK3WZZSA84XXFKAFAF15NNZX32CTSG82JFQ4.sbtc-token transfer amount sender recipient memo))

;; Get total supply of sBTC
(define-read-only (get-sbtc-total-supply)
  (contract-call? 'SM3VDXK3WZZSA84XXFKAFAF15NNZX32CTSG82JFQ4.sbtc-token get-total-supply))

;; Get token name
(define-read-only (get-sbtc-name)
  (contract-call? 'SM3VDXK3WZZSA84XXFKAFAF15NNZX32CTSG82JFQ4.sbtc-token get-name))

;; Get token symbol
(define-read-only (get-sbtc-symbol)
  (contract-call? 'SM3VDXK3WZZSA84XXFKAFAF15NNZX32CTSG82JFQ4.sbtc-token get-symbol))

;; Get token decimals
(define-read-only (get-sbtc-decimals)
  (contract-call? 'SM3VDXK3WZZSA84XXFKAFAF15NNZX32CTSG82JFQ4.sbtc-token get-decimals))

;; Helper function to validate sBTC transfer
(define-read-only (can-transfer-sbtc (amount uint) (sender principal))
  (let ((balance (unwrap-panic (get-sbtc-balance sender))))
    (>= balance amount)))

;; Get sBTC token URI (if available)
(define-read-only (get-sbtc-token-uri)
  (contract-call? 'SM3VDXK3WZZSA84XXFKAFAF15NNZX32CTSG82JFQ4.sbtc-token get-token-uri))