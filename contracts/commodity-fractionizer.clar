;; Commodity Fractionizer Smart Contract
;; Enables fractional commodity futures trading with automated position management

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_INVALID_AMOUNT (err u101))
(define-constant ERR_POSITION_NOT_FOUND (err u102))
(define-constant ERR_INSUFFICIENT_MARGIN (err u103))
(define-constant ERR_CONTRACT_PAUSED (err u104))
(define-constant ERR_INVALID_COMMODITY (err u105))
(define-constant ERR_PRICE_TOO_VOLATILE (err u106))

;; Commodity type constants
(define-constant COMMODITY_GOLD u1)
(define-constant COMMODITY_OIL u2)
(define-constant COMMODITY_WHEAT u3)
(define-constant COMMODITY_CORN u4)
(define-constant COMMODITY_SILVER u5)

;; Position types
(define-constant POSITION_LONG u1)
(define-constant POSITION_SHORT u2)

;; Trading parameters
(define-constant MIN_POSITION_SIZE u10000000) ;; $10 minimum
(define-constant MARGIN_REQUIREMENT u2000) ;; 20% margin in basis points
(define-constant LIQUIDATION_THRESHOLD u500) ;; 5% liquidation threshold

;; data variables
(define-data-var contract-paused bool false)
(define-data-var next-position-id uint u1)
(define-data-var total-positions uint u0)
(define-data-var total-volume uint u0)

;; Commodity futures positions
(define-map positions
  { position-id: uint }
  {
    trader: principal,
    commodity-type: uint,
    position-type: uint,
    size: uint,
    entry-price: uint,
    current-value: uint,
    margin-posted: uint,
    created-at: uint,
    active: bool
  }
)

;; Commodity price feeds (simulated oracle)
(define-map commodity-prices
  { commodity-type: uint }
  { current-price: uint, last-updated: uint, volatility: uint }
)

;; User trading statistics
(define-map trader-stats
  { trader: principal }
  {
    total-positions: uint,
    profitable-positions: uint,
    total-pnl: int,
    margin-balance: uint
  }
)

;; private functions
(define-private (calculate-position-value (commodity-type uint) (size uint) (current-price uint))
  (* size current-price)
)

(define-private (calculate-required-margin (position-value uint))
  (/ (* position-value MARGIN_REQUIREMENT) u10000)
)

(define-private (update-trader-stats (trader principal) (pnl int))
  (let
    (
      (current-stats (default-to
        { total-positions: u0, profitable-positions: u0, total-pnl: 0, margin-balance: u0 }
        (map-get? trader-stats { trader: trader })
      ))
    )
    (map-set trader-stats
      { trader: trader }
      {
        total-positions: (+ (get total-positions current-stats) u1),
        profitable-positions: (if (> pnl 0) 
                                (+ (get profitable-positions current-stats) u1) 
                                (get profitable-positions current-stats)),
        total-pnl: (+ (get total-pnl current-stats) pnl),
        margin-balance: (get margin-balance current-stats)
      }
    )
  )
)

;; public functions

;; Open fractional commodity position
(define-public (open-position (commodity-type uint) (position-type uint) (size uint) (max-entry-price uint))
  (begin
    (asserts! (not (var-get contract-paused)) ERR_CONTRACT_PAUSED)
    (asserts! (>= size MIN_POSITION_SIZE) ERR_INVALID_AMOUNT)
    (asserts! (and (>= commodity-type u1) (<= commodity-type u5)) ERR_INVALID_COMMODITY)
    
    (let
      (
        (position-id (var-get next-position-id))
        (price-data (unwrap! (map-get? commodity-prices { commodity-type: commodity-type }) ERR_INVALID_COMMODITY))
        (current-price (get current-price price-data))
        (position-value (calculate-position-value commodity-type size current-price))
        (required-margin (calculate-required-margin position-value))
      )
      (asserts! (<= current-price max-entry-price) ERR_PRICE_TOO_VOLATILE)
      
      ;; Create position
      (map-set positions
        { position-id: position-id }
        {
          trader: tx-sender,
          commodity-type: commodity-type,
          position-type: position-type,
          size: size,
          entry-price: current-price,
          current-value: position-value,
          margin-posted: required-margin,
          created-at: stacks-block-height,
          active: true
        }
      )
      
      ;; Update counters
      (var-set next-position-id (+ position-id u1))
      (var-set total-positions (+ (var-get total-positions) u1))
      (var-set total-volume (+ (var-get total-volume) position-value))
      
      (ok {
        position-id: position-id,
        entry-price: current-price,
        margin-required: required-margin,
        position-value: position-value
      })
    )
  )
)

;; Close position and realize P&L
(define-public (close-position (position-id uint))
  (let
    (
      (position-data (unwrap! (map-get? positions { position-id: position-id }) ERR_POSITION_NOT_FOUND))
    )
    (asserts! (not (var-get contract-paused)) ERR_CONTRACT_PAUSED)
    (asserts! (is-eq (get trader position-data) tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (get active position-data) ERR_POSITION_NOT_FOUND)
    
    (let
      (
        (commodity-type (get commodity-type position-data))
        (entry-price (get entry-price position-data))
        (size (get size position-data))
        (price-data (unwrap! (map-get? commodity-prices { commodity-type: commodity-type }) ERR_INVALID_COMMODITY))
        (current-price (get current-price price-data))
        (position-type (get position-type position-data))
        ;; Calculate P&L based on position type
        (pnl (if (is-eq position-type POSITION_LONG)
                (- (* size current-price) (* size entry-price))
                (- (* size entry-price) (* size current-price))))
        (margin-returned (get margin-posted position-data))
      )
      ;; Mark position as closed
      (map-set positions
        { position-id: position-id }
        (merge position-data { active: false, current-value: (* size current-price) })
      )
      
      ;; Update trader statistics
      (update-trader-stats tx-sender (to-int pnl))
      
      (ok {
        position-id: position-id,
        exit-price: current-price,
        pnl: pnl,
        margin-returned: margin-returned
      })
    )
  )
)

;; Update commodity price (oracle function)
(define-public (update-commodity-price (commodity-type uint) (new-price uint) (volatility uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (asserts! (not (var-get contract-paused)) ERR_CONTRACT_PAUSED)
    
    (ok (map-set commodity-prices
      { commodity-type: commodity-type }
      {
        current-price: new-price,
        last-updated: stacks-block-height,
        volatility: volatility
      }
    ))
  )
)

;; Get position information
(define-read-only (get-position-info (position-id uint))
  (map-get? positions { position-id: position-id })
)

;; Get commodity price
(define-read-only (get-commodity-price (commodity-type uint))
  (map-get? commodity-prices { commodity-type: commodity-type })
)

;; Get trader statistics
(define-read-only (get-trader-stats (trader principal))
  (map-get? trader-stats { trader: trader })
)

;; Get platform statistics
(define-read-only (get-platform-stats)
  {
    total-positions: (var-get total-positions),
    total-volume: (var-get total-volume),
    contract-paused: (var-get contract-paused)
  }
)

;; Emergency pause (owner only)
(define-public (pause-contract)
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (var-set contract-paused true)
    (ok true)
  )
)

;; Resume contract (owner only)
(define-public (resume-contract)
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (var-set contract-paused false)
    (ok true)
  )
)
