;; Perpetual Swap Contract
;; A decentralized perpetual futures trading contract with funding rate mechanisms
;; This contract enables leveraged trading with automatic funding rate adjustments

;; Define the contract
(define-trait sip-010-trait
  (
    (transfer (uint principal principal (optional (buff 34))) (response bool uint))
    (get-name () (response (string-ascii 32) uint))
    (get-symbol () (response (string-ascii 32) uint))
    (get-decimals () (response uint uint))
    (get-balance (principal) (response uint uint))
    (get-total-supply () (response uint uint))
    (get-token-uri () (response (optional (string-utf8 256)) uint))
  )
)

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-unauthorized (err u101))
(define-constant err-insufficient-balance (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-position-not-found (err u104))
(define-constant err-insufficient-margin (err u105))
(define-constant err-invalid-leverage (err u106))

;; Contract configuration
(define-data-var funding-rate int 0) ;; Current funding rate (scaled by 10^8)
(define-data-var last-funding-update uint u0)
(define-data-var funding-interval uint u3600) ;; 1 hour in seconds
(define-data-var max-leverage uint u10) ;; Maximum 10x leverage
(define-data-var maintenance-margin-ratio uint u500) ;; 5% (scaled by 10000)

;; Position tracking
(define-map positions 
  { trader: principal, asset: (string-ascii 12) }
  {
    size: int, ;; Position size (positive for long, negative for short)
    entry-price: uint,
    margin: uint,
    leverage: uint,
    last-funding-payment: uint,
    timestamp: uint
  })

;; Market data
(define-map market-data
  (string-ascii 12) ;; Asset symbol
  {
    mark-price: uint,
    index-price: uint,
    total-long: uint,
    total-short: uint,
    last-price-update: uint
  })

;; Total value locked tracking
(define-data-var total-locked uint u0)

;; Function 1: Open or modify a perpetual position
(define-public (open-position 
  (asset (string-ascii 12))
  (size int) 
  (leverage uint)
  (margin-amount uint))
  (let (
    (trader tx-sender)
    (position-key { trader: trader, asset: asset })
    (existing-position (map-get? positions position-key))
    (current-mark-price (get-mark-price asset))
    (required-margin (/ (* (if (> size 0) (to-uint size) (to-uint (* size -1))) u10000) leverage))
  )
    ;; Validation checks
    (asserts! (> leverage u0) err-invalid-leverage)
    (asserts! (<= leverage (var-get max-leverage)) err-invalid-leverage)
    (asserts! (> margin-amount u0) err-invalid-amount)
    (asserts! (>= margin-amount required-margin) err-insufficient-margin)
    (asserts! (is-some current-mark-price) err-invalid-amount)
    
    ;; Transfer margin to contract
    (try! (stx-transfer? margin-amount trader (as-contract tx-sender)))
    
    ;; Update or create position
    (match existing-position
      existing-pos
      ;; Modify existing position
      (begin
        (map-set positions position-key
          (merge existing-pos {
            size: (+ (get size existing-pos) size),
            margin: (+ (get margin existing-pos) margin-amount),
            leverage: leverage,
            timestamp: stacks-block-height
          }))
        (print { action: "position-modified", trader: trader, asset: asset, size: size })
      )
      ;; Create new position
      (begin
        (map-set positions position-key {
          size: size,
          entry-price: (unwrap! current-mark-price err-invalid-amount),
          margin: margin-amount,
          leverage: leverage,
          last-funding-payment: stacks-block-height,
          timestamp: stacks-block-height
        })
        (print { action: "position-opened", trader: trader, asset: asset, size: size })
      )
    )
    
    ;; Update market data
    (update-market-positions asset size)
    
    ;; Update total locked value
    (var-set total-locked (+ (var-get total-locked) margin-amount))
    
    (ok true)))

;; Function 2: Calculate and apply funding rate payments
(define-public (apply-funding-rate (asset (string-ascii 12)))
  (let (
    (current-time stacks-block-height)
    (last-update (var-get last-funding-update))
    (interval (var-get funding-interval))
    (market-info (unwrap! (map-get? market-data asset) err-invalid-amount))
    (total-long (get total-long market-info))
    (total-short (get total-short market-info))
    (imbalance (if (> total-long total-short) 
                   (- total-long total-short) 
                   (- total-short total-long)))
    (total-positions (+ total-long total-short))
    (new-funding-rate (if (> total-positions u0)
                         (if (> total-long total-short)
                             ;; Longs pay shorts
                             (/ (* (to-int imbalance) 100000000) (to-int total-positions))
                             ;; Shorts pay longs
                             (/ (* (to-int imbalance) -100000000) (to-int total-positions)))
                         0))
  )
    ;; Only update if enough time has passed
    (asserts! (>= (- current-time last-update) interval) err-unauthorized)
    
    ;; Update funding rate
    (var-set funding-rate new-funding-rate)
    (var-set last-funding-update current-time)
    
    ;; Update market data with new timestamp
    (map-set market-data asset
      (merge market-info { last-price-update: current-time }))
    
    (print { 
      action: "funding-rate-updated", 
      asset: asset, 
      rate: new-funding-rate,
      long-positions: total-long,
      short-positions: total-short,
      timestamp: current-time
    })
    
    (ok new-funding-rate)))

;; Helper function to get current mark price (simplified - in production would use oracle)
(define-read-only (get-mark-price (asset (string-ascii 12)))
  (match (map-get? market-data asset)
    market-info (some (get mark-price market-info))
    none))

;; Helper function to update market position totals
(define-private (update-market-positions (asset (string-ascii 12)) (size int))
  (let (
    (market-info (default-to 
      { mark-price: u50000, index-price: u50000, total-long: u0, total-short: u0, last-price-update: stacks-block-height }
      (map-get? market-data asset)))
    (size-abs (if (> size 0) (to-uint size) (to-uint (* size -1))))
  )
    (if (> size 0)
        ;; Long position
        (map-set market-data asset
          (merge market-info { total-long: (+ (get total-long market-info) size-abs) }))
        ;; Short position
        (map-set market-data asset
          (merge market-info { total-short: (+ (get total-short market-info) size-abs) })))
    true))

;; Read-only functions
(define-read-only (get-position (trader principal) (asset (string-ascii 12)))
  (map-get? positions { trader: trader, asset: asset }))

(define-read-only (get-funding-rate)
  (var-get funding-rate))

(define-read-only (get-market-info (asset (string-ascii 12)))
  (map-get? market-data asset))

(define-read-only (get-total-locked)
  (var-get total-locked))

;; Initialize market data (called once by owner)
(define-public (initialize-market (asset (string-ascii 12)) (initial-price uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set market-data asset {
      mark-price: initial-price,
      index-price: initial-price,
      total-long: u0,
      total-short: u0,
      last-price-update: stacks-block-height
    })
    (ok true)))