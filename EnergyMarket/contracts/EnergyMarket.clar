;; EnergyMarket - Decentralized Energy Credit Trading Platform
;; A decentralized marketplace for trading renewable energy credits on Stacks blockchain

;; Constants
(define-constant platform-operator tx-sender)
(define-constant err-operator-only (err u600))
(define-constant err-invalid-credit-amount (err u601))
(define-constant err-invalid-efficiency (err u602))
(define-constant err-access-denied (err u603))
(define-constant err-already-registered (err u604))
(define-constant err-not-registered (err u605))

;; Data Variables
(define-data-var base-credit-value uint u1000) ;; Base energy credit value in micro-units
(define-data-var efficiency-multiplier uint u150) ;; 1.5x efficiency factor (150%)
(define-data-var producer-count uint u0)

;; Data Maps
(define-map market-snapshots
  { snapshot-block: uint }
  {
    solar-credit: uint,
    wind-credit: uint,
    hydro-credit: uint,
    efficiency-index: uint,
    timestamp: uint
  }
)

(define-map energy-producers
  { producer: principal }
  { is-certified: bool, credits-generated: uint }
)

(define-map consumer-profiles
  { consumer: principal }
  {
    credit-limit: uint,
    auto-purchase: bool,
    energy-source: (string-ascii 10)
  }
)

(define-map trade-records
  { trade-id: (buff 32) }
  {
    trader: principal,
    credit-amount: uint,
    source-type: (string-ascii 10),
    trade-block: uint,
    settled: bool
  }
)

;; Read-only functions

(define-read-only (get-current-market-rates)
  (let ((current-block stacks-block-height))
    (default-to
      {
        solar-credit: (var-get base-credit-value),
        wind-credit: (* (var-get base-credit-value) u2),
        hydro-credit: (* (var-get base-credit-value) u3),
        efficiency-index: u50,
        timestamp: u0
      }
      (map-get? market-snapshots { snapshot-block: current-block })
    )
  )
)

(define-read-only (get-credit-by-source (source-type (string-ascii 10)))
  (let ((rates (get-current-market-rates)))
    (if (is-eq source-type "basic")
      (ok (get solar-credit rates))
      (if (is-eq source-type "standard")
        (ok (get wind-credit rates))
        (if (is-eq source-type "premium")
          (ok (get hydro-credit rates))
          (ok (get wind-credit rates))
        )
      )
    )
  )
)

(define-read-only (get-consumer-profile (consumer principal))
  (default-to
    {
      credit-limit: u10000000,
      auto-purchase: false,
      energy-source: "standard"
    }
    (map-get? consumer-profiles { consumer: consumer })
  )
)

(define-read-only (calculate-total-credits (source-type (string-ascii 10)) (quantity uint))
  (let ((credit-value (unwrap! (get-credit-by-source source-type) (err u0))))
    (ok (* credit-value quantity))
  )
)

(define-read-only (get-efficiency-index)
  (ok (get efficiency-index (get-current-market-rates)))
)

(define-read-only (verify-producer-status (producer-address principal))
  (match (map-get? energy-producers { producer: producer-address })
    producer-info (ok (get is-certified producer-info))
    (ok false)
  )
)

;; Public functions

(define-public (register-as-producer)
  (let ((existing-producer (map-get? energy-producers { producer: tx-sender })))
    (asserts! (is-none existing-producer) err-already-registered)
    (map-set energy-producers
      { producer: tx-sender }
      { is-certified: true, credits-generated: u0 }
    )
    (var-set producer-count (+ (var-get producer-count) u1))
    (ok true)
  )
)

(define-public (submit-energy-credits 
    (solar uint) 
    (wind uint) 
    (hydro uint) 
    (efficiency uint))
  (let ((producer-info (unwrap! (map-get? energy-producers { producer: tx-sender }) err-access-denied)))
    (asserts! (get is-certified producer-info) err-access-denied)
    (asserts! (and (> solar u0) (> wind solar) (> hydro wind)) err-invalid-credit-amount)
    (asserts! (<= efficiency u100) err-invalid-efficiency)
    
    (map-set market-snapshots
      { snapshot-block: stacks-block-height }
      {
        solar-credit: solar,
        wind-credit: wind,
        hydro-credit: hydro,
        efficiency-index: efficiency,
        timestamp: stacks-block-height
      }
    )
    
    (map-set energy-producers
      { producer: tx-sender }
      { 
        is-certified: true, 
        credits-generated: (+ (get credits-generated producer-info) u1)
      }
    )
    (ok true)
  )
)

(define-public (configure-consumer-settings 
    (limit uint) 
    (auto-buy bool) 
    (source-type (string-ascii 10)))
  (begin
    (map-set consumer-profiles
      { consumer: tx-sender }
      {
        credit-limit: limit,
        auto-purchase: auto-buy,
        energy-source: source-type
      }
    )
    (ok true)
  )
)

(define-public (execute-trade 
    (trade-id (buff 32)) 
    (source-type (string-ascii 10)))
  (let ((credit-value (unwrap! (get-credit-by-source source-type) err-invalid-credit-amount)))
    (map-set trade-records
      { trade-id: trade-id }
      {
        trader: tx-sender,
        credit-amount: credit-value,
        source-type: source-type,
        trade-block: stacks-block-height,
        settled: false
      }
    )
    (ok credit-value)
  )
)

(define-public (settle-trade (trade-id (buff 32)))
  (let ((trade-info (unwrap! (map-get? trade-records { trade-id: trade-id }) err-not-registered)))
    (asserts! (is-eq (get trader trade-info) tx-sender) err-access-denied)
    (map-set trade-records
      { trade-id: trade-id }
      (merge trade-info { settled: true })
    )
    (ok true)
  )
)

;; Admin functions

(define-public (update-base-credit-value (new-value uint))
  (begin
    (asserts! (is-eq tx-sender platform-operator) err-operator-only)
    (asserts! (> new-value u0) err-invalid-credit-amount)
    (var-set base-credit-value new-value)
    (ok true)
  )
)

(define-public (update-efficiency-multiplier (new-multiplier uint))
  (begin
    (asserts! (is-eq tx-sender platform-operator) err-operator-only)
    (asserts! (> new-multiplier u100) err-invalid-credit-amount)
    (var-set efficiency-multiplier new-multiplier)
    (ok true)
  )
)

(define-public (revoke-producer-certification (producer principal))
  (begin
    (asserts! (is-eq tx-sender platform-operator) err-operator-only)
    (let ((producer-info (unwrap! (map-get? energy-producers { producer: producer }) err-not-registered)))
      (map-set energy-producers
        { producer: producer }
        (merge producer-info { is-certified: false })
      )
      (ok true)
    )
  )
)