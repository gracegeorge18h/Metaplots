(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_PLOT_NOT_FOUND (err u101))
(define-constant ERR_PLOT_ALREADY_EXISTS (err u102))
(define-constant ERR_NOT_OWNER (err u103))
(define-constant ERR_INVALID_COORDINATES (err u104))
(define-constant ERR_PLOT_NOT_FOR_SALE (err u105))
(define-constant ERR_INSUFFICIENT_PAYMENT (err u106))
(define-constant ERR_CANNOT_TRANSFER_TO_SELF (err u107))
(define-constant ERR_INVALID_PRICE (err u108))

(define-map plots
  { x: int, y: int }
  {
    owner: principal,
    metadata-uri: (string-ascii 256),
    for-sale: bool,
    price: uint,
    created-at: uint,
    last-updated: uint
  }
)

(define-map plot-count principal uint)
(define-map world-stats 
  { key: (string-ascii 20) }
  { value: uint }
)

(define-data-var total-plots uint u0)
(define-data-var registration-fee uint u1000000)

(define-public (register-plot (x int) (y int) (metadata-uri (string-ascii 256)))
  (let (
    (plot-id { x: x, y: y })
    (current-block stacks-block-height)
  )
    (asserts! (is-valid-coordinates x y) ERR_INVALID_COORDINATES)
    (asserts! (is-none (map-get? plots plot-id)) ERR_PLOT_ALREADY_EXISTS)
    (try! (stx-transfer? (var-get registration-fee) tx-sender CONTRACT_OWNER))
    (map-set plots plot-id {
      owner: tx-sender,
      metadata-uri: metadata-uri,
      for-sale: false,
      price: u0,
      created-at: current-block,
      last-updated: current-block
    })
    (map-set plot-count tx-sender 
      (+ (default-to u0 (map-get? plot-count tx-sender)) u1))
    (var-set total-plots (+ (var-get total-plots) u1))
    (update-world-stat "total-plots" (var-get total-plots))
    (ok plot-id)
  )
)

(define-public (transfer-plot (x int) (y int) (new-owner principal))
  (let (
    (plot-id { x: x, y: y })
    (plot-data (unwrap! (map-get? plots plot-id) ERR_PLOT_NOT_FOUND))
  )
    (asserts! (is-eq (get owner plot-data) tx-sender) ERR_NOT_OWNER)
    (asserts! (not (is-eq tx-sender new-owner)) ERR_CANNOT_TRANSFER_TO_SELF)
    (map-set plots plot-id (merge plot-data {
      owner: new-owner,
      for-sale: false,
      price: u0,
      last-updated: stacks-block-height
    }))
    (map-set plot-count tx-sender 
      (- (default-to u0 (map-get? plot-count tx-sender)) u1))
    (map-set plot-count new-owner 
      (+ (default-to u0 (map-get? plot-count new-owner)) u1))
    (ok true)
  )
)

(define-public (list-plot-for-sale (x int) (y int) (price uint))
  (let (
    (plot-id { x: x, y: y })
    (plot-data (unwrap! (map-get? plots plot-id) ERR_PLOT_NOT_FOUND))
  )
    (asserts! (is-eq (get owner plot-data) tx-sender) ERR_NOT_OWNER)
    (asserts! (> price u0) ERR_INVALID_PRICE)
    (map-set plots plot-id (merge plot-data {
      for-sale: true,
      price: price,
      last-updated: stacks-block-height
    }))
    (ok true)
  )
)

(define-public (remove-plot-from-sale (x int) (y int))
  (let (
    (plot-id { x: x, y: y })
    (plot-data (unwrap! (map-get? plots plot-id) ERR_PLOT_NOT_FOUND))
  )
    (asserts! (is-eq (get owner plot-data) tx-sender) ERR_NOT_OWNER)
    (map-set plots plot-id (merge plot-data {
      for-sale: false,
      price: u0,
      last-updated: stacks-block-height
    }))
    (ok true)
  )
)

(define-public (buy-plot (x int) (y int))
  (let (
    (plot-id { x: x, y: y })
    (plot-data (unwrap! (map-get? plots plot-id) ERR_PLOT_NOT_FOUND))
    (plot-price (get price plot-data))
    (plot-owner (get owner plot-data))
  )
    (asserts! (get for-sale plot-data) ERR_PLOT_NOT_FOR_SALE)
    (asserts! (not (is-eq tx-sender plot-owner)) ERR_CANNOT_TRANSFER_TO_SELF)
    (try! (stx-transfer? plot-price tx-sender plot-owner))
    (map-set plots plot-id (merge plot-data {
      owner: tx-sender,
      for-sale: false,
      price: u0,
      last-updated: stacks-block-height
    }))
    (map-set plot-count plot-owner 
      (- (default-to u0 (map-get? plot-count plot-owner)) u1))
    (map-set plot-count tx-sender 
      (+ (default-to u0 (map-get? plot-count tx-sender)) u1))
    (ok true)
  )
)

(define-public (update-plot-metadata (x int) (y int) (new-metadata-uri (string-ascii 256)))
  (let (
    (plot-id { x: x, y: y })
    (plot-data (unwrap! (map-get? plots plot-id) ERR_PLOT_NOT_FOUND))
  )
    (asserts! (is-eq (get owner plot-data) tx-sender) ERR_NOT_OWNER)
    (map-set plots plot-id (merge plot-data {
      metadata-uri: new-metadata-uri,
      last-updated: stacks-block-height
    }))
    (ok true)
  )
)

(define-public (set-registration-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (var-set registration-fee new-fee)
    (ok true)
  )
)

(define-read-only (get-plot (x int) (y int))
  (map-get? plots { x: x, y: y })
)

(define-read-only (get-plot-owner (x int) (y int))
  (match (map-get? plots { x: x, y: y })
    plot-data (some (get owner plot-data))
    none
  )
)

(define-read-only (is-plot-for-sale (x int) (y int))
  (match (map-get? plots { x: x, y: y })
    plot-data (get for-sale plot-data)
    false
  )
)

(define-read-only (get-plot-price (x int) (y int))
  (match (map-get? plots { x: x, y: y })
    plot-data (if (get for-sale plot-data) (some (get price plot-data)) none)
    none
  )
)

(define-read-only (get-user-plot-count (user principal))
  (default-to u0 (map-get? plot-count user))
)

(define-read-only (get-total-plots)
  (var-get total-plots)
)

(define-read-only (get-registration-fee)
  (var-get registration-fee)
)

(define-read-only (get-contract-owner)
  CONTRACT_OWNER
)

(define-private (is-valid-coordinates (x int) (y int))
  (and 
    (>= x -1000000)
    (<= x 1000000)
    (>= y -1000000)
    (<= y 1000000)
  )
)

(define-private (update-world-stat (key (string-ascii 20)) (value uint))
  (map-set world-stats { key: key } { value: value })
)

(define-read-only (get-world-stat (key (string-ascii 20)))
  (map-get? world-stats { key: key })
)

(define-public (batch-register-plots (plots-data (list 10 { x: int, y: int, metadata-uri: (string-ascii 256) })))
  (let (
    (total-fee (* (len plots-data) (var-get registration-fee)))
  )
    (try! (stx-transfer? total-fee tx-sender CONTRACT_OWNER))
    (fold register-plot-helper plots-data (ok (list)))
  )
)

(define-private (register-plot-helper 
  (plot-data { x: int, y: int, metadata-uri: (string-ascii 256) })
  (prev-result (response (list 10 { x: int, y: int }) uint))
)
  (match prev-result
    success-list
      (let (
        (plot-id { x: (get x plot-data), y: (get y plot-data) })
        (current-block stacks-block-height)
      )
        (if (and 
              (is-valid-coordinates (get x plot-data) (get y plot-data))
              (is-none (map-get? plots plot-id)))
          (begin
            (map-set plots plot-id {
              owner: tx-sender,
              metadata-uri: (get metadata-uri plot-data),
              for-sale: false,
              price: u0,
              created-at: current-block,
              last-updated: current-block
            })
            (map-set plot-count tx-sender 
              (+ (default-to u0 (map-get? plot-count tx-sender)) u1))
            (var-set total-plots (+ (var-get total-plots) u1))
            (ok (unwrap-panic (as-max-len? (append success-list plot-id) u10)))
          )
          (ok success-list)
        )
      )
    error-val (err error-val)
  )
)