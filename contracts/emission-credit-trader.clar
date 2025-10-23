;; Emission Credit Trader
;; Carbon offset marketplace

;; Constants  
(define-constant err-unauthorized (err u102))
(define-constant err-not-found (err u101))

;; Data
(define-data-var credit-nonce uint u0)

;; Credits
(define-map carbon-credits
  { credit-id: uint }
  { issuer: principal, project-type: (string-ascii 50), amount-tons: uint, price: uint, is-available: bool, is-verified: bool }
)

;; Trades
(define-map credit-trades
  { trade-id: uint }
  { credit-id: uint, buyer: principal, seller: principal, amount: uint, trade-block: uint }
)

(define-data-var trade-nonce uint u0)

;; Read-only
(define-read-only (get-credit (credit-id uint))
  (map-get? carbon-credits { credit-id: credit-id })
)

;; Public
(define-public (issue-credit (project-type (string-ascii 50)) (amount-tons uint) (price uint))
  (let ((credit-id (var-get credit-nonce)))
    (map-set carbon-credits
      { credit-id: credit-id }
      { issuer: tx-sender, project-type: project-type, amount-tons: amount-tons, price: price, is-available: true, is-verified: false }
    )
    (var-set credit-nonce (+ credit-id u1))
    (ok credit-id)
  )
)

(define-public (verify-credit (credit-id uint))
  (let ((credit (unwrap! (map-get? carbon-credits { credit-id: credit-id }) err-not-found)))
    (map-set carbon-credits
      { credit-id: credit-id }
      (merge credit { is-verified: true })
    )
    (ok true)
  )
)

(define-public (trade-credit (credit-id uint) (amount-tons uint))
  (let
    ((credit (unwrap! (map-get? carbon-credits { credit-id: credit-id }) err-not-found))
     (trade-id (var-get trade-nonce)))
    (asserts! (get is-available credit) err-unauthorized)
    (asserts! (get is-verified credit) err-unauthorized)
    (map-set credit-trades
      { trade-id: trade-id }
      { credit-id: credit-id, buyer: tx-sender, seller: (get issuer credit), amount: amount-tons, trade-block: stacks-block-height }
    )
    (var-set trade-nonce (+ trade-id u1))
    (ok trade-id)
  )
)

(define-public (retire-credit (credit-id uint))
  (let ((credit (unwrap! (map-get? carbon-credits { credit-id: credit-id }) err-not-found)))
    (map-set carbon-credits
      { credit-id: credit-id }
      (merge credit { is-available: false })
    )
    (ok true)
  )
)
