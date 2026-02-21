;; title: investment_club_portfolio_tracking
;; version: 1.0.0
;; summary: Smart contract for Investment Club Portfolio Tracking

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-INVALID-AMOUNT u400)
(define-constant ERR-MEMBER-EXISTS u409)
(define-constant ERR-INSUFFICIENT-BALANCE u402)

(define-data-var club-name (string-ascii 256) "Investment Club")
(define-data-var total-club-value uint u0)
(define-data-var member-count uint u0)

(define-map members
  { member-address: principal }
  { shares: uint, entry-height: uint }
)

(define-map portfolio
  { asset-symbol: (string-ascii 32) }
  { quantity: uint, price-per-unit: uint, timestamp: uint }
)

(define-map member-contributions
  { member-address: principal }
  { total-contributed: uint, withdrawal-amount: uint }
)

(define-read-only (get-member-info (member-address principal))
  (map-get? members { member-address: member-address })
)

(define-read-only (get-asset-value (asset-symbol (string-ascii 32)))
  (let ((asset (map-get? portfolio { asset-symbol: asset-symbol })))
    (match asset
      asset-data (ok (* (get quantity asset-data) (get price-per-unit asset-data)))
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-total-members)
  (ok (var-get member-count))
)

(define-public (add-member (new-member principal) (initial-shares uint))
  (let ((existing (map-get? members { member-address: new-member })))
    (match existing
      existing-member (err ERR-MEMBER-EXISTS)
      (begin
        (map-set members
          { member-address: new-member }
          { shares: initial-shares, entry-height: burn-block-height }
        )
        (map-set member-contributions
          { member-address: new-member }
          { total-contributed: initial-shares, withdrawal-amount: u0 }
        )
        (var-set member-count (+ (var-get member-count) u1))
        (ok true)
      )
    )
  )
)

(define-public (add-asset (asset-symbol (string-ascii 32)) (quantity uint) (price-per-unit uint))
  (if (or (is-eq quantity u0) (is-eq price-per-unit u0))
    (err ERR-INVALID-AMOUNT)
    (begin
      (map-set portfolio
        { asset-symbol: asset-symbol }
        { quantity: quantity, price-per-unit: price-per-unit, timestamp: burn-block-height }
      )
      (var-set total-club-value (+ (var-get total-club-value) (* quantity price-per-unit)))
      (ok true)
    )
  )
)

(define-public (update-asset-price (asset-symbol (string-ascii 32)) (new-price uint))
  (let ((asset (map-get? portfolio { asset-symbol: asset-symbol })))
    (match asset
      asset-data (begin
        (map-set portfolio
          { asset-symbol: asset-symbol }
          { quantity: (get quantity asset-data), price-per-unit: new-price, timestamp: burn-block-height }
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (record-member-contribution (member-address principal) (contribution-amount uint))
  (let ((member (map-get? members { member-address: member-address }))
        (current-contribution (map-get? member-contributions { member-address: member-address })))
    (if (is-none member)
      (err ERR-NOT-FOUND)
      (match current-contribution
        contrib-data (begin
          (map-set member-contributions
            { member-address: member-address }
            { total-contributed: (+ (get total-contributed contrib-data) contribution-amount), withdrawal-amount: (get withdrawal-amount contrib-data) }
          )
          (ok true)
        )
        (err ERR-NOT-FOUND)
      )
    )
  )
)

(define-public (withdraw-funds (member-address principal) (withdrawal-amount uint))
  (let ((member (map-get? members { member-address: member-address }))
        (contribution (map-get? member-contributions { member-address: member-address })))
    (if (is-none member)
      (err ERR-UNAUTHORIZED)
      (match contribution
        contrib-data (if (> withdrawal-amount (get total-contributed contrib-data))
          (err ERR-INSUFFICIENT-BALANCE)
          (begin
            (map-set member-contributions
              { member-address: member-address }
              { total-contributed: (get total-contributed contrib-data), withdrawal-amount: (+ (get withdrawal-amount contrib-data) withdrawal-amount) }
            )
            (ok true)
          )
        )
        (err ERR-NOT-FOUND)
      )
    )
  )
)
