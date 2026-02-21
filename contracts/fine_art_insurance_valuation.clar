;; title: fine_art_insurance_valuation
;; version: 1.0.0
;; summary: Smart contract for Fine Art Insurance Valuation

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-INVALID-VALUE u400)
(define-constant ERR-ARTWORK-EXISTS u409)

(define-data-var next-artwork-id uint u0)
(define-data-var valuation-fee uint u500)

(define-map artworks
  { artwork-id: uint }
  { title: (string-utf8 128), artist: (string-utf8 64), owner: principal, created-block: uint, current-valuation: uint }
)

(define-map valuations
  { artwork-id: uint, valuation-index: uint }
  { appraiser: principal, valuation-amount: uint, timestamp: uint, condition: (string-ascii 32) }
)

(define-map artwork-valuation-count
  { artwork-id: uint }
  { count: uint }
)

(define-map insurance-policies
  { artwork-id: uint }
  { policyholder: principal, coverage-amount: uint, active: bool, expiry-block: uint }
)

(define-public (register-artwork (title (string-utf8 128)) (artist (string-utf8 64)))
  (let ((artwork-id (var-get next-artwork-id)))
    (if (> (len title) u0)
      (begin
        (map-set artworks
          { artwork-id: artwork-id }
          { title: title, artist: artist, owner: tx-sender, created-block: burn-block-height, current-valuation: u0 }
        )
        (map-set artwork-valuation-count { artwork-id: artwork-id } { count: u0 })
        (var-set next-artwork-id (+ artwork-id u1))
        (ok artwork-id)
      )
      (err ERR-INVALID-VALUE)
    )
  )
)

(define-public (submit-valuation (artwork-id uint) (valuation-amount uint) (condition (string-ascii 32)))
  (let ((artwork (map-get? artworks { artwork-id: artwork-id }))
        (current-count (default-to { count: u0 } (map-get? artwork-valuation-count { artwork-id: artwork-id })))
        (count-val (get count current-count)))
    (if (is-some artwork)
      (if (> valuation-amount u0)
        (begin
          (map-set valuations
            { artwork-id: artwork-id, valuation-index: count-val }
            { appraiser: tx-sender, valuation-amount: valuation-amount, timestamp: burn-block-height, condition: condition }
          )
          (map-set artwork-valuation-count { artwork-id: artwork-id } { count: (+ count-val u1) })
          (map-set artworks
            { artwork-id: artwork-id }
            (merge (unwrap-panic artwork) { current-valuation: valuation-amount })
          )
          (ok true)
        )
        (err ERR-INVALID-VALUE)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (create-insurance-policy (artwork-id uint) (coverage-amount uint) (duration-blocks uint))
  (let ((artwork (map-get? artworks { artwork-id: artwork-id })))
    (if (is-some artwork)
      (if (>= coverage-amount (get current-valuation (unwrap-panic artwork)))
        (begin
          (map-set insurance-policies
            { artwork-id: artwork-id }
            { policyholder: tx-sender, coverage-amount: coverage-amount, active: true, expiry-block: (+ burn-block-height duration-blocks) }
          )
          (ok true)
        )
        (err ERR-INVALID-VALUE)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (update-insurance-status (artwork-id uint) (is-active bool))
  (let ((policy (map-get? insurance-policies { artwork-id: artwork-id })))
    (if (is-some policy)
      (if (is-eq tx-sender (get policyholder (unwrap-panic policy)))
        (begin
          (map-set insurance-policies
            { artwork-id: artwork-id }
            (merge (unwrap-panic policy) { active: is-active })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-artwork (artwork-id uint))
  (map-get? artworks { artwork-id: artwork-id })
)

(define-read-only (get-latest-valuation (artwork-id uint))
  (let ((count-data (map-get? artwork-valuation-count { artwork-id: artwork-id })))
    (if (is-some count-data)
      (let ((count-val (get count (unwrap-panic count-data))))
        (if (> count-val u0)
          (map-get? valuations { artwork-id: artwork-id, valuation-index: (- count-val u1) })
          none
        )
      )
      none
    )
  )
)

(define-read-only (get-insurance-policy (artwork-id uint))
  (map-get? insurance-policies { artwork-id: artwork-id })
)
