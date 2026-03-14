;; title: auto_body_estimator_registry
;; version: 1.0.0
;; summary: Smart contract for Auto Body Estimator Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-LICENSE u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INACTIVE u403)

(define-constant CONTRACT-OWNER tx-sender)

(define-data-var estimator-counter uint u0)

(define-map estimators
  { estimator-id: uint }
  {
    name: (string-ascii 100),
    license-number: (string-ascii 50),
    phone: (string-ascii 20),
    email: (string-ascii 100),
    certified: bool,
    active: bool,
    registered-at: uint,
    owner: principal
  }
)

(define-map license-lookup
  { license: (string-ascii 50) }
  { estimator-id: uint }
)

(define-map ratings
  { estimator-id: uint }
  { total-reviews: uint, total-score: uint }
)

(define-read-only (get-estimator (estimator-id uint))
  (ok (map-get? estimators { estimator-id: estimator-id }))
)

(define-read-only (get-estimator-by-license (license (string-ascii 50)))
  (match (map-get? license-lookup { license: license })
    license-data (ok (map-get? estimators { estimator-id: (get estimator-id license-data) }))
    (err ERR-NOT-FOUND)
  )
)

(define-read-only (get-average-rating (estimator-id uint))
  (match (map-get? ratings { estimator-id: estimator-id })
    rating-data
    (if (> (get total-reviews rating-data) u0)
      (ok (/ (get total-score rating-data) (get total-reviews rating-data)))
      (ok u0)
    )
    (ok u0)
  )
)

(define-public (register-estimator
  (name (string-ascii 100))
  (license-number (string-ascii 50))
  (phone (string-ascii 20))
  (email (string-ascii 100))
)
  (let ((new-id (+ (var-get estimator-counter) u1)))
    (if (is-some (map-get? license-lookup { license: license-number }))
      (err ERR-ALREADY-EXISTS)
      (begin
        (map-set estimators
          { estimator-id: new-id }
          {
            name: name,
            license-number: license-number,
            phone: phone,
            email: email,
            certified: false,
            active: true,
            registered-at: burn-block-height,
            owner: tx-sender
          }
        )
        (map-set license-lookup
          { license: license-number }
          { estimator-id: new-id }
        )
        (var-set estimator-counter new-id)
        (ok new-id)
      )
    )
  )
)

(define-public (certify-estimator (estimator-id uint))
  (if (not (is-eq tx-sender CONTRACT-OWNER))
    (err ERR-UNAUTHORIZED)
    (match (map-get? estimators { estimator-id: estimator-id })
      estimator
      (begin
        (map-set estimators
          { estimator-id: estimator-id }
          (merge estimator { certified: true })
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (deactivate-estimator (estimator-id uint))
  (match (map-get? estimators { estimator-id: estimator-id })
    estimator
    (if (not (is-eq tx-sender (get owner estimator)))
      (err ERR-UNAUTHORIZED)
      (begin
        (map-set estimators
          { estimator-id: estimator-id }
          (merge estimator { active: false })
        )
        (ok true)
      )
    )
    (err ERR-NOT-FOUND)
  )
)

(define-public (submit-rating (estimator-id uint) (score uint))
  (if (or (< score u1) (> score u5))
    (err ERR-INVALID-LICENSE)
    (match (map-get? estimators { estimator-id: estimator-id })
      estimator
      (if (not (get active estimator))
        (err ERR-INACTIVE)
        (begin
          (match (map-get? ratings { estimator-id: estimator-id })
            current-rating
            (map-set ratings
              { estimator-id: estimator-id }
              {
                total-reviews: (+ (get total-reviews current-rating) u1),
                total-score: (+ (get total-score current-rating) score)
              }
            )
            (map-set ratings
              { estimator-id: estimator-id }
              { total-reviews: u1, total-score: score }
            )
          )
          (ok true)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)
