;; title: roofing_contractor_registry
;; version: 1.0.0
;; summary: Smart contract for Roofing Contractor Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-REGISTERED u409)
(define-constant ERR-INVALID-LICENSE u400)

(define-map contractors
  { contractor-id: principal }
  {
    name: (string-ascii 100),
    license-number: (string-ascii 50),
    years-experience: uint,
    rating: uint,
    is-certified: bool,
    registration-block: uint,
    phone: (string-ascii 20)
  }
)

(define-map contractor-reviews
  { contractor-id: principal, review-id: uint }
  {
    reviewer: principal,
    score: uint,
    comment: (string-ascii 200),
    review-block: uint
  }
)

(define-data-var total-contractors uint u0)
(define-data-var total-reviews uint u0)

(define-public (register-contractor (name (string-ascii 100)) (license-number (string-ascii 50)) (years-exp uint) (phone (string-ascii 20)))
  (let ((contractor-exists (map-get? contractors { contractor-id: tx-sender })))
    (if (is-some contractor-exists)
      (err ERR-ALREADY-REGISTERED)
      (begin
        (map-set contractors
          { contractor-id: tx-sender }
          {
            name: name,
            license-number: license-number,
            years-experience: years-exp,
            rating: u0,
            is-certified: false,
            registration-block: burn-block-height,
            phone: phone
          }
        )
        (var-set total-contractors (+ (var-get total-contractors) u1))
        (ok true)
      )
    )
  )
)

(define-public (update-rating (contractor-id principal) (new-rating uint))
  (let ((contractor (map-get? contractors { contractor-id: contractor-id })))
    (if (is-none contractor)
      (err ERR-NOT-FOUND)
      (if (> new-rating u100)
        (err ERR-INVALID-LICENSE)
        (begin
          (map-set contractors
            { contractor-id: contractor-id }
            (merge (unwrap-panic contractor) { rating: new-rating })
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (certify-contractor (contractor-id principal))
  (if (not (is-eq tx-sender (var-get contract-owner)))
    (err ERR-UNAUTHORIZED)
    (let ((contractor (map-get? contractors { contractor-id: contractor-id })))
      (if (is-none contractor)
        (err ERR-NOT-FOUND)
        (begin
          (map-set contractors
            { contractor-id: contractor-id }
            (merge (unwrap-panic contractor) { is-certified: true })
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (submit-review (contractor-id principal) (score uint) (comment (string-ascii 200)))
  (if (> score u5)
    (err ERR-INVALID-LICENSE)
    (let ((review-id (var-get total-reviews)))
      (map-set contractor-reviews
        { contractor-id: contractor-id, review-id: review-id }
        {
          reviewer: tx-sender,
          score: score,
          comment: comment,
          review-block: burn-block-height
        }
      )
      (var-set total-reviews (+ review-id u1))
      (ok review-id)
    )
  )
)

(define-read-only (get-contractor (contractor-id principal))
  (map-get? contractors { contractor-id: contractor-id })
)

(define-read-only (get-contractor-rating (contractor-id principal))
  (match (map-get? contractors { contractor-id: contractor-id })
    contractor (ok (get rating contractor))
    (err ERR-NOT-FOUND)
  )
)

(define-read-only (get-total-contractors)
  (ok (var-get total-contractors))
)

(define-data-var contract-owner principal tx-sender)
