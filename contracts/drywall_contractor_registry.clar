;; title: drywall_contractor_registry
;; version: 1.0.0
;; summary: Smart contract for Drywall Contractor Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-REGISTERED u409)
(define-constant ERR-INVALID-INPUT u400)
(define-constant CONTRACT-OWNER tx-sender)

(define-data-var next-contractor-id uint u1)
(define-data-var total-registered uint u0)

(define-map contractors
  { id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    license-number: (string-ascii 50),
    specialty: (string-ascii 100),
    hourly-rate: uint,
    years-experience: uint,
    registered-at: uint,
    is-active: bool
  }
)

(define-map contractor-by-owner
  { owner: principal }
  { id: uint }
)

(define-map reviews
  { contractor-id: uint, review-id: uint }
  {
    reviewer: principal,
    rating: uint,
    comment: (string-ascii 200),
    created-at: uint
  }
)

(define-map contractor-review-count
  { id: uint }
  { count: uint }
)

(define-public (register-contractor (name (string-ascii 100)) (license-number (string-ascii 50)) (specialty (string-ascii 100)) (hourly-rate uint) (years-experience uint))
  (let ((contractor-id (var-get next-contractor-id)))
    (if (is-none (map-get? contractor-by-owner { owner: tx-sender }))
      (begin
        (map-set contractors
          { id: contractor-id }
          {
            owner: tx-sender,
            name: name,
            license-number: license-number,
            specialty: specialty,
            hourly-rate: hourly-rate,
            years-experience: years-experience,
            registered-at: burn-block-height,
            is-active: true
          }
        )
        (map-set contractor-by-owner
          { owner: tx-sender }
          { id: contractor-id }
        )
        (var-set next-contractor-id (+ contractor-id u1))
        (var-set total-registered (+ (var-get total-registered) u1))
        (ok contractor-id)
      )
      (err ERR-ALREADY-REGISTERED)
    )
  )
)

(define-public (update-hourly-rate (new-rate uint))
  (match (map-get? contractor-by-owner { owner: tx-sender })
    contractor-entry
      (let ((id (get id contractor-entry)))
        (match (map-get? contractors { id: id })
          contractor-data
            (begin
              (map-set contractors
                { id: id }
                (merge contractor-data { hourly-rate: new-rate })
              )
              (ok true)
            )
          (err ERR-NOT-FOUND)
        )
      )
    (err ERR-NOT-FOUND)
  )
)

(define-public (deactivate-contractor)
  (match (map-get? contractor-by-owner { owner: tx-sender })
    contractor-entry
      (let ((id (get id contractor-entry)))
        (match (map-get? contractors { id: id })
          contractor-data
            (begin
              (map-set contractors
                { id: id }
                (merge contractor-data { is-active: false })
              )
              (ok true)
            )
          (err ERR-NOT-FOUND)
        )
      )
    (err ERR-NOT-FOUND)
  )
)

(define-public (submit-review (contractor-id uint) (rating uint) (comment (string-ascii 200)))
  (if (and (>= rating u1) (<= rating u5))
    (match (map-get? contractors { id: contractor-id })
      contractor-data
        (let ((review-count (default-to u0 (get count (map-get? contractor-review-count { id: contractor-id })))))
          (map-set reviews
            { contractor-id: contractor-id, review-id: review-count }
            {
              reviewer: tx-sender,
              rating: rating,
              comment: comment,
              created-at: burn-block-height
            }
          )
          (map-set contractor-review-count
            { id: contractor-id }
            { count: (+ review-count u1) }
          )
          (ok true)
        )
      (err ERR-NOT-FOUND)
    )
    (err ERR-INVALID-INPUT)
  )
)

(define-read-only (get-contractor-info (contractor-id uint))
  (map-get? contractors { id: contractor-id })
)

(define-read-only (get-contractor-by-owner (owner principal))
  (map-get? contractor-by-owner { owner: owner })
)

(define-read-only (get-total-contractors)
  (ok (var-get total-registered))
)

(define-read-only (get-review-count (contractor-id uint))
  (ok (default-to u0 (get count (map-get? contractor-review-count { id: contractor-id }))))
)
