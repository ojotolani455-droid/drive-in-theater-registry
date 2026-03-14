;; title: drive_in_theater_registry
;; version: 1.0.0
;; summary: Smart contract for Drive-In Theater Registry

(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-UNAUTHORIZED (err u403))
(define-constant ERR-INVALID-INPUT (err u400))
(define-constant ERR-ALREADY-EXISTS (err u409))
(define-constant CONTRACT-OWNER tx-sender)

(define-map theaters
  { theater-id: uint }
  {
    name: (string-ascii 100),
    location: (string-ascii 200),
    owner: principal,
    created-at: uint,
    is-active: bool,
    capacity: uint
  }
)

(define-map theater-ratings
  { theater-id: uint }
  {
    total-rating: uint,
    review-count: uint
  }
)

(define-data-var theater-counter uint u0)
(define-data-var contract-paused bool false)

(define-public (register-theater (name (string-ascii 100)) (location (string-ascii 200)) (capacity uint))
  (let ((theater-id (+ (var-get theater-counter) u1)))
    (if (or (is-eq (len name) u0) (is-eq capacity u0))
      ERR-INVALID-INPUT
      (begin
        (map-set theaters
          { theater-id: theater-id }
          {
            name: name,
            location: location,
            owner: tx-sender,
            created-at: burn-block-height,
            is-active: true,
            capacity: capacity
          }
        )
        (map-set theater-ratings
          { theater-id: theater-id }
          { total-rating: u0, review-count: u0 }
        )
        (var-set theater-counter theater-id)
        (ok theater-id)
      )
    )
  )
)

(define-public (update-theater-status (theater-id uint) (is-active bool))
  (let ((theater (map-get? theaters { theater-id: theater-id })))
    (match theater
      theater-data
      (if (is-eq (get owner theater-data) tx-sender)
        (begin
          (map-set theaters
            { theater-id: theater-id }
            (merge theater-data { is-active: is-active })
          )
          (ok true)
        )
        ERR-UNAUTHORIZED
      )
      ERR-NOT-FOUND
    )
  )
)

(define-public (submit-review (theater-id uint) (rating uint))
  (let ((theater (map-get? theaters { theater-id: theater-id }))
        (ratings (map-get? theater-ratings { theater-id: theater-id })))
    (if (or (> rating u5) (< rating u1))
      ERR-INVALID-INPUT
      (match ratings
        rating-data
        (begin
          (map-set theater-ratings
            { theater-id: theater-id }
            {
              total-rating: (+ (get total-rating rating-data) rating),
              review-count: (+ (get review-count rating-data) u1)
            }
          )
          (ok true)
        )
        ERR-NOT-FOUND
      )
    )
  )
)

(define-public (deactivate-theater (theater-id uint))
  (let ((theater (map-get? theaters { theater-id: theater-id })))
    (match theater
      theater-data
      (if (or (is-eq (get owner theater-data) tx-sender) (is-eq tx-sender CONTRACT-OWNER))
        (begin
          (map-set theaters
            { theater-id: theater-id }
            (merge theater-data { is-active: false })
          )
          (ok true)
        )
        ERR-UNAUTHORIZED
      )
      ERR-NOT-FOUND
    )
  )
)

(define-read-only (get-theater (theater-id uint))
  (map-get? theaters { theater-id: theater-id })
)

(define-read-only (get-theater-rating (theater-id uint))
  (map-get? theater-ratings { theater-id: theater-id })
)

(define-read-only (get-average-rating (theater-id uint))
  (let ((ratings (map-get? theater-ratings { theater-id: theater-id })))
    (match ratings
      rating-data
      (if (> (get review-count rating-data) u0)
        (ok (/ (get total-rating rating-data) (get review-count rating-data)))
        (ok u0)
      )
      ERR-NOT-FOUND
    )
  )
)
