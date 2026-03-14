;; title: ayurvedic_clinic_registry
;; version: 1.0.0
;; summary: Smart contract for Ayurvedic Clinic Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)

(define-data-var clinic-counter uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map clinics
  { clinic-id: uint }
  {
    name: (string-ascii 100),
    owner: principal,
    license-number: (string-ascii 50),
    location: (string-ascii 100),
    specializations: (string-ascii 200),
    registered-at: uint,
    is-active: bool
  }
)

(define-map clinic-ratings
  { clinic-id: uint }
  {
    total-rating: uint,
    rating-count: uint,
    average-rating: uint
  }
)

(define-map practitioner-licenses
  { license-id: (string-ascii 50) }
  {
    practitioner-name: (string-ascii 100),
    clinic-id: uint,
    verified: bool,
    expires-at: uint
  }
)

(define-read-only (get-clinic-details (clinic-id uint))
  (map-get? clinics { clinic-id: clinic-id })
)

(define-read-only (get-clinic-rating (clinic-id uint))
  (map-get? clinic-ratings { clinic-id: clinic-id })
)

(define-read-only (get-practitioner-license (license-id (string-ascii 50)))
  (map-get? practitioner-licenses { license-id: license-id })
)

(define-public (register-clinic
  (name (string-ascii 100))
  (license-number (string-ascii 50))
  (location (string-ascii 100))
  (specializations (string-ascii 200))
)
  (let
    (
      (new-clinic-id (+ (var-get clinic-counter) u1))
    )
    (if (> (len name) u0)
      (begin
        (map-set clinics
          { clinic-id: new-clinic-id }
          {
            name: name,
            owner: tx-sender,
            license-number: license-number,
            location: location,
            specializations: specializations,
            registered-at: burn-block-height,
            is-active: true
          }
        )
        (map-set clinic-ratings
          { clinic-id: new-clinic-id }
          {
            total-rating: u0,
            rating-count: u0,
            average-rating: u0
          }
        )
        (var-set clinic-counter new-clinic-id)
        (ok new-clinic-id)
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

(define-public (update-clinic-status (clinic-id uint) (is-active bool))
  (let
    (
      (clinic (map-get? clinics { clinic-id: clinic-id }))
    )
    (if (is-some clinic)
      (if (is-eq (get owner (unwrap-panic clinic)) tx-sender)
        (begin
          (map-set clinics
            { clinic-id: clinic-id }
            (merge (unwrap-panic clinic) { is-active: is-active })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (add-practitioner-license
  (license-id (string-ascii 50))
  (clinic-id uint)
  (practitioner-name (string-ascii 100))
  (expires-at uint)
)
  (let
    (
      (clinic (map-get? clinics { clinic-id: clinic-id }))
    )
    (if (is-some clinic)
      (if (is-eq (get owner (unwrap-panic clinic)) tx-sender)
        (begin
          (map-set practitioner-licenses
            { license-id: license-id }
            {
              practitioner-name: practitioner-name,
              clinic-id: clinic-id,
              verified: true,
              expires-at: expires-at
            }
          )
          (ok license-id)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (rate-clinic (clinic-id uint) (rating uint))
  (let
    (
      (clinic (map-get? clinics { clinic-id: clinic-id }))
      (current-rating (map-get? clinic-ratings { clinic-id: clinic-id }))
    )
    (if (and (is-some clinic) (<= rating u5))
      (if (is-some current-rating)
        (let
          (
            (old-data (unwrap-panic current-rating))
            (new-count (+ (get rating-count old-data) u1))
            (new-total (+ (get total-rating old-data) rating))
            (new-average (/ new-total new-count))
          )
          (map-set clinic-ratings
            { clinic-id: clinic-id }
            {
              total-rating: new-total,
              rating-count: new-count,
              average-rating: new-average
            }
          )
          (ok new-average)
        )
        (err ERR-NOT-FOUND)
      )
      (err ERR-INVALID-INPUT)
    )
  )
)
