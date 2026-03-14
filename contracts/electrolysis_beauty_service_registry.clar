;; title: electrolysis_beauty_service_registry
;; version: 1.0.0
;; summary: Smart contract for Electrolysis Beauty Service Registry

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-UNAUTHORIZED (err u403))
(define-constant ERR-INVALID-INPUT (err u400))
(define-constant ERR-ALREADY-EXISTS (err u409))
(define-constant MAX-SERVICE-NAME u100)
(define-constant MAX-PROVIDER-NAME u50)

(define-map service-providers
  { provider-id: uint }
  { name: (string-ascii 50), license: (string-ascii 100), principal: principal, created-at: uint, active: bool }
)

(define-map services
  { service-id: uint }
  { provider-id: uint, name: (string-ascii 100), price: uint, duration-minutes: uint, created-at: uint }
)

(define-map appointments
  { appointment-id: uint }
  { service-id: uint, client: principal, provider-id: uint, scheduled-block: uint, completed: bool, created-at: uint }
)

(define-map provider-ratings
  { provider-id: uint }
  { total-rating: uint, review-count: uint, average-rating: uint }
)

(define-data-var next-provider-id uint u1)
(define-data-var next-service-id uint u1)
(define-data-var next-appointment-id uint u1)

(define-public (register-provider (name (string-ascii 50)) (license (string-ascii 100)))
  (let ((provider-id (var-get next-provider-id)))
    (if (is-eq (len name) u0)
      ERR-INVALID-INPUT
      (begin
        (map-set service-providers
          { provider-id: provider-id }
          { name: name, license: license, principal: tx-sender, created-at: burn-block-height, active: true }
        )
        (var-set next-provider-id (+ provider-id u1))
        (ok provider-id)
      )
    )
  )
)

(define-public (add-service (provider-id uint) (name (string-ascii 100)) (price uint) (duration-minutes uint))
  (let ((provider (map-get? service-providers { provider-id: provider-id })))
    (match provider
      provider-data
        (if (is-eq (get principal provider-data) tx-sender)
          (let ((service-id (var-get next-service-id)))
            (map-set services
              { service-id: service-id }
              { provider-id: provider-id, name: name, price: price, duration-minutes: duration-minutes, created-at: burn-block-height }
            )
            (var-set next-service-id (+ service-id u1))
            (ok service-id)
          )
          ERR-UNAUTHORIZED
        )
      ERR-NOT-FOUND
    )
  )
)

(define-public (book-appointment (service-id uint) (scheduled-block uint))
  (let ((service (map-get? services { service-id: service-id })))
    (match service
      service-data
        (let ((appointment-id (var-get next-appointment-id)))
          (map-set appointments
            { appointment-id: appointment-id }
            { service-id: service-id, client: tx-sender, provider-id: (get provider-id service-data), scheduled-block: scheduled-block, completed: false, created-at: burn-block-height }
          )
          (var-set next-appointment-id (+ appointment-id u1))
          (ok appointment-id)
        )
      ERR-NOT-FOUND
    )
  )
)

(define-public (complete-appointment (appointment-id uint) (rating uint))
  (let ((appointment (map-get? appointments { appointment-id: appointment-id })))
    (match appointment
      appt-data
        (let ((provider-id (get provider-id appt-data)) (rating-data (map-get? provider-ratings { provider-id: provider-id })))
          (if (is-eq (get completed appt-data) false)
            (begin
              (map-set appointments
                { appointment-id: appointment-id }
                (merge appt-data { completed: true })
              )
              (match rating-data
                existing-rating
                  (let ((new-total (+ (get total-rating existing-rating) rating)) (new-count (+ (get review-count existing-rating) u1)))
                    (map-set provider-ratings
                      { provider-id: provider-id }
                      { total-rating: new-total, review-count: new-count, average-rating: (/ new-total new-count) }
                    )
                  )
                (map-set provider-ratings
                  { provider-id: provider-id }
                  { total-rating: rating, review-count: u1, average-rating: rating }
                )
              )
              (ok true)
            )
            ERR-INVALID-INPUT
          )
        )
      ERR-NOT-FOUND
    )
  )
)

(define-public (deactivate-provider (provider-id uint))
  (let ((provider (map-get? service-providers { provider-id: provider-id })))
    (match provider
      provider-data
        (if (is-eq (get principal provider-data) tx-sender)
          (begin
            (map-set service-providers
              { provider-id: provider-id }
              (merge provider-data { active: false })
            )
            (ok true)
          )
          ERR-UNAUTHORIZED
        )
      ERR-NOT-FOUND
    )
  )
)

(define-read-only (get-provider (provider-id uint))
  (map-get? service-providers { provider-id: provider-id })
)

(define-read-only (get-service (service-id uint))
  (map-get? services { service-id: service-id })
)

(define-read-only (get-provider-rating (provider-id uint))
  (map-get? provider-ratings { provider-id: provider-id })
)
