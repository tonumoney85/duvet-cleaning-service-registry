;; title: duvet_cleaning_service_registry
;; version: 1.0.0
;; summary: Smart contract for Duvet Cleaning Service Registry

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-PRICE u400)

(define-map service-providers
  { provider-id: principal }
  {
    name: (string-ascii 100),
    service-type: (string-ascii 50),
    price-per-item: uint,
    rating: uint,
    total-jobs: uint,
    is-active: bool,
    registered-at: uint
  }
)

(define-map service-requests
  { request-id: uint }
  {
    customer: principal,
    provider: principal,
    status: (string-ascii 20),
    requested-at: uint,
    completion-date: uint,
    price: uint
  }
)

(define-data-var next-request-id uint u1)
(define-data-var total-providers uint u0)

(define-public (register-provider (name (string-ascii 100)) (service-type (string-ascii 50)) (price uint))
  (begin
    (asserts! (> price u0) (err ERR-INVALID-PRICE))
    (asserts! (is-none (map-get? service-providers { provider-id: tx-sender })) (err ERR-ALREADY-EXISTS))
    (map-set service-providers
      { provider-id: tx-sender }
      {
        name: name,
        service-type: service-type,
        price-per-item: price,
        rating: u0,
        total-jobs: u0,
        is-active: true,
        registered-at: burn-block-height
      }
    )
    (var-set total-providers (+ (var-get total-providers) u1))
    (ok true)
  )
)

(define-public (deactivate-provider)
  (let ((provider (map-get? service-providers { provider-id: tx-sender })))
    (match provider
      provider-data
      (begin
        (map-set service-providers
          { provider-id: tx-sender }
          (merge provider-data { is-active: false })
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (request-cleaning (provider principal) (num-items uint))
  (let ((provider-info (map-get? service-providers { provider-id: provider })))
    (match provider-info
      p-data
      (let ((request-id (var-get next-request-id)))
        (asserts! (get is-active p-data) (err ERR-UNAUTHORIZED))
        (map-set service-requests
          { request-id: request-id }
          {
            customer: tx-sender,
            provider: provider,
            status: "pending",
            requested-at: burn-block-height,
            completion-date: u0,
            price: (* num-items (get price-per-item p-data))
          }
        )
        (var-set next-request-id (+ request-id u1))
        (ok request-id)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (complete-service (request-id uint) (rating uint))
  (let ((request (map-get? service-requests { request-id: request-id })))
    (match request
      req-data
      (begin
        (asserts! (is-eq (get provider req-data) tx-sender) (err ERR-UNAUTHORIZED))
        (map-set service-requests
          { request-id: request-id }
          (merge req-data {
            status: "completed",
            completion-date: burn-block-height
          })
        )
        (let ((provider-info (map-get? service-providers { provider-id: tx-sender })))
          (match provider-info
            p-data
            (map-set service-providers
              { provider-id: tx-sender }
              (merge p-data {
                total-jobs: (+ (get total-jobs p-data) u1),
                rating: rating
              })
            )
            false
          )
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-provider-info (provider principal))
  (map-get? service-providers { provider-id: provider })
)

(define-read-only (get-request-details (request-id uint))
  (map-get? service-requests { request-id: request-id })
)

(define-read-only (get-total-providers)
  (ok (var-get total-providers))
)
