;; title: septic_tank_service_registry
;; version: 1.0.0
;; summary: Smart contract for Septic Tank Service Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)

(define-map service-providers
  { provider-id: uint }
  {
    name: (string-ascii 100),
    owner: principal,
    phone: (string-ascii 20),
    service-area: (string-ascii 50),
    license-number: (string-ascii 30),
    rating: uint,
    active: bool,
    created-at: uint
  }
)

(define-map service-requests
  { request-id: uint }
  {
    customer: principal,
    provider-id: uint,
    status: (string-ascii 20),
    tank-location: (string-ascii 100),
    requested-at: uint,
    completed-at: uint
  }
)

(define-map customer-history
  { customer: principal }
  { request-count: uint, last-service: uint }
)

(define-data-var next-provider-id uint u1)
(define-data-var next-request-id uint u1)

(define-public (register-service-provider (name (string-ascii 100)) (phone (string-ascii 20)) (service-area (string-ascii 50)) (license (string-ascii 30)))
  (let ((provider-id (var-get next-provider-id)))
    (if (is-eq name "")
      (err ERR-INVALID-INPUT)
      (begin
        (map-set service-providers
          { provider-id: provider-id }
          {
            name: name,
            owner: tx-sender,
            phone: phone,
            service-area: service-area,
            license-number: license,
            rating: u0,
            active: true,
            created-at: burn-block-height
          }
        )
        (var-set next-provider-id (+ provider-id u1))
        (ok provider-id)
      )
    )
  )
)

(define-public (request-service (provider-id uint) (tank-location (string-ascii 100)))
  (let ((request-id (var-get next-request-id)))
    (match (map-get? service-providers { provider-id: provider-id })
      provider (begin
        (map-set service-requests
          { request-id: request-id }
          {
            customer: tx-sender,
            provider-id: provider-id,
            status: "pending",
            tank-location: tank-location,
            requested-at: burn-block-height,
            completed-at: u0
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
  (match (map-get? service-requests { request-id: request-id })
    request (if (is-eq (get provider-id request) (get provider-id request))
      (let ((provider-id (get provider-id request)))
        (map-set service-requests
          { request-id: request-id }
          (merge request { status: "completed", completed-at: burn-block-height })
        )
        (match (map-get? service-providers { provider-id: provider-id })
          provider (begin
            (map-set service-providers
              { provider-id: provider-id }
              (merge provider { rating: rating })
            )
            (ok true)
          )
          (err ERR-NOT-FOUND)
        )
      )
      (err ERR-UNAUTHORIZED)
    )
    (err ERR-NOT-FOUND)
  )
)

(define-public (deactivate-provider (provider-id uint))
  (match (map-get? service-providers { provider-id: provider-id })
    provider (if (is-eq (get owner provider) tx-sender)
      (begin
        (map-set service-providers
          { provider-id: provider-id }
          (merge provider { active: false })
        )
        (ok true)
      )
      (err ERR-UNAUTHORIZED)
    )
    (err ERR-NOT-FOUND)
  )
)

(define-read-only (get-provider (provider-id uint))
  (map-get? service-providers { provider-id: provider-id })
)

(define-read-only (get-request (request-id uint))
  (map-get? service-requests { request-id: request-id })
)

(define-read-only (get-provider-rating (provider-id uint))
  (match (map-get? service-providers { provider-id: provider-id })
    provider (ok (get rating provider))
    (err ERR-NOT-FOUND)
  )
)
