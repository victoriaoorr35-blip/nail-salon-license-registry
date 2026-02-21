;; title: nail_salon_license_registry
;; version: 1.0.0
;; summary: Smart contract for Nail Salon License Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-LICENSE u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-EXPIRED u410)

(define-constant LICENSE-DURATION u31536000)

(define-data-var license-counter uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map salons
  { salon-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    address: (string-ascii 150),
    license-number: (string-ascii 20),
    issued-at: uint,
    expires-at: uint,
    active: bool
  }
)

(define-map salon-owners
  { owner: principal }
  { salon-ids: (list 10 uint) }
)

(define-map license-lookup
  { license-number: (string-ascii 20) }
  { salon-id: uint }
)

(define-read-only (get-license (salon-id uint))
  (map-get? salons { salon-id: salon-id })
)

(define-read-only (is-license-valid (salon-id uint))
  (let
    (
      (salon (map-get? salons { salon-id: salon-id }))
    )
    (if (is-none salon)
      (ok false)
      (ok (and
        (get active (unwrap! salon (err ERR-NOT-FOUND)))
        (< burn-block-height (get expires-at (unwrap! salon (err ERR-NOT-FOUND))))
      ))
    )
  )
)

(define-read-only (lookup-by-license-number (license-number (string-ascii 20)))
  (map-get? license-lookup { license-number: license-number })
)

(define-public (register-salon (name (string-ascii 100)) (address (string-ascii 150)) (license-number (string-ascii 20)))
  (let
    (
      (existing-lookup (map-get? license-lookup { license-number: license-number }))
      (new-salon-id (+ (var-get license-counter) u1))
      (expiration (+ burn-block-height LICENSE-DURATION))
    )
    (if (is-some existing-lookup)
      (err ERR-ALREADY-EXISTS)
      (begin
        (map-set salons
          { salon-id: new-salon-id }
          {
            owner: tx-sender,
            name: name,
            address: address,
            license-number: license-number,
            issued-at: burn-block-height,
            expires-at: expiration,
            active: true
          }
        )
        (map-set license-lookup
          { license-number: license-number }
          { salon-id: new-salon-id }
        )
        (var-set license-counter new-salon-id)
        (ok new-salon-id)
      )
    )
  )
)

(define-public (renew-license (salon-id uint))
  (let
    (
      (salon (map-get? salons { salon-id: salon-id }))
    )
    (if (is-none salon)
      (err ERR-NOT-FOUND)
      (if (not (is-eq (get owner (unwrap! salon (err ERR-NOT-FOUND))) tx-sender))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set salons
            { salon-id: salon-id }
            (merge (unwrap! salon (err ERR-NOT-FOUND)) { expires-at: (+ burn-block-height LICENSE-DURATION), active: true })
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (deactivate-salon (salon-id uint))
  (let
    (
      (salon (map-get? salons { salon-id: salon-id }))
    )
    (if (is-none salon)
      (err ERR-NOT-FOUND)
      (if (not (is-eq (get owner (unwrap! salon (err ERR-NOT-FOUND))) tx-sender))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set salons
            { salon-id: salon-id }
            (merge (unwrap! salon (err ERR-NOT-FOUND)) { active: false })
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (update-salon-info (salon-id uint) (new-address (string-ascii 150)))
  (let
    (
      (salon (map-get? salons { salon-id: salon-id }))
    )
    (if (is-none salon)
      (err ERR-NOT-FOUND)
      (if (not (is-eq (get owner (unwrap! salon (err ERR-NOT-FOUND))) tx-sender))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set salons
            { salon-id: salon-id }
            (merge (unwrap! salon (err ERR-NOT-FOUND)) { address: new-address })
          )
          (ok true)
        )
      )
    )
  )
)
