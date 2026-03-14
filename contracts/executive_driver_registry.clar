;; title: executive_driver_registry
;; version: 1.0.0
;; summary: Smart contract for Executive Driver Registry

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-LICENSE u422)
(define-constant ERR-EXPIRED u423)

(define-data-var total-drivers uint u0)
(define-data-var registry-active bool true)

(define-map drivers
  { driver-id: uint }
  {
    name: (string-ascii 100),
    license-number: (string-ascii 50),
    license-expiry: uint,
    phone: (string-ascii 20),
    status: (string-ascii 10),
    registered-at: uint,
    executive-id: principal
  }
)

(define-map driver-by-license
  { license-number: (string-ascii 50) }
  { driver-id: uint }
)

(define-map executive-drivers
  { executive: principal }
  { driver-ids: (list 100 uint) }
)

(define-read-only (get-driver (driver-id uint))
  (map-get? drivers { driver-id: driver-id })
)

(define-read-only (get-driver-id-by-license (license-number (string-ascii 50)))
  (map-get? driver-by-license { license-number: license-number })
)

(define-read-only (get-executive-drivers (executive principal))
  (map-get? executive-drivers { executive: executive })
)

(define-public (register-driver
  (name (string-ascii 100))
  (license-number (string-ascii 50))
  (license-expiry uint)
  (phone (string-ascii 20))
)
  (let
    (
      (driver-id (+ (var-get total-drivers) u1))
      (existing-driver (map-get? driver-by-license { license-number: license-number }))
    )
    (asserts! (var-get registry-active) (err ERR-UNAUTHORIZED))
    (asserts! (is-none existing-driver) (err ERR-ALREADY-EXISTS))
    (asserts! (> license-expiry burn-block-height) (err ERR-EXPIRED))
    (map-set drivers
      { driver-id: driver-id }
      {
        name: name,
        license-number: license-number,
        license-expiry: license-expiry,
        phone: phone,
        status: "active",
        registered-at: burn-block-height,
        executive-id: tx-sender
      }
    )
    (map-set driver-by-license
      { license-number: license-number }
      { driver-id: driver-id }
    )
    (var-set total-drivers driver-id)
    (ok driver-id)
  )
)

(define-public (update-driver-status
  (driver-id uint)
  (new-status (string-ascii 10))
)
  (let
    (
      (driver (map-get? drivers { driver-id: driver-id }))
    )
    (asserts! (var-get registry-active) (err ERR-UNAUTHORIZED))
    (asserts! (is-some driver) (err ERR-NOT-FOUND))
    (asserts! (is-eq (get executive-id (unwrap! driver (err ERR-NOT-FOUND))) tx-sender) (err ERR-UNAUTHORIZED))
    (map-set drivers
      { driver-id: driver-id }
      (merge (unwrap! driver (err ERR-NOT-FOUND)) { status: new-status })
    )
    (ok true)
  )
)

(define-public (renew-license
  (driver-id uint)
  (new-expiry uint)
)
  (let
    (
      (driver (map-get? drivers { driver-id: driver-id }))
    )
    (asserts! (var-get registry-active) (err ERR-UNAUTHORIZED))
    (asserts! (is-some driver) (err ERR-NOT-FOUND))
    (asserts! (is-eq (get executive-id (unwrap! driver (err ERR-NOT-FOUND))) tx-sender) (err ERR-UNAUTHORIZED))
    (asserts! (> new-expiry burn-block-height) (err ERR-EXPIRED))
    (map-set drivers
      { driver-id: driver-id }
      (merge (unwrap! driver (err ERR-NOT-FOUND)) { license-expiry: new-expiry })
    )
    (ok true)
  )
)

(define-public (deactivate-registry)
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
    (var-set registry-active false)
    (ok true)
  )
)

(define-public (reactivate-registry)
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
    (var-set registry-active true)
    (ok true)
  )
)
