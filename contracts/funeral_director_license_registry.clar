;; title: funeral_director_license_registry
;; version: 1.0.0
;; summary: Smart contract for Funeral Director License Registry

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-LICENSE u422)
(define-constant ERR-EXPIRED u423)

(define-data-var total-licenses uint u0)

(define-map licenses
  { license-id: uint }
  {
    director-name: (string-ascii 100),
    business-name: (string-ascii 100),
    license-number: (string-ascii 50),
    owner-address: principal,
    issued-at: uint,
    expires-at: uint,
    status: (string-ascii 20),
    jurisdiction: (string-ascii 50)
  }
)

(define-map director-by-address
  { owner-address: principal }
  { license-id: uint }
)

(define-map license-verification
  { license-number: (string-ascii 50) }
  { license-id: uint }
)

(define-public (register-license
  (director-name (string-ascii 100))
  (business-name (string-ascii 100))
  (license-number (string-ascii 50))
  (jurisdiction (string-ascii 50))
  (expiration-blocks uint)
)
  (let
    (
      (license-id (+ (var-get total-licenses) u1))
      (expires-at (+ burn-block-height expiration-blocks))
    )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
    (asserts! (is-none (map-get? license-verification { license-number: license-number })) (err ERR-ALREADY-EXISTS))
    (map-set licenses
      { license-id: license-id }
      {
        director-name: director-name,
        business-name: business-name,
        license-number: license-number,
        owner-address: tx-sender,
        issued-at: burn-block-height,
        expires-at: expires-at,
        status: "active",
        jurisdiction: jurisdiction
      }
    )
    (map-set director-by-address
      { owner-address: tx-sender }
      { license-id: license-id }
    )
    (map-set license-verification
      { license-number: license-number }
      { license-id: license-id }
    )
    (var-set total-licenses license-id)
    (ok license-id)
  )
)

(define-public (renew-license (license-id uint) (additional-blocks uint))
  (match (map-get? licenses { license-id: license-id })
    current-license
      (begin
        (asserts! (is-eq tx-sender (get owner-address current-license)) (err ERR-UNAUTHORIZED))
        (map-set licenses
          { license-id: license-id }
          (merge current-license { expires-at: (+ (get expires-at current-license) additional-blocks) })
        )
        (ok license-id)
      )
    (err ERR-NOT-FOUND)
  )
)

(define-public (revoke-license (license-id uint))
  (match (map-get? licenses { license-id: license-id })
    current-license
      (begin
        (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
        (map-set licenses
          { license-id: license-id }
          (merge current-license { status: "revoked" })
        )
        (ok license-id)
      )
    (err ERR-NOT-FOUND)
  )
)

(define-read-only (get-license-info (license-id uint))
  (map-get? licenses { license-id: license-id })
)

(define-read-only (is-license-valid (license-number (string-ascii 50)))
  (let ((license-lookup (map-get? license-verification { license-number: license-number })))
    (match license-lookup
      looked-up-license-id-tuple
        (let ((license (map-get? licenses { license-id: (get license-id looked-up-license-id-tuple) })))
          (match license
            lic
              (and
                (is-eq (get status lic) "active")
                (< burn-block-height (get expires-at lic))
              )
            false
          )
        )
      false
    )
  )
)

(define-read-only (get-director-license (director-address principal))
  (let ((license-id-lookup (map-get? director-by-address { owner-address: director-address })))
    (match license-id-lookup
      looked-up-license-id-tuple
        (map-get? licenses { license-id: (get license-id looked-up-license-id-tuple) })
      none
    )
  )
)
