;; title: aquaculture_license_registry
;; version: 1.0.0
;; summary: Smart contract for Aquaculture License Registry

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-LICENSE u400)
(define-constant ERR-EXPIRED u410)
(define-constant ERR-ALREADY-EXISTS u409)

(define-data-var license-counter uint u0)

(define-map licenses
  { license-id: uint }
  {
    owner: principal,
    farm-name: (string-ascii 100),
    location: (string-ascii 100),
    license-type: (string-ascii 50),
    species: (string-ascii 50),
    expiration-height: uint,
    created-at: uint,
    status: (string-ascii 20)
  }
)

(define-map owner-licenses
  { owner: principal, license-id: uint }
  { exists: bool }
)

(define-map farm-records
  { farm-name: (string-ascii 100) }
  { license-id: uint, owner: principal }
)

(define-private (is-owner (license-id uint))
  (is-eq tx-sender CONTRACT-OWNER)
)

(define-private (license-exists? (license-id uint))
  (is-some (map-get? licenses { license-id: license-id }))
)

(define-public (register-license
  (farm-name (string-ascii 100))
  (location (string-ascii 100))
  (license-type (string-ascii 50))
  (species (string-ascii 50))
  (expiration-height uint)
)
  (let
    (
      (new-id (+ (var-get license-counter) u1))
    )
    (if (is-some (map-get? farm-records { farm-name: farm-name }))
      (err ERR-ALREADY-EXISTS)
      (begin
        (map-set licenses
          { license-id: new-id }
          {
            owner: tx-sender,
            farm-name: farm-name,
            location: location,
            license-type: license-type,
            species: species,
            expiration-height: expiration-height,
            created-at: burn-block-height,
            status: "active"
          }
        )
        (map-set owner-licenses
          { owner: tx-sender, license-id: new-id }
          { exists: true }
        )
        (map-set farm-records
          { farm-name: farm-name }
          { license-id: new-id, owner: tx-sender }
        )
        (var-set license-counter new-id)
        (ok new-id)
      )
    )
  )
)

(define-public (renew-license (license-id uint) (new-expiration uint))
  (let
    (
      (license (map-get? licenses { license-id: license-id }))
    )
    (if (is-none license)
      (err ERR-NOT-FOUND)
      (let
        (
          (lic (unwrap-panic license))
        )
        (if (not (is-eq tx-sender (get owner lic)))
          (err ERR-UNAUTHORIZED)
          (begin
            (map-set licenses
              { license-id: license-id }
              (merge lic { expiration-height: new-expiration, status: "active" })
            )
            (ok true)
          )
        )
      )
    )
  )
)

(define-public (revoke-license (license-id uint))
  (if (not (is-owner license-id))
    (err ERR-UNAUTHORIZED)
    (let
      (
        (license (map-get? licenses { license-id: license-id }))
      )
      (if (is-none license)
        (err ERR-NOT-FOUND)
        (begin
          (map-set licenses
            { license-id: license-id }
            (merge (unwrap-panic license) { status: "revoked" })
          )
          (ok true)
        )
      )
    )
  )
)

(define-read-only (get-license (license-id uint))
  (map-get? licenses { license-id: license-id })
)

(define-read-only (get-farm-license (farm-name (string-ascii 100)))
  (map-get? farm-records { farm-name: farm-name })
)

(define-read-only (is-license-active (license-id uint))
  (let
    (
      (license (map-get? licenses { license-id: license-id }))
    )
    (if (is-none license)
      (err ERR-NOT-FOUND)
      (let
        (
          (lic (unwrap-panic license))
        )
        (ok (and
          (is-eq (get status lic) "active")
          (>= (get expiration-height lic) burn-block-height)
        ))
      )
    )
  )
)
