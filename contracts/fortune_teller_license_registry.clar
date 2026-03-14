;; title: fortune_teller_license_registry
;; version: 1.0.0
;; summary: Smart contract for Fortune Teller License Registry

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-LICENSE u400)
(define-constant ERR-EXPIRED u410)

(define-data-var next-license-id uint u1)
(define-data-var total-licenses uint u0)

(define-map licenses
  { license-id: uint }
  {
    fortune-teller: principal,
    name: (string-ascii 100),
    specialty: (string-ascii 50),
    issued-at: uint,
    expires-at: uint,
    is-active: bool
  }
)

(define-map fortune-teller-licenses
  { fortune-teller: principal }
  { license-id: uint }
)

(define-map license-renewals
  { license-id: uint }
  { renewed-at: uint, next-expiration: uint }
)

(define-public (issue-license (fortune-teller principal) (name (string-ascii 100)) (specialty (string-ascii 50)) (duration-blocks uint))
  (if (not (is-eq tx-sender CONTRACT-OWNER))
    (err ERR-UNAUTHORIZED)
    (let
      (
        (license-id (var-get next-license-id))
        (issued burn-block-height)
        (expires (+ burn-block-height duration-blocks))
      )
      (map-set licenses
        { license-id: license-id }
        {
          fortune-teller: fortune-teller,
          name: name,
          specialty: specialty,
          issued-at: issued,
          expires-at: expires,
          is-active: true
        }
      )
      (map-set fortune-teller-licenses
        { fortune-teller: fortune-teller }
        { license-id: license-id }
      )
      (var-set next-license-id (+ license-id u1))
      (var-set total-licenses (+ (var-get total-licenses) u1))
      (ok license-id)
    )
  )
)

(define-public (renew-license (license-id uint) (duration-blocks uint))
  (let
    (
      (license (map-get? licenses { license-id: license-id }))
    )
    (if (is-none license)
      (err ERR-NOT-FOUND)
      (let
        (
          (lic (unwrap-panic license))
          (new-expiration (+ burn-block-height duration-blocks))
        )
        (if (not (is-eq tx-sender (get fortune-teller lic)))
          (err ERR-UNAUTHORIZED)
          (begin
            (map-set licenses
              { license-id: license-id }
              (merge lic { expires-at: new-expiration, is-active: true })
            )
            (map-set license-renewals
              { license-id: license-id }
              { renewed-at: burn-block-height, next-expiration: new-expiration }
            )
            (ok true)
          )
        )
      )
    )
  )
)

(define-public (revoke-license (license-id uint))
  (if (not (is-eq tx-sender CONTRACT-OWNER))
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
            (merge (unwrap-panic license) { is-active: false })
          )
          (ok true)
        )
      )
    )
  )
)

(define-read-only (get-license-info (license-id uint))
  (map-get? licenses { license-id: license-id })
)

(define-read-only (get-fortune-teller-license (fortune-teller principal))
  (map-get? fortune-teller-licenses { fortune-teller: fortune-teller })
)

(define-read-only (is-license-active (license-id uint))
  (let
    (
      (license (map-get? licenses { license-id: license-id }))
    )
    (if (is-none license)
      (ok false)
      (let
        (
          (lic (unwrap-panic license))
        )
        (ok (and (get is-active lic) (< burn-block-height (get expires-at lic))))
      )
    )
  )
)
