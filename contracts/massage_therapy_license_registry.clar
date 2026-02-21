;; title: massage_therapy_license_registry
;; version: 1.0.0
;; summary: Smart contract for Massage Therapy License Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-LICENSE u400)
(define-constant ERR-EXPIRED u410)

(define-constant CONTRACT-OWNER tx-sender)
(define-constant LICENSE-VALID-PERIOD u31536000)

(define-map licenses
  { therapist-id: principal }
  {
    name: (string-ascii 100),
    license-number: (string-ascii 50),
    state: (string-ascii 50),
    issue-date: uint,
    expiration-date: uint,
    status: (string-ascii 20)
  }
)

(define-map license-verifications
  { license-number: (string-ascii 50) }
  { therapist-id: principal, verified: bool }
)

(define-data-var total-licenses uint u0)

(define-data-var admin principal CONTRACT-OWNER)

(define-public (register-license (therapist-id principal) (name (string-ascii 100)) (license-number (string-ascii 50)) (state (string-ascii 50)))
  (if (not (is-eq tx-sender (var-get admin)))
    (err ERR-UNAUTHORIZED)
    (if (is-some (map-get? licenses { therapist-id: therapist-id }))
      (err ERR-ALREADY-EXISTS)
      (begin
        (map-set licenses
          { therapist-id: therapist-id }
          {
            name: name,
            license-number: license-number,
            state: state,
            issue-date: burn-block-height,
            expiration-date: (+ burn-block-height LICENSE-VALID-PERIOD),
            status: "active"
          }
        )
        (map-set license-verifications
          { license-number: license-number }
          { therapist-id: therapist-id, verified: true }
        )
        (var-set total-licenses (+ (var-get total-licenses) u1))
        (ok true)
      )
    )
  )
)

(define-public (renew-license (therapist-id principal))
  (let ((current-license (map-get? licenses { therapist-id: therapist-id })))
    (if (is-none current-license)
      (err ERR-NOT-FOUND)
      (if (not (is-eq tx-sender therapist-id))
        (err ERR-UNAUTHORIZED)
        (let ((license (unwrap! current-license (err ERR-NOT-FOUND))))
          (map-set licenses
            { therapist-id: therapist-id }
            (merge license { issue-date: burn-block-height, expiration-date: (+ burn-block-height LICENSE-VALID-PERIOD), status: "active" })
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (suspend-license (therapist-id principal) (reason (string-ascii 200)))
  (if (not (is-eq tx-sender (var-get admin)))
    (err ERR-UNAUTHORIZED)
    (let ((current-license (map-get? licenses { therapist-id: therapist-id })))
      (if (is-none current-license)
        (err ERR-NOT-FOUND)
        (let ((license (unwrap! current-license (err ERR-NOT-FOUND))))
          (map-set licenses
            { therapist-id: therapist-id }
            (merge license { status: "suspended" })
          )
          (ok true)
        )
      )
    )
  )
)

(define-read-only (get-license (therapist-id principal))
  (map-get? licenses { therapist-id: therapist-id })
)

(define-read-only (is-license-active (therapist-id principal))
  (let ((license (map-get? licenses { therapist-id: therapist-id })))
    (if (is-none license)
      false
      (let ((lic (unwrap! license false)))
        (and
          (is-eq (get status lic) "active")
          (< burn-block-height (get expiration-date lic))
        )
      )
    )
  )
)

(define-read-only (verify-license (license-number (string-ascii 50)))
  (map-get? license-verifications { license-number: license-number })
)

(define-read-only (get-total-licenses)
  (var-get total-licenses)
)
