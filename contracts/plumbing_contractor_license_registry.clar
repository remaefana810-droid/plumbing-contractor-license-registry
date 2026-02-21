;; title: plumbing_contractor_license_registry
;; version: 1.0.0
;; summary: Smart contract for Plumbing Contractor License Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-LICENSE u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-EXPIRED u410)

(define-constant CONTRACT-OWNER tx-sender)

(define-map contractors
  { license-id: (string-ascii 20) }
  { owner: principal, name: (string-ascii 100), created-at: uint, expires-at: uint, status: (string-ascii 10) }
)

(define-map contractor-count { count: bool } { total: uint })

(define-data-var admin-address principal tx-sender)

(define-read-only (get-contractor (license-id (string-ascii 20)))
  (map-get? contractors { license-id: license-id })
)

(define-read-only (is-license-valid (license-id (string-ascii 20)))
  (match (map-get? contractors { license-id: license-id })
    contractor-data
      (if (< burn-block-height (get expires-at contractor-data))
        (ok true)
        (err ERR-EXPIRED)
      )
    (err ERR-NOT-FOUND)
  )
)

(define-read-only (get-total-contractors)
  (match (map-get? contractor-count { count: true })
    count-data (ok (get total count-data))
    (ok u0)
  )
)

(define-public (register-license (license-id (string-ascii 20)) (contractor-name (string-ascii 100)) (duration-blocks uint))
  (let
    (
      (existing (map-get? contractors { license-id: license-id }))
    )
    (if (is-some existing)
      (err ERR-ALREADY-EXISTS)
      (begin
        (map-set contractors
          { license-id: license-id }
          {
            owner: tx-sender,
            name: contractor-name,
            created-at: burn-block-height,
            expires-at: (+ burn-block-height duration-blocks),
            status: "active"
          }
        )
        (let
          ((current-count (match (map-get? contractor-count { count: true })
                            count-data (get total count-data)
                            u0)))
          (map-set contractor-count { count: true } { total: (+ current-count u1) })
        )
        (ok true)
      )
    )
  )
)

(define-public (renew-license (license-id (string-ascii 20)) (duration-blocks uint))
  (let
    (
      (contractor (map-get? contractors { license-id: license-id }))
    )
    (match contractor
      contractor-data
        (if (is-eq tx-sender (get owner contractor-data))
          (begin
            (map-set contractors
              { license-id: license-id }
              (merge contractor-data { expires-at: (+ burn-block-height duration-blocks), status: "active" })
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (revoke-license (license-id (string-ascii 20)))
  (if (not (is-eq tx-sender (var-get admin-address)))
    (err ERR-UNAUTHORIZED)
    (let
      (
        (contractor (map-get? contractors { license-id: license-id }))
      )
      (match contractor
        contractor-data
          (begin
            (map-set contractors
              { license-id: license-id }
              (merge contractor-data { status: "revoked" })
            )
            (ok true)
          )
        (err ERR-NOT-FOUND)
      )
    )
  )
)

(define-public (update-admin (new-admin principal))
  (if (not (is-eq tx-sender (var-get admin-address)))
    (err ERR-UNAUTHORIZED)
    (begin
      (var-set admin-address new-admin)
      (ok true)
    )
  )
)
