;; title: land_title_deed_registry
;; version: 1.0.0
;; summary: Smart contract for Land Title Deed Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)

(define-data-var next-deed-id uint u1)
(define-data-var contract-owner principal tx-sender)

(define-map deeds
  { deed-id: uint }
  {
    owner: principal,
    property-address: (string-ascii 256),
    title-number: (string-ascii 64),
    registration-block: uint,
    is-active: bool
  }
)

(define-map deed-history
  { deed-id: uint, history-index: uint }
  {
    previous-owner: principal,
    transfer-block: uint,
    transfer-reason: (string-ascii 128)
  }
)

(define-map owner-deeds
  { owner: principal, deed-id: uint }
  { exists: bool }
)

(define-public (register-deed (property-address (string-ascii 256)) (title-number (string-ascii 64)))
  (let ((deed-id (var-get next-deed-id)))
    (map-set deeds
      { deed-id: deed-id }
      {
        owner: tx-sender,
        property-address: property-address,
        title-number: title-number,
        registration-block: burn-block-height,
        is-active: true
      }
    )
    (map-set owner-deeds
      { owner: tx-sender, deed-id: deed-id }
      { exists: true }
    )
    (var-set next-deed-id (+ deed-id u1))
    (ok deed-id)
  )
)

(define-public (transfer-deed (deed-id uint) (new-owner principal) (reason (string-ascii 128)))
  (let ((deed (map-get? deeds { deed-id: deed-id })))
    (match deed
      deed-data
      (if (is-eq (get owner deed-data) tx-sender)
        (begin
          (map-set deed-history
            { deed-id: deed-id, history-index: u0 }
            {
              previous-owner: (get owner deed-data),
              transfer-block: burn-block-height,
              transfer-reason: reason
            }
          )
          (map-set deeds
            { deed-id: deed-id }
            (merge deed-data { owner: new-owner })
          )
          (map-delete owner-deeds { owner: (get owner deed-data), deed-id: deed-id })
          (map-set owner-deeds { owner: new-owner, deed-id: deed-id } { exists: true })
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (deactivate-deed (deed-id uint))
  (let ((deed (map-get? deeds { deed-id: deed-id })))
    (match deed
      deed-data
      (if (is-eq (get owner deed-data) tx-sender)
        (begin
          (map-set deeds
            { deed-id: deed-id }
            (merge deed-data { is-active: false })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-deed (deed-id uint))
  (map-get? deeds { deed-id: deed-id })
)

(define-read-only (get-owner-deeds (owner principal))
  (map-get? owner-deeds { owner: owner, deed-id: u0 })
)

(define-read-only (get-deed-history (deed-id uint))
  (map-get? deed-history { deed-id: deed-id, history-index: u0 })
)

(define-public (verify-deed-ownership (deed-id uint) (claimant principal))
  (let ((deed (map-get? deeds { deed-id: deed-id })))
    (match deed
      deed-data
      (if (and (is-eq (get owner deed-data) claimant) (get is-active deed-data))
        (ok true)
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)
