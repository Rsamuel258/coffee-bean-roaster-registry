;; title: coffee_bean_roaster_registry
;; version: 1.0.0
;; summary: Smart contract for Coffee Bean Roaster Registry

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)

(define-map roasters
  { roaster-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    origin-country: (string-ascii 50),
    roast-level: (string-ascii 20),
    created-at: uint,
    certification-status: bool
  }
)

(define-map roaster-by-owner
  { owner: principal }
  { roaster-id: uint }
)

(define-map bean-batches
  { batch-id: uint }
  {
    roaster-id: uint,
    bean-type: (string-ascii 50),
    harvest-year: uint,
    quantity-kg: uint,
    roast-date: uint
  }
)

(define-data-var roaster-counter uint u0)
(define-data-var batch-counter uint u0)

(define-public (register-roaster (name (string-ascii 100)) (origin (string-ascii 50)) (roast-level (string-ascii 20)))
  (let ((roaster-id (+ (var-get roaster-counter) u1)))
    (if (> (len name) u0)
      (begin
        (map-set roasters
          { roaster-id: roaster-id }
          {
            owner: tx-sender,
            name: name,
            origin-country: origin,
            roast-level: roast-level,
            created-at: burn-block-height,
            certification-status: false
          }
        )
        (map-set roaster-by-owner
          { owner: tx-sender }
          { roaster-id: roaster-id }
        )
        (var-set roaster-counter roaster-id)
        (ok roaster-id)
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

(define-public (add-bean-batch (roaster-id uint) (bean-type (string-ascii 50)) (harvest-year uint) (quantity-kg uint))
  (let ((batch-id (+ (var-get batch-counter) u1)))
    (match (map-get? roasters { roaster-id: roaster-id })
      roaster-data
        (if (is-eq (get owner roaster-data) tx-sender)
          (begin
            (map-set bean-batches
              { batch-id: batch-id }
              {
                roaster-id: roaster-id,
                bean-type: bean-type,
                harvest-year: harvest-year,
                quantity-kg: quantity-kg,
                roast-date: burn-block-height
              }
            )
            (var-set batch-counter batch-id)
            (ok batch-id)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (certify-roaster (roaster-id uint))
  (if (is-eq tx-sender CONTRACT-OWNER)
    (match (map-get? roasters { roaster-id: roaster-id })
      roaster-data
        (begin
          (map-set roasters
            { roaster-id: roaster-id }
            (merge roaster-data { certification-status: true })
          )
          (ok true)
        )
      (err ERR-NOT-FOUND)
    )
    (err ERR-UNAUTHORIZED)
  )
)

(define-read-only (get-roaster-info (roaster-id uint))
  (map-get? roasters { roaster-id: roaster-id })
)

(define-read-only (get-roaster-by-owner (owner principal))
  (map-get? roaster-by-owner { owner: owner })
)

(define-read-only (get-batch-info (batch-id uint))
  (map-get? bean-batches { batch-id: batch-id })
)

(define-public (update-roast-level (roaster-id uint) (new-roast-level (string-ascii 20)))
  (match (map-get? roasters { roaster-id: roaster-id })
    roaster-data
      (if (is-eq (get owner roaster-data) tx-sender)
        (begin
          (map-set roasters
            { roaster-id: roaster-id }
            (merge roaster-data { roast-level: new-roast-level })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
    (err ERR-NOT-FOUND)
  )
)
