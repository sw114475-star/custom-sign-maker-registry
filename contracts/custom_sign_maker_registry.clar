;; title: custom_sign_maker_registry
;; version: 1.0.0
;; summary: Smart contract for Custom Sign Maker Registry

(define-constant contract-owner tx-sender)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)

(define-data-var next-maker-id uint u1)
(define-data-var total-makers uint u0)

(define-map makers
  { maker-id: uint }
  {
    owner: principal,
    business-name: (string-ascii 100),
    specialization: (string-ascii 50),
    rating: uint,
    active: bool,
    created-at: uint,
    updated-at: uint
  }
)

(define-map maker-by-owner
  { owner: principal }
  { maker-id: uint }
)

(define-map maker-reviews
  { maker-id: uint, reviewer: principal }
  { rating: uint, comment: (string-ascii 200) }
)

(define-read-only (get-maker (maker-id uint))
  (ok (map-get? makers { maker-id: maker-id }))
)

(define-read-only (get-maker-by-owner (owner principal))
  (ok (map-get? maker-by-owner { owner: owner }))
)

(define-read-only (get-total-makers)
  (ok (var-get total-makers))
)

(define-public (register-maker (business-name (string-ascii 100)) (specialization (string-ascii 50)))
  (let
    (
      (maker-id (var-get next-maker-id))
      (existing (map-get? maker-by-owner { owner: tx-sender }))
    )
    (if (is-some existing)
      (err ERR-ALREADY-EXISTS)
      (begin
        (map-set makers
          { maker-id: maker-id }
          {
            owner: tx-sender,
            business-name: business-name,
            specialization: specialization,
            rating: u0,
            active: true,
            created-at: burn-block-height,
            updated-at: burn-block-height
          }
        )
        (map-set maker-by-owner
          { owner: tx-sender }
          { maker-id: maker-id }
        )
        (var-set next-maker-id (+ maker-id u1))
        (var-set total-makers (+ (var-get total-makers) u1))
        (ok maker-id)
      )
    )
  )
)

(define-public (update-maker (maker-id uint) (business-name (string-ascii 100)) (specialization (string-ascii 50)))
  (let
    (
      (maker (map-get? makers { maker-id: maker-id }))
    )
    (match maker
      maker-data
      (if (is-eq (get owner maker-data) tx-sender)
        (begin
          (map-set makers
            { maker-id: maker-id }
            (merge maker-data
              {
                business-name: business-name,
                specialization: specialization,
                updated-at: burn-block-height
              }
            )
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (toggle-active (maker-id uint))
  (let
    (
      (maker (map-get? makers { maker-id: maker-id }))
    )
    (match maker
      maker-data
      (if (is-eq (get owner maker-data) tx-sender)
        (begin
          (map-set makers
            { maker-id: maker-id }
            (merge maker-data { active: (not (get active maker-data)) })
          )
          (ok (not (get active maker-data)))
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (submit-review (maker-id uint) (rating uint) (comment (string-ascii 200)))
  (let
    (
      (maker (map-get? makers { maker-id: maker-id }))
    )
    (if (and (> rating u0) (<= rating u5))
      (match maker
        maker-data
        (begin
          (map-set maker-reviews
            { maker-id: maker-id, reviewer: tx-sender }
            { rating: rating, comment: comment }
          )
          (ok true)
        )
        (err ERR-NOT-FOUND)
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

(define-public (get-review (maker-id uint) (reviewer principal))
  (ok (map-get? maker-reviews { maker-id: maker-id, reviewer: reviewer }))
)
