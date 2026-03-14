;; title: craft_pottery_studio_registry
;; version: 1.0.0
;; summary: Smart contract for Craft Pottery Studio Registry

;; Error codes
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INACTIVE u403)

;; Data structures
(define-map studios
  { studio-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    location: (string-ascii 150),
    created-at: uint,
    is-active: bool,
    specialties: (string-ascii 200)
  }
)

(define-map studio-inventory
  { studio-id: uint }
  {
    pottery-items: uint,
    clay-stock: uint,
    last-updated: uint
  }
)

(define-map studio-ratings
  { studio-id: uint }
  {
    total-reviews: uint,
    average-rating: uint,
    last-reviewed: uint
  }
)

;; Contract variables
(define-data-var next-studio-id uint u1)
(define-data-var total-studios uint u0)

;; Register a new pottery studio
(define-public (register-studio (name (string-ascii 100)) (location (string-ascii 150)) (specialties (string-ascii 200)))
  (let
    (
      (studio-id (var-get next-studio-id))
    )
    (if (> (len name) u0)
      (begin
        (map-set studios
          { studio-id: studio-id }
          {
            owner: tx-sender,
            name: name,
            location: location,
            created-at: burn-block-height,
            is-active: true,
            specialties: specialties
          }
        )
        (map-set studio-inventory
          { studio-id: studio-id }
          {
            pottery-items: u0,
            clay-stock: u0,
            last-updated: burn-block-height
          }
        )
        (map-set studio-ratings
          { studio-id: studio-id }
          {
            total-reviews: u0,
            average-rating: u0,
            last-reviewed: u0
          }
        )
        (var-set next-studio-id (+ studio-id u1))
        (var-set total-studios (+ (var-get total-studios) u1))
        (ok studio-id)
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

;; Update studio inventory
(define-public (update-inventory (studio-id uint) (pottery-items uint) (clay-stock uint))
  (let
    (
      (studio (map-get? studios { studio-id: studio-id }))
    )
    (if (is-some studio)
      (if (is-eq tx-sender (get owner (unwrap! studio (err ERR-NOT-FOUND))))
        (begin
          (map-set studio-inventory
            { studio-id: studio-id }
            {
              pottery-items: pottery-items,
              clay-stock: clay-stock,
              last-updated: burn-block-height
            }
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

;; Add a review and rating
(define-public (submit-review (studio-id uint) (rating uint))
  (let
    (
      (studio (map-get? studios { studio-id: studio-id }))
      (current-ratings (map-get? studio-ratings { studio-id: studio-id }))
    )
    (if (and (is-some studio) (is-some current-ratings))
      (if (and (>= rating u1) (<= rating u5))
        (let
          (
            (current (unwrap! current-ratings (err ERR-NOT-FOUND)))
            (new-total (+ (get total-reviews current) u1))
            (new-avg (/ (+ (* (get average-rating current) (get total-reviews current)) rating) new-total))
          )
          (map-set studio-ratings
            { studio-id: studio-id }
            {
              total-reviews: new-total,
              average-rating: new-avg,
              last-reviewed: burn-block-height
            }
          )
          (ok true)
        )
        (err ERR-INVALID-INPUT)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

;; Deactivate a studio
(define-public (deactivate-studio (studio-id uint))
  (let
    (
      (studio (map-get? studios { studio-id: studio-id }))
    )
    (if (is-some studio)
      (if (is-eq tx-sender (get owner (unwrap! studio (err ERR-NOT-FOUND))))
        (begin
          (map-set studios
            { studio-id: studio-id }
            (merge (unwrap! studio (err ERR-NOT-FOUND)) { is-active: false })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

;; Query studio details
(define-read-only (get-studio (studio-id uint))
  (map-get? studios { studio-id: studio-id })
)

;; Query studio inventory
(define-read-only (get-inventory (studio-id uint))
  (map-get? studio-inventory { studio-id: studio-id })
)

;; Query studio ratings
(define-read-only (get-ratings (studio-id uint))
  (map-get? studio-ratings { studio-id: studio-id })
)

;; Get total number of studios
(define-read-only (get-total-studios)
  (ok (var-get total-studios))
)
