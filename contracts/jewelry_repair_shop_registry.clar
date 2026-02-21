;; title: jewelry_repair_shop_registry
;; version: 1.0.0
;; summary: Smart contract for Jewelry Repair Shop Registry

;; Error codes
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)

;; Data structures
(define-map shops
  { shop-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    address: (string-ascii 150),
    phone: (string-ascii 20),
    created-at: uint,
    rating: uint,
    repair-count: uint,
    active: bool
  }
)

(define-map repair-jobs
  { job-id: uint }
  {
    shop-id: uint,
    customer: principal,
    item-description: (string-ascii 200),
    status: (string-ascii 20),
    created-at: uint,
    estimated-cost: uint,
    completed-at: uint
  }
)

(define-data-var next-shop-id uint u1)
(define-data-var next-job-id uint u1)
(define-data-var total-shops uint u0)

;; Register a new jewelry repair shop
(define-public (register-shop (name (string-ascii 100)) (address (string-ascii 150)) (phone (string-ascii 20)))
  (let
    (
      (shop-id (var-get next-shop-id))
    )
    (map-set shops
      { shop-id: shop-id }
      {
        owner: tx-sender,
        name: name,
        address: address,
        phone: phone,
        created-at: burn-block-height,
        rating: u0,
        repair-count: u0,
        active: true
      }
    )
    (var-set next-shop-id (+ shop-id u1))
    (var-set total-shops (+ (var-get total-shops) u1))
    (ok shop-id)
  )
)

;; Create a repair job
(define-public (create-repair-job (shop-id uint) (item-description (string-ascii 200)) (estimated-cost uint))
  (let
    (
      (shop (map-get? shops { shop-id: shop-id }))
      (job-id (var-get next-job-id))
    )
    (if (is-none shop)
      (err ERR-NOT-FOUND)
      (begin
        (map-set repair-jobs
          { job-id: job-id }
          {
            shop-id: shop-id,
            customer: tx-sender,
            item-description: item-description,
            status: "pending",
            created-at: burn-block-height,
            estimated-cost: estimated-cost,
            completed-at: u0
          }
        )
        (var-set next-job-id (+ job-id u1))
        (ok job-id)
      )
    )
  )
)

;; Update repair job status
(define-public (update-job-status (job-id uint) (new-status (string-ascii 20)))
  (let
    (
      (job (map-get? repair-jobs { job-id: job-id }))
    )
    (if (is-none job)
      (err ERR-NOT-FOUND)
      (let
        (
          (job-data (unwrap-panic job))
          (shop (map-get? shops { shop-id: (get shop-id job-data) }))
        )
        (if (not (is-eq tx-sender (get owner (unwrap-panic shop))))
          (err ERR-UNAUTHORIZED)
          (begin
            (map-set repair-jobs
              { job-id: job-id }
              (merge job-data { status: new-status, completed-at: burn-block-height })
            )
            (ok true)
          )
        )
      )
    )
  )
)

;; Rate a shop
(define-public (rate-shop (shop-id uint) (rating uint))
  (let
    (
      (shop (map-get? shops { shop-id: shop-id }))
    )
    (if (is-none shop)
      (err ERR-NOT-FOUND)
      (if (> rating u5)
        (err ERR-INVALID-INPUT)
        (let
          (
            (shop-data (unwrap-panic shop))
            (current-rating (get rating shop-data))
            (repair-count (get repair-count shop-data))
            (new-rating (/ (+ (* current-rating repair-count) rating) (+ repair-count u1)))
          )
          (map-set shops
            { shop-id: shop-id }
            (merge shop-data { rating: new-rating, repair-count: (+ repair-count u1) })
          )
          (ok new-rating)
        )
      )
    )
  )
)

;; Deactivate a shop
(define-public (deactivate-shop (shop-id uint))
  (let
    (
      (shop (map-get? shops { shop-id: shop-id }))
    )
    (if (is-none shop)
      (err ERR-NOT-FOUND)
      (let
        (
          (shop-data (unwrap-panic shop))
        )
        (if (not (is-eq tx-sender (get owner shop-data)))
          (err ERR-UNAUTHORIZED)
          (begin
            (map-set shops
              { shop-id: shop-id }
              (merge shop-data { active: false })
            )
            (ok true)
          )
        )
      )
    )
  )
)

;; Get shop details (read-only)
(define-read-only (get-shop (shop-id uint))
  (map-get? shops { shop-id: shop-id })
)

;; Get repair job details (read-only)
(define-read-only (get-repair-job (job-id uint))
  (map-get? repair-jobs { job-id: job-id })
)

;; Get total number of registered shops (read-only)
(define-read-only (get-total-shops)
  (ok (var-get total-shops))
)
