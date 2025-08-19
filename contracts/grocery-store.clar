;; Simple Grocery Store Run - Neighbor Shopping Assistance System
;; Core contract for managing shopping lists, payments, and delivery coordination

(define-constant contract-owner tx-sender)
(define-constant err-unauthorized (err u100))
(define-constant err-not-found (err u101))
(define-constant err-invalid-status (err u102))
(define-constant err-insufficient-payment (err u103))

(define-data-var next-request-id uint u1)

(define-map shopping-requests
  { request-id: uint }
  {
    requester: principal,
    shopper: (optional principal),
    items: (string-ascii 500),
    payment-amount: uint,
    delivery-address: (string-ascii 100),
    delivery-time: uint,
    status: (string-ascii 20),
    created-at: uint
  })

(define-map shopper-profiles
  { shopper: principal }
  {
    active: bool,
    completed-requests: uint,
    rating: uint
  })

(define-public (create-shopping-request
  (items (string-ascii 500))
  (payment-amount uint)
  (delivery-address (string-ascii 100))
  (delivery-time uint))
  (let ((request-id (var-get next-request-id)))
    (map-set shopping-requests
      { request-id: request-id }
      {
        requester: tx-sender,
        shopper: none,
        items: items,
        payment-amount: payment-amount,
        delivery-address: delivery-address,
        delivery-time: delivery-time,
        status: "open",
        created-at: stacks-block-height
      })
    (var-set next-request-id (+ request-id u1))
    (ok request-id)))

(define-public (accept-request (request-id uint))
  (match (map-get? shopping-requests { request-id: request-id })
    request-data
    (if (is-eq (get status request-data) "open")
      (begin
        (map-set shopping-requests
          { request-id: request-id }
          (merge request-data { shopper: (some tx-sender), status: "accepted" }))
        (ok true))
      err-invalid-status)
    err-not-found))

(define-public (complete-request (request-id uint))
  (match (map-get? shopping-requests { request-id: request-id })
    request-data
    (if (and
          (is-eq (some tx-sender) (get shopper request-data))
          (is-eq (get status request-data) "accepted"))
      (begin
        (map-set shopping-requests
          { request-id: request-id }
          (merge request-data { status: "completed" }))
        (update-shopper-stats tx-sender)
        (ok true))
      err-unauthorized)
    err-not-found))

(define-public (register-shopper)
  (begin
    (map-set shopper-profiles
      { shopper: tx-sender }
      { active: true, completed-requests: u0, rating: u5 })
    (ok true)))

(define-private (update-shopper-stats (shopper principal))
  (match (map-get? shopper-profiles { shopper: shopper })
    profile
    (map-set shopper-profiles
      { shopper: shopper }
      (merge profile { completed-requests: (+ (get completed-requests profile) u1) }))
    false))

(define-read-only (get-request (request-id uint))
  (map-get? shopping-requests { request-id: request-id }))

(define-read-only (get-shopper-profile (shopper principal))
  (map-get? shopper-profiles { shopper: shopper }))

(define-read-only (get-next-request-id)
  (var-get next-request-id))
