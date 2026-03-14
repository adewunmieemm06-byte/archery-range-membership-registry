;; title: archery_range_membership_registry
;; version: 1.0.0
;; summary: Smart contract for Archery Range Membership Registry

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-TIER u400)
(define-constant ERR-EXPIRED u401)

(define-data-var total-members uint u0)
(define-data-var membership-fee uint u5000000)

(define-map members
  { member-id: principal }
  {
    name: (string-ascii 50),
    tier: (string-ascii 20),
    registration-block: uint,
    expiration-block: uint,
    active: bool,
    annual-visits: uint
  }
)

(define-map tier-prices
  { tier: (string-ascii 20) }
  { price: uint, duration-blocks: uint }
)

(define-map visit-log
  { member-id: principal, visit-id: uint }
  { visit-block: uint, visit-type: (string-ascii 20) }
)

(define-data-var visit-counter uint u0)

(define-public (register-member (name (string-ascii 50)) (tier (string-ascii 20)))
  (let
    (
      (member-exists (map-get? members { member-id: tx-sender }))
      (tier-info (map-get? tier-prices { tier: tier }))
    )
    (asserts! (is-none member-exists) (err ERR-ALREADY-EXISTS))
    (asserts! (is-some tier-info) (err ERR-INVALID-TIER))
    (let
      (
        (tier-data (unwrap! tier-info (err ERR-INVALID-TIER)))
        (expiration (+ burn-block-height (get duration-blocks tier-data)))
      )
      (map-set members
        { member-id: tx-sender }
        {
          name: name,
          tier: tier,
          registration-block: burn-block-height,
          expiration-block: expiration,
          active: true,
          annual-visits: u0
        }
      )
      (var-set total-members (+ (var-get total-members) u1))
      (ok true)
    )
  )
)

(define-public (log-visit (member-id principal) (visit-type (string-ascii 20)))
  (let
    (
      (member (map-get? members { member-id: member-id }))
    )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
    (asserts! (is-some member) (err ERR-NOT-FOUND))
    (let
      (
        (member-data (unwrap! member (err ERR-NOT-FOUND)))
        (visit-id (var-get visit-counter))
      )
      (asserts! (get active member-data) (err ERR-EXPIRED))
      (asserts! (< burn-block-height (get expiration-block member-data)) (err ERR-EXPIRED))
      (map-set visit-log
        { member-id: member-id, visit-id: visit-id }
        { visit-block: burn-block-height, visit-type: visit-type }
      )
      (map-set members
        { member-id: member-id }
        (merge member-data { annual-visits: (+ (get annual-visits member-data) u1) })
      )
      (var-set visit-counter (+ visit-id u1))
      (ok visit-id)
    )
  )
)

(define-public (renew-membership (tier (string-ascii 20)))
  (let
    (
      (member (map-get? members { member-id: tx-sender }))
      (tier-info (map-get? tier-prices { tier: tier }))
    )
    (asserts! (is-some member) (err ERR-NOT-FOUND))
    (asserts! (is-some tier-info) (err ERR-INVALID-TIER))
    (let
      (
        (member-data (unwrap! member (err ERR-NOT-FOUND)))
        (tier-data (unwrap! tier-info (err ERR-INVALID-TIER)))
        (new-expiration (+ burn-block-height (get duration-blocks tier-data)))
      )
      (map-set members
        { member-id: tx-sender }
        (merge member-data
          {
            tier: tier,
            expiration-block: new-expiration,
            active: true,
            annual-visits: u0
          }
        )
      )
      (ok true)
    )
  )
)

(define-public (deactivate-membership)
  (let
    (
      (member (map-get? members { member-id: tx-sender }))
    )
    (asserts! (is-some member) (err ERR-NOT-FOUND))
    (let
      (
        (member-data (unwrap! member (err ERR-NOT-FOUND)))
      )
      (map-set members
        { member-id: tx-sender }
        (merge member-data { active: false })
      )
      (ok true)
    )
  )
)

(define-public (set-tier-price (tier (string-ascii 20)) (price uint) (duration-blocks uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
    (map-set tier-prices
      { tier: tier }
      { price: price, duration-blocks: duration-blocks }
    )
    (ok true)
  )
)

(define-read-only (get-member-info (member-id principal))
  (map-get? members { member-id: member-id })
)

(define-read-only (get-tier-price (tier (string-ascii 20)))
  (map-get? tier-prices { tier: tier })
)

(define-read-only (get-total-members)
  (ok (var-get total-members))
)
