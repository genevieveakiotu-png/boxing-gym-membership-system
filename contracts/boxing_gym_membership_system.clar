;; title: boxing_gym_membership_system
;; version: 1.0.0
;; summary: Smart contract for Boxing Gym Membership System

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-EXPIRED u410)
(define-constant ERR-INVALID-AMOUNT u400)
(define-constant ERR-ALREADY-EXISTS u409)

(define-constant CONTRACT-OWNER tx-sender)
(define-constant MEMBERSHIP-DURATION u30)

(define-data-var total-members uint u0)
(define-data-var gym-balance uint u0)

(define-map members
  { member-id: principal }
  { name: (string-ascii 100), join-height: uint, expiry-height: uint, status: (string-ascii 10), balance: uint }
)

(define-map membership-packages
  { package-id: uint }
  { name: (string-ascii 50), price: uint, duration-days: uint }
)

(define-map checkins
  { checkin-id: uint }
  { member: principal, checkin-height: uint }
)

(define-data-var checkin-counter uint u0)

(define-public (register-member (member-principal principal) (member-name (string-ascii 100)) (package-id uint))
  (let (
    (existing (map-get? members { member-id: member-principal }))
    (package (map-get? membership-packages { package-id: package-id }))
  )
    (if (is-some existing)
      (err ERR-ALREADY-EXISTS)
      (if (is-none package)
        (err ERR-NOT-FOUND)
        (let (
          (pkg (unwrap-panic package))
          (price (get price pkg))
          (duration (get duration-days pkg))
          (expiry (+ burn-block-height (* duration u144)))
        )
          (map-set members
            { member-id: member-principal }
            { name: member-name, join-height: burn-block-height, expiry-height: expiry, status: "active", balance: u0 }
          )
          (var-set total-members (+ (var-get total-members) u1))
          (ok (+ (var-get total-members)))
        )
      )
    )
  )
)

(define-public (add-membership-package (package-id uint) (name (string-ascii 50)) (price uint) (duration-days uint))
  (if (not (is-eq tx-sender CONTRACT-OWNER))
    (err ERR-UNAUTHORIZED)
    (begin
      (map-set membership-packages
        { package-id: package-id }
        { name: name, price: price, duration-days: duration-days }
      )
      (ok true)
    )
  )
)

(define-public (checkin-member (member-principal principal))
  (let (
    (member (map-get? members { member-id: member-principal }))
  )
    (if (is-none member)
      (err ERR-NOT-FOUND)
      (let (
        (mbr (unwrap-panic member))
        (expiry (get expiry-height mbr))
      )
        (if (< burn-block-height expiry)
          (let (
            (new-checkin-id (+ (var-get checkin-counter) u1))
          )
            (map-set checkins
              { checkin-id: new-checkin-id }
              { member: member-principal, checkin-height: burn-block-height }
            )
            (var-set checkin-counter new-checkin-id)
            (ok new-checkin-id)
          )
          (err ERR-EXPIRED)
        )
      )
    )
  )
)

(define-public (renew-membership (member-principal principal) (package-id uint))
  (let (
    (member (map-get? members { member-id: member-principal }))
    (package (map-get? membership-packages { package-id: package-id }))
  )
    (if (or (is-none member) (is-none package))
      (err ERR-NOT-FOUND)
      (let (
        (pkg (unwrap-panic package))
        (duration (get duration-days pkg))
        (new-expiry (+ burn-block-height (* duration u144)))
      )
        (map-set members
          { member-id: member-principal }
          { name: (get name (unwrap-panic member)), join-height: (get join-height (unwrap-panic member)), expiry-height: new-expiry, status: "active", balance: (get balance (unwrap-panic member)) }
        )
        (ok true)
      )
    )
  )
)

(define-read-only (get-member-info (member-principal principal))
  (map-get? members { member-id: member-principal })
)

(define-read-only (is-membership-active (member-principal principal))
  (let (
    (member (map-get? members { member-id: member-principal }))
  )
    (if (is-none member)
      (ok false)
      (ok (< burn-block-height (get expiry-height (unwrap-panic member))))
    )
  )
)

(define-read-only (get-package-info (package-id uint))
  (map-get? membership-packages { package-id: package-id })
)
