;; title: fitness_membership_tracking
;; version: 1.0.0
;; summary: Smart contract for Fitness Membership Tracking

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND (err u100))
(define-constant ERR-UNAUTHORIZED (err u101))
(define-constant ERR-INVALID-MEMBERSHIP (err u102))
(define-constant ERR-EXPIRED-MEMBERSHIP (err u103))
(define-constant ERR-INSUFFICIENT-BALANCE (err u104))
(define-constant ERR-ALREADY-EXISTS (err u105))

(define-data-var next-membership-id uint u0)
(define-data-var gym-fee uint u10000)
(define-data-var contract-balance uint u0)

(define-map members
  { member-id: uint }
  {
    member-address: principal,
    membership-type: (string-ascii 20),
    start-block: uint,
    end-block: uint,
    status: (string-ascii 10),
    check-ins: uint,
    created-at: uint
  }
)

(define-map member-addresses
  { address: principal }
  { member-id: uint }
)

(define-map attendance-log
  { member-id: uint, check-in-id: uint }
  {
    check-in-block: uint,
    activity-type: (string-ascii 20)
  }
)

(define-map membership-pricing
  { membership-type: (string-ascii 20) }
  { duration-blocks: uint, price: uint }
)

(define-read-only (get-member (member-id uint))
  (map-get? members { member-id: member-id })
)

(define-read-only (get-member-by-address (address principal))
  (let
    ((member-record (map-get? member-addresses { address: address })))
    (if (is-some member-record)
      (map-get? members { member-id: (get member-id (unwrap-panic member-record)) })
      none
    )
  )
)

(define-read-only (is-membership-active (member-id uint))
  (let
    ((member (map-get? members { member-id: member-id })))
    (if (is-some member)
      (let
        ((m (unwrap-panic member)))
        (and
          (is-eq (get status m) "active")
          (< burn-block-height (get end-block m))
        )
      )
      false
    )
  )
)

(define-read-only (get-membership-pricing (membership-type (string-ascii 20)))
  (map-get? membership-pricing { membership-type: membership-type })
)

(define-public (register-membership (membership-type (string-ascii 20)) (duration-blocks uint))
  (let
    ((new-id (var-get next-membership-id))
    (pricing (unwrap! (get-membership-pricing membership-type) ERR-INVALID-MEMBERSHIP))
    (end-block (+ burn-block-height duration-blocks)))
    
    (asserts! (is-none (map-get? member-addresses { address: tx-sender })) ERR-ALREADY-EXISTS)
    
    (map-set members
      { member-id: new-id }
      {
        member-address: tx-sender,
        membership-type: membership-type,
        start-block: burn-block-height,
        end-block: end-block,
        status: "active",
        check-ins: u0,
        created-at: burn-block-height
      }
    )
    
    (map-set member-addresses
      { address: tx-sender }
      { member-id: new-id }
    )
    
    (var-set next-membership-id (+ new-id u1))
    (var-set contract-balance (+ (var-get contract-balance) (get price pricing)))
    
    (ok new-id)
  )
)

(define-public (check-in (member-id uint) (activity-type (string-ascii 20)))
  (let
    ((member (unwrap! (map-get? members { member-id: member-id }) ERR-NOT-FOUND))
    (check-in-count (get check-ins member)))
    
    (asserts! (is-eq (get member-address member) tx-sender) ERR-UNAUTHORIZED)
    (asserts! (is-membership-active member-id) ERR-EXPIRED-MEMBERSHIP)
    
    (map-set members
      { member-id: member-id }
      (merge member { check-ins: (+ check-in-count u1) })
    )
    
    (map-set attendance-log
      { member-id: member-id, check-in-id: check-in-count }
      {
        check-in-block: burn-block-height,
        activity-type: activity-type
      }
    )
    
    (ok check-in-count)
  )
)

(define-public (renew-membership (member-id uint) (duration-blocks uint))
  (let
    ((member (unwrap! (map-get? members { member-id: member-id }) ERR-NOT-FOUND))
    (new-end-block (+ burn-block-height duration-blocks)))
    
    (asserts! (is-eq (get member-address member) tx-sender) ERR-UNAUTHORIZED)
    
    (map-set members
      { member-id: member-id }
      (merge member { end-block: new-end-block, status: "active" })
    )
    
    (ok true)
  )
)

(define-public (cancel-membership (member-id uint))
  (let
    ((member (unwrap! (map-get? members { member-id: member-id }) ERR-NOT-FOUND)))
    
    (asserts! (is-eq (get member-address member) tx-sender) ERR-UNAUTHORIZED)
    
    (map-set members
      { member-id: member-id }
      (merge member { status: "cancelled" })
    )
    
    (ok true)
  )
)

(define-public (initialize-membership-types)
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    
    (map-set membership-pricing
      { membership-type: "monthly" }
      { duration-blocks: u4320, price: u50000 }
    )
    
    (map-set membership-pricing
      { membership-type: "quarterly" }
      { duration-blocks: u12960, price: u130000 }
    )
    
    (map-set membership-pricing
      { membership-type: "annual" }
      { duration-blocks: u52560, price: u480000 }
    )
    
    (ok true)
  )
)
