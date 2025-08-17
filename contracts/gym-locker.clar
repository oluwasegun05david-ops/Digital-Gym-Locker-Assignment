;; gym-locker.clar
;; Digital Gym Locker Assignment System

(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_LOCKER_NOT_FOUND (err u101))
(define-constant ERR_LOCKER_OCCUPIED (err u102))
(define-constant ERR_INSUFFICIENT_PAYMENT (err u103))
(define-constant ERR_INVALID_DURATION (err u104))

;; Locker states
(define-constant LOCKER_AVAILABLE u0)
(define-constant LOCKER_TEMPORARY u1)
(define-constant LOCKER_PERMANENT u2)

;; Rental types
(define-constant RENTAL_TEMPORARY u1)
(define-constant RENTAL_PERMANENT u2)

;; Daily and monthly rates in microSTX
(define-data-var daily-rate uint u50000)  ;; 0.05 STX per day
(define-data-var monthly-rate uint u1000000)  ;; 1 STX per month

;; Data structures
(define-map lockers
  { locker-id: uint }
  {
    status: uint,
    renter: (optional principal),
    rental-type: uint,
    start-block: uint,
    end-block: uint,
    payment: uint
  }
)

(define-map user-rentals
  { user: principal }
  { active-locker: (optional uint) }
)

;; Initialize lockers (1-100)
(define-private (init-locker (locker-id uint))
  (map-set lockers
    { locker-id: locker-id }
    {
      status: LOCKER_AVAILABLE,
      renter: none,
      rental-type: u0,
      start-block: u0,
      end-block: u0,
      payment: u0
    }
  )
)

;; Public functions
(define-public (rent-locker (locker-id uint) (rental-type uint) (duration uint))
  (let (
    (locker (unwrap! (map-get? lockers { locker-id: locker-id }) ERR_LOCKER_NOT_FOUND))
    (current-block burn-block-height)
    (required-payment (calculate-payment rental-type duration))
    (end-block (+ current-block duration))
  )
    (asserts! (is-eq (get status locker) LOCKER_AVAILABLE) ERR_LOCKER_OCCUPIED)
    (asserts! (or (is-eq rental-type RENTAL_TEMPORARY) (is-eq rental-type RENTAL_PERMANENT)) ERR_INVALID_DURATION)
    (asserts! (>= duration u1) ERR_INVALID_DURATION)

    ;; Transfer payment
    (try! (stx-transfer? required-payment tx-sender (as-contract tx-sender)))

    ;; Update locker
    (map-set lockers
      { locker-id: locker-id }
      {
        status: rental-type,
        renter: (some tx-sender),
        rental-type: rental-type,
        start-block: current-block,
        end-block: end-block,
        payment: required-payment
      }
    )

    ;; Update user rentals
    (map-set user-rentals
      { user: tx-sender }
      { active-locker: (some locker-id) }
    )

    (ok locker-id)
  )
)

(define-public (release-locker (locker-id uint))
  (let (
    (locker (unwrap! (map-get? lockers { locker-id: locker-id }) ERR_LOCKER_NOT_FOUND))
    (renter (unwrap! (get renter locker) ERR_UNAUTHORIZED))
  )
    (asserts! (is-eq tx-sender renter) ERR_UNAUTHORIZED)

    ;; Reset locker
    (map-set lockers
      { locker-id: locker-id }
      {
        status: LOCKER_AVAILABLE,
        renter: none,
        rental-type: u0,
        start-block: u0,
        end-block: u0,
        payment: u0
      }
    )

    ;; Clear user rental
    (map-delete user-rentals { user: tx-sender })

    (ok true)
  )
)

(define-public (extend-rental (locker-id uint) (additional-duration uint))
  (let (
    (locker (unwrap! (map-get? lockers { locker-id: locker-id }) ERR_LOCKER_NOT_FOUND))
    (renter (unwrap! (get renter locker) ERR_UNAUTHORIZED))
    (rental-type (get rental-type locker))
    (current-end (get end-block locker))
    (required-payment (calculate-payment rental-type additional-duration))
  )
    (asserts! (is-eq tx-sender renter) ERR_UNAUTHORIZED)
    (asserts! (>= additional-duration u1) ERR_INVALID_DURATION)

    ;; Transfer additional payment
    (try! (stx-transfer? required-payment tx-sender (as-contract tx-sender)))

    ;; Update end block
    (map-set lockers
      { locker-id: locker-id }
      (merge locker {
        end-block: (+ current-end additional-duration),
        payment: (+ (get payment locker) required-payment)
      })
    )

    (ok true)
  )
)

(define-public (set-rates (new-daily-rate uint) (new-monthly-rate uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (var-set daily-rate new-daily-rate)
    (var-set monthly-rate new-monthly-rate)
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-locker-info (locker-id uint))
  (map-get? lockers { locker-id: locker-id })
)

(define-read-only (get-user-rental (user principal))
  (map-get? user-rentals { user: user })
)

(define-read-only (is-locker-expired (locker-id uint))
  (match (map-get? lockers { locker-id: locker-id })
    locker (and
      (not (is-eq (get status locker) LOCKER_AVAILABLE))
      (< (get end-block locker) burn-block-height)
    )
    false
  )
)

(define-read-only (get-available-lockers)
  (filter is-available (list
    u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15 u16 u17 u18 u19 u20
    u21 u22 u23 u24 u25 u26 u27 u28 u29 u30 u31 u32 u33 u34 u35 u36 u37 u38 u39 u40
    u41 u42 u43 u44 u45 u46 u47 u48 u49 u50 u51 u52 u53 u54 u55 u56 u57 u58 u59 u60
    u61 u62 u63 u64 u65 u66 u67 u68 u69 u70 u71 u72 u73 u74 u75 u76 u77 u78 u79 u80
    u81 u82 u83 u84 u85 u86 u87 u88 u89 u90 u91 u92 u93 u94 u95 u96 u97 u98 u99 u100
  ))
)

(define-read-only (calculate-payment (rental-type uint) (duration uint))
  (if (is-eq rental-type RENTAL_TEMPORARY)
    (* duration (var-get daily-rate))
    (* duration (var-get monthly-rate))
  )
)

;; Private functions
(define-private (is-available (locker-id uint))
  (match (map-get? lockers { locker-id: locker-id })
    locker (is-eq (get status locker) LOCKER_AVAILABLE)
    true
  )
)

;; Initialize all lockers on deployment
(map init-locker (list
  u1 u2 u3 u4 u5 u6 u7 u8 u9 u10 u11 u12 u13 u14 u15 u16 u17 u18 u19 u20
  u21 u22 u23 u24 u25 u26 u27 u28 u29 u30 u31 u32 u33 u34 u35 u36 u37 u38 u39 u40
  u41 u42 u43 u44 u45 u46 u47 u48 u49 u50 u51 u52 u53 u54 u55 u56 u57 u58 u59 u60
  u61 u62 u63 u64 u65 u66 u67 u68 u69 u70 u71 u72 u73 u74 u75 u76 u77 u78 u79 u80
  u81 u82 u83 u84 u85 u86 u87 u88 u89 u90 u91 u92 u93 u94 u95 u96 u97 u98 u99 u100
))
