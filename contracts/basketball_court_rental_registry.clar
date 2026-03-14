;; title: basketball_court_rental_registry
;; version: 1.0.0
;; summary: Smart contract for Basketball Court Rental Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-BOOKED u409)
(define-constant ERR-INVALID-TIME u400)
(define-constant ERR-INSUFFICIENT-BALANCE u402)

(define-data-var contract-owner principal tx-sender)
(define-data-var court-counter uint u0)
(define-data-var total-revenue uint u0)

(define-map courts
  { court-id: uint }
  { owner: principal, name: (string-ascii 100), location: (string-ascii 150), hourly-rate: uint, created-at: uint }
)

(define-map court-availability
  { court-id: uint, time-slot: uint }
  { is-available: bool, reserved-by: (optional principal) }
)

(define-map rental-history
  { rental-id: uint }
  { court-id: uint, renter: principal, start-time: uint, end-time: uint, total-cost: uint, status: (string-ascii 20) }
)

(define-map user-balances
  { user: principal }
  { balance: uint }
)

(define-read-only (get-court (court-id uint))
  (map-get? courts { court-id: court-id })
)

(define-read-only (check-court-availability (court-id uint) (time-slot uint))
  (map-get? court-availability { court-id: court-id, time-slot: time-slot })
)

(define-read-only (get-user-balance (user principal))
  (default-to u0 (get balance (map-get? user-balances { user: user })))
)

(define-public (register-court (name (string-ascii 100)) (location (string-ascii 150)) (hourly-rate uint))
  (let ((new-court-id (var-get court-counter)))
    (map-set courts
      { court-id: new-court-id }
      { owner: tx-sender, name: name, location: location, hourly-rate: hourly-rate, created-at: burn-block-height }
    )
    (var-set court-counter (+ new-court-id u1))
    (ok new-court-id)
  )
)

(define-public (deposit-funds (amount uint))
  (let ((current-balance (get-user-balance tx-sender)))
    (map-set user-balances
      { user: tx-sender }
      { balance: (+ current-balance amount) }
    )
    (ok true)
  )
)

(define-public (book-court (court-id uint) (time-slot uint) (duration uint))
  (let ((court-data (map-get? courts { court-id: court-id }))
        (current-user-balance (get-user-balance tx-sender)))
    (match court-data
      court (let ((total-cost (* (get hourly-rate court) duration))
                  (slot-data (map-get? court-availability { court-id: court-id, time-slot: time-slot })))
              (if (>= current-user-balance total-cost)
                (begin
                  (map-set court-availability
                    { court-id: court-id, time-slot: time-slot }
                    { is-available: false, reserved-by: (some tx-sender) }
                  )
                  (map-set user-balances
                    { user: tx-sender }
                    { balance: (- current-user-balance total-cost) }
                  )
                  (var-set total-revenue (+ (var-get total-revenue) total-cost))
                  (ok true)
                )
                (err ERR-INSUFFICIENT-BALANCE)
              )
            )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (cancel-booking (court-id uint) (time-slot uint))
  (let ((slot-data (map-get? court-availability { court-id: court-id, time-slot: time-slot })))
    (match slot-data
      slot (if (is-eq (get reserved-by slot) (some tx-sender))
              (begin
                (map-set court-availability
                  { court-id: court-id, time-slot: time-slot }
                  { is-available: true, reserved-by: none }
                )
                (ok true)
              )
              (err ERR-UNAUTHORIZED)
            )
      (err ERR-NOT-FOUND)
    )
  )
)
