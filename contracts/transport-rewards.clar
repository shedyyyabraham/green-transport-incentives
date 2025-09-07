
;; title: transport-rewards
;; version: 1.0.0
;; summary: Green Transportation Incentives Platform
;; description: Smart contract for electric vehicle rebates, public transit credits, and carpooling coordination

;; constants
(define-constant ERR_NOT_OWNER (err u100))
(define-constant ERR_INSUFFICIENT_BALANCE (err u101))
(define-constant ERR_INVALID_AMOUNT (err u102))
(define-constant ERR_USER_NOT_FOUND (err u103))
(define-constant ERR_INVALID_TRANSPORT_TYPE (err u104))
(define-constant ERR_OWNER_NOT_SET (err u105))
(define-constant MIN_REWARD_AMOUNT u10)
(define-constant MAX_REWARD_AMOUNT u1000)

;; data vars
(define-data-var contract-owner (optional principal) none)
(define-data-var total-rewards-distributed uint u0)
(define-data-var contract-balance uint u0)
(define-data-var ev-rebate-rate uint u100)  ;; 100 credits per EV purchase
(define-data-var transit-credit-rate uint u5)  ;; 5 credits per transit use
(define-data-var carpool-reward-rate uint u10)  ;; 10 credits per carpool session

;; data maps
(define-map user-balances principal uint)
(define-map ev-registrations principal {vehicle-id: (string-ascii 20), purchase-date: uint, rebate-claimed: bool})
(define-map transit-usage principal {total-rides: uint, last-claim-date: uint})
(define-map carpool-sessions principal {total-sessions: uint, last-session-date: uint})
(define-map transport-activity principal {ev-purchases: uint, transit-uses: uint, carpool-participations: uint, total-earned: uint})

;; public functions
(define-public (register-ev-purchase (vehicle-id (string-ascii 20)))
  (let ((user tx-sender)
        (current-time stacks-block-height)
        (existing-registration (map-get? ev-registrations user)))
    (if (is-some existing-registration)
        ERR_USER_NOT_FOUND
        (begin
          (map-set ev-registrations user {
            vehicle-id: vehicle-id,
            purchase-date: current-time,
            rebate-claimed: false
          })
          (ok "EV registration successful")))))

(define-public (claim-ev-rebate)
  (let ((user tx-sender)
        (registration (map-get? ev-registrations user))
        (rebate-amount (var-get ev-rebate-rate)))
    (match registration
      ev-data
      (if (get rebate-claimed ev-data)
          ERR_USER_NOT_FOUND
          (begin
            (map-set ev-registrations user {
              vehicle-id: (get vehicle-id ev-data),
              purchase-date: (get purchase-date ev-data),
              rebate-claimed: true
            })
            (unwrap! (add-user-balance user rebate-amount) ERR_INSUFFICIENT_BALANCE)
            (update-activity-stats user u1 u0 u0 rebate-amount)
            (var-set total-rewards-distributed (+ (var-get total-rewards-distributed) rebate-amount))
            (ok rebate-amount)))
      ERR_USER_NOT_FOUND)))

(define-public (record-transit-use)
  (let ((user tx-sender)
        (current-time stacks-block-height)
        (reward-amount (var-get transit-credit-rate))
        (existing-usage (default-to {total-rides: u0, last-claim-date: u0} (map-get? transit-usage user))))
    (begin
      (map-set transit-usage user {
        total-rides: (+ (get total-rides existing-usage) u1),
        last-claim-date: current-time
      })
      (unwrap! (add-user-balance user reward-amount) ERR_INSUFFICIENT_BALANCE)
      (update-activity-stats user u0 u1 u0 reward-amount)
      (var-set total-rewards-distributed (+ (var-get total-rewards-distributed) reward-amount))
      (ok reward-amount))))

(define-public (record-carpool-session)
  (let ((user tx-sender)
        (current-time stacks-block-height)
        (reward-amount (var-get carpool-reward-rate))
        (existing-sessions (default-to {total-sessions: u0, last-session-date: u0} (map-get? carpool-sessions user))))
    (begin
      (map-set carpool-sessions user {
        total-sessions: (+ (get total-sessions existing-sessions) u1),
        last-session-date: current-time
      })
      (unwrap! (add-user-balance user reward-amount) ERR_INSUFFICIENT_BALANCE)
      (update-activity-stats user u0 u0 u1 reward-amount)
      (var-set total-rewards-distributed (+ (var-get total-rewards-distributed) reward-amount))
      (ok reward-amount))))

(define-public (redeem-rewards (amount uint))
  (let ((user tx-sender)
        (user-balance (default-to u0 (map-get? user-balances user))))
    (if (and (>= amount MIN_REWARD_AMOUNT) (<= amount MAX_REWARD_AMOUNT) (<= amount user-balance))
        (begin
          (map-set user-balances user (- user-balance amount))
          (ok "Rewards redeemed successfully"))
        (err ERR_INVALID_AMOUNT))))

(define-public (set-owner (new-owner principal))
  (let ((owner (var-get contract-owner)))
    (match owner
      current-owner
      (if (is-eq current-owner tx-sender)
          (begin (var-set contract-owner (some new-owner)) (ok true))
          ERR_NOT_OWNER)
      (begin (var-set contract-owner (some new-owner)) (ok true)))))

(define-public (update-reward-rates (ev-rate uint) (transit-rate uint) (carpool-rate uint))
  (match (var-get contract-owner)
    owner
    (if (is-eq owner tx-sender)
        (begin
          (var-set ev-rebate-rate ev-rate)
          (var-set transit-credit-rate transit-rate)
          (var-set carpool-reward-rate carpool-rate)
          (ok "Reward rates updated"))
        ERR_NOT_OWNER)
    ERR_OWNER_NOT_SET))

;; read only functions
(define-read-only (get-user-balance (user principal))
  (default-to u0 (map-get? user-balances user)))

(define-read-only (get-ev-registration (user principal))
  (map-get? ev-registrations user))

(define-read-only (get-transit-usage (user principal))
  (map-get? transit-usage user))

(define-read-only (get-carpool-sessions (user principal))
  (map-get? carpool-sessions user))

(define-read-only (get-activity-stats (user principal))
  (map-get? transport-activity user))

(define-read-only (get-reward-rates)
  {
    ev-rebate: (var-get ev-rebate-rate),
    transit-credit: (var-get transit-credit-rate),
    carpool-reward: (var-get carpool-reward-rate)
  })

(define-read-only (get-contract-stats)
  {
    total-rewards-distributed: (var-get total-rewards-distributed),
    contract-balance: (var-get contract-balance)
  })

;; private functions
(define-private (add-user-balance (user principal) (amount uint))
  (let ((current-balance (default-to u0 (map-get? user-balances user))))
    (map-set user-balances user (+ current-balance amount))
    (ok amount)))

(define-private (update-activity-stats (user principal) (ev-count uint) (transit-count uint) (carpool-count uint) (earned-amount uint))
  (let ((current-stats (default-to {ev-purchases: u0, transit-uses: u0, carpool-participations: u0, total-earned: u0} (map-get? transport-activity user))))
    (map-set transport-activity user {
      ev-purchases: (+ (get ev-purchases current-stats) ev-count),
      transit-uses: (+ (get transit-uses current-stats) transit-count),
      carpool-participations: (+ (get carpool-participations current-stats) carpool-count),
      total-earned: (+ (get total-earned current-stats) earned-amount)
    })
    true))

