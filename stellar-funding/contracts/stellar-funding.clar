;; StellarFunding - Decentralized DAO Governance Platform
;; A simplified implementation of quadratic voting and milestone-based funding

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-voted (err u102))
(define-constant err-insufficient-funds (err u103))
(define-constant err-proposal-not-active (err u104))
(define-constant err-milestone-not-met (err u105))
(define-constant err-unauthorized (err u106))

;; Data Variables
(define-data-var proposal-nonce uint u0)
(define-data-var min-proposal-amount uint u1000000) ;; 1 STX in microSTX

;; Data Maps
(define-map proposals
  uint
  {
    creator: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    funding-goal: uint,
    funds-raised: uint,
    vote-count: uint,
    vote-power: uint,
    status: (string-ascii 20),
    created-at: uint,
    milestones-completed: uint,
    total-milestones: uint
  }
)

(define-map votes
  { proposal-id: uint, voter: principal }
  { vote-power: uint, amount: uint }
)

(define-map user-reputation
  principal
  { score: uint, total-votes: uint }
)

(define-map proposal-funds
  uint
  uint
)

;; Read-only functions
(define-read-only (get-proposal (proposal-id uint))
  (map-get? proposals proposal-id)
)

(define-read-only (get-user-reputation (user principal))
  (default-to 
    { score: u0, total-votes: u0 }
    (map-get? user-reputation user)
  )
)

(define-read-only (has-voted (proposal-id uint) (voter principal))
  (is-some (map-get? votes { proposal-id: proposal-id, voter: voter }))
)

(define-read-only (get-proposal-balance (proposal-id uint))
  (default-to u0 (map-get? proposal-funds proposal-id))
)

;; Calculate quadratic voting power (simplified)
(define-read-only (calculate-vote-power (amount uint))
  (sqrti amount)
)

;; Private functions
(define-private (sqrti (n uint))
  (if (<= n u1)
    n
    (let ((x (/ n u2)))
      (/ (+ x (/ n x)) u2)
    )
  )
)

;; Public functions
(define-public (create-proposal 
  (title (string-ascii 100))
  (description (string-ascii 500))
  (funding-goal uint)
  (total-milestones uint)
)
  (let
    (
      (proposal-id (+ (var-get proposal-nonce) u1))
    )
    (asserts! (>= funding-goal (var-get min-proposal-amount)) err-insufficient-funds)
    
    (map-set proposals proposal-id {
      creator: tx-sender,
      title: title,
      description: description,
      funding-goal: funding-goal,
      funds-raised: u0,
      vote-count: u0,
      vote-power: u0,
      status: "active",
      created-at: block-height,
      milestones-completed: u0,
      total-milestones: total-milestones
    })
    
    (var-set proposal-nonce proposal-id)
    (ok proposal-id)
  )
)

(define-public (vote-on-proposal (proposal-id uint) (amount uint))
  (let
    (
      (proposal (unwrap! (map-get? proposals proposal-id) err-not-found))
      (voter tx-sender)
      (vote-power (calculate-vote-power amount))
    )
    (asserts! (is-eq (get status proposal) "active") err-proposal-not-active)
    (asserts! (not (has-voted proposal-id voter)) err-already-voted)
    
    ;; Record vote
    (map-set votes
      { proposal-id: proposal-id, voter: voter }
      { vote-power: vote-power, amount: amount }
    )
    
    ;; Update proposal vote stats
    (map-set proposals proposal-id
      (merge proposal {
        vote-count: (+ (get vote-count proposal) u1),
        vote-power: (+ (get vote-power proposal) vote-power)
      })
    )
    
    ;; Update user reputation
    (let
      (
        (rep (get-user-reputation voter))
      )
      (map-set user-reputation voter {
        score: (+ (get score rep) u1),
        total-votes: (+ (get total-votes rep) u1)
      })
    )
    
    (ok true)
  )
)

(define-public (fund-proposal (proposal-id uint) (amount uint))
  (let
    (
      (proposal (unwrap! (map-get? proposals proposal-id) err-not-found))
      (current-balance (get-proposal-balance proposal-id))
    )
    (asserts! (is-eq (get status proposal) "active") err-proposal-not-active)
    
    ;; Transfer STX to contract
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    ;; Update proposal funds
    (map-set proposal-funds proposal-id (+ current-balance amount))
    
    ;; Update proposal stats
    (map-set proposals proposal-id
      (merge proposal {
        funds-raised: (+ (get funds-raised proposal) amount)
      })
    )
    
    (ok true)
  )
)

(define-public (complete-milestone (proposal-id uint))
  (let
    (
      (proposal (unwrap! (map-get? proposals proposal-id) err-not-found))
      (new-milestones (+ (get milestones-completed proposal) u1))
    )
    (asserts! (is-eq tx-sender (get creator proposal)) err-unauthorized)
    (asserts! (<= new-milestones (get total-milestones proposal)) err-milestone-not-met)
    
    ;; Update milestone count
    (map-set proposals proposal-id
      (merge proposal {
        milestones-completed: new-milestones
      })
    )
    
    (ok true)
  )
)

(define-public (release-milestone-funds (proposal-id uint))
  (let
    (
      (proposal (unwrap! (map-get? proposals proposal-id) err-not-found))
      (current-balance (get-proposal-balance proposal-id))
      (milestones-completed (get milestones-completed proposal))
      (total-milestones (get total-milestones proposal))
      (release-amount (/ (* current-balance u1) total-milestones))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> milestones-completed u0) err-milestone-not-met)
    (asserts! (>= current-balance release-amount) err-insufficient-funds)
    
    ;; Transfer funds to proposal creator
    (try! (as-contract (stx-transfer? release-amount tx-sender (get creator proposal))))
    
    ;; Update balance
    (map-set proposal-funds proposal-id (- current-balance release-amount))
    
    (ok release-amount)
  )
)

(define-public (close-proposal (proposal-id uint))
  (let
    (
      (proposal (unwrap! (map-get? proposals proposal-id) err-not-found))
    )
    (asserts! (is-eq tx-sender (get creator proposal)) err-unauthorized)
    
    (map-set proposals proposal-id
      (merge proposal { status: "closed" })
    )
    
    (ok true)
  )
)

;; Initialize contract
(begin
  (var-set proposal-nonce u0)
)