;; title: SpendChain
;; version: 1.0.0
;; summary: Public fund distribution protocol with citizen oversight
;; description: A decentralized protocol for transparent public fund management
;;              where citizens can propose distributions and vote on them.

;; traits
;;

;; token definitions
;;

;; constants
;;
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-voted (err u102))
(define-constant err-proposal-expired (err u103))
(define-constant err-proposal-not-approved (err u104))
(define-constant err-insufficient-funds (err u105))
(define-constant err-already-executed (err u106))
(define-constant err-invalid-amount (err u107))
(define-constant err-not-registered (err u108))

;; Voting thresholds
(define-constant voting-period u144) ;; ~24 hours in blocks (10 min blocks)
(define-constant approval-threshold u60) ;; 60% approval required

;; data vars
;;
(define-data-var total-funds uint u0)
(define-data-var proposal-count uint u0)
(define-data-var citizen-count uint u0)

;; data maps
;;

;; Registered citizens (oversight committee)
(define-map citizens principal bool)

;; Fund proposals
(define-map proposals
  uint
  {
    proposer: principal,
    recipient: principal,
    amount: uint,
    description: (string-ascii 256),
    created-at: uint,
    votes-for: uint,
    votes-against: uint,
    executed: bool
  }
)

;; Track who voted on which proposal
(define-map votes
  { proposal-id: uint, voter: principal }
  bool
)

;; public functions
;;

;; Register as a citizen for voting rights
(define-public (register-citizen)
  (let ((caller tx-sender))
    (asserts! (is-none (map-get? citizens caller)) (err u109))
    (map-set citizens caller true)
    (var-set citizen-count (+ (var-get citizen-count) u1))
    (ok true)
  )
)

;; Deposit funds to the contract
(define-public (deposit-funds (amount uint))
  (begin
    (asserts! (> amount u0) err-invalid-amount)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (var-set total-funds (+ (var-get total-funds) amount))
    (ok true)
  )
)

;; Create a new distribution proposal
(define-public (create-proposal (recipient principal) (amount uint) (description (string-ascii 256)))
  (let
    (
      (proposal-id (+ (var-get proposal-count) u1))
      (caller tx-sender)
    )
    (asserts! (is-some (map-get? citizens caller)) err-not-registered)
    (asserts! (> amount u0) err-invalid-amount)
    (asserts! (<= amount (var-get total-funds)) err-insufficient-funds)

    (map-set proposals proposal-id {
      proposer: caller,
      recipient: recipient,
      amount: amount,
      description: description,
      created-at: stacks-block-height,
      votes-for: u0,
      votes-against: u0,
      executed: false
    })

    (var-set proposal-count proposal-id)
    (ok proposal-id)
  )
)

;; Vote on a proposal
(define-public (vote-on-proposal (proposal-id uint) (vote-for bool))
  (let
    (
      (caller tx-sender)
      (proposal (unwrap! (map-get? proposals proposal-id) err-not-found))
      (vote-key { proposal-id: proposal-id, voter: caller })
    )
    ;; Ensure caller is registered citizen
    (asserts! (is-some (map-get? citizens caller)) err-not-registered)

    ;; Ensure hasn't voted already
    (asserts! (is-none (map-get? votes vote-key)) err-already-voted)

    ;; Ensure proposal is still active
    (asserts! (<= stacks-block-height (+ (get created-at proposal) voting-period)) err-proposal-expired)

    ;; Record vote
    (map-set votes vote-key true)

    ;; Update vote counts
    (if vote-for
      (map-set proposals proposal-id (merge proposal { votes-for: (+ (get votes-for proposal) u1) }))
      (map-set proposals proposal-id (merge proposal { votes-against: (+ (get votes-against proposal) u1) }))
    )

    (ok true)
  )
)

;; Execute an approved proposal
(define-public (execute-proposal (proposal-id uint))
  (let
    (
      (proposal (unwrap! (map-get? proposals proposal-id) err-not-found))
      (total-votes (+ (get votes-for proposal) (get votes-against proposal)))
      (approval-percentage (if (> total-votes u0)
        (/ (* (get votes-for proposal) u100) total-votes)
        u0
      ))
    )
    ;; Ensure voting period has ended
    (asserts! (> stacks-block-height (+ (get created-at proposal) voting-period)) err-proposal-expired)

    ;; Ensure not already executed
    (asserts! (not (get executed proposal)) err-already-executed)

    ;; Ensure proposal is approved
    (asserts! (>= approval-percentage approval-threshold) err-proposal-not-approved)

    ;; Ensure sufficient funds
    (asserts! (>= (var-get total-funds) (get amount proposal)) err-insufficient-funds)

    ;; Transfer funds
    (try! (as-contract (stx-transfer? (get amount proposal) tx-sender (get recipient proposal))))

    ;; Update state
    (var-set total-funds (- (var-get total-funds) (get amount proposal)))
    (map-set proposals proposal-id (merge proposal { executed: true }))

    (ok true)
  )
)

;; read only functions
;;

;; Get total funds in the contract
(define-read-only (get-total-funds)
  (ok (var-get total-funds))
)

;; Get total number of proposals
(define-read-only (get-proposal-count)
  (ok (var-get proposal-count))
)

;; Get total number of registered citizens
(define-read-only (get-citizen-count)
  (ok (var-get citizen-count))
)

;; Check if an address is a registered citizen
(define-read-only (is-citizen (address principal))
  (ok (default-to false (map-get? citizens address)))
)

;; Get proposal details
(define-read-only (get-proposal (proposal-id uint))
  (ok (map-get? proposals proposal-id))
)

;; Check if a voter has voted on a proposal
(define-read-only (has-voted (proposal-id uint) (voter principal))
  (ok (is-some (map-get? votes { proposal-id: proposal-id, voter: voter })))
)

;; Calculate current proposal status
(define-read-only (get-proposal-status (proposal-id uint))
  (let
    (
      (proposal (unwrap! (map-get? proposals proposal-id) err-not-found))
      (total-votes (+ (get votes-for proposal) (get votes-against proposal)))
      (approval-percentage (if (> total-votes u0)
        (/ (* (get votes-for proposal) u100) total-votes)
        u0
      ))
      (is-active (<= stacks-block-height (+ (get created-at proposal) voting-period)))
      (is-approved (>= approval-percentage approval-threshold))
    )
    (ok {
      proposal-id: proposal-id,
      is-active: is-active,
      is-approved: is-approved,
      approval-percentage: approval-percentage,
      total-votes: total-votes,
      executed: (get executed proposal)
    })
  )
)

;; private functions
;;
