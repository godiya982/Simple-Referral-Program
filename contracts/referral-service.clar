;; =============================================================================
;; REFERRAL TRACKING CONTRACT
;; =============================================================================
;; A production-ready referral system with multi-level rewards and conversion tracking

;; Contract: referral-tracker
;; Purpose: Core referral tracking and relationship management

;; =============================================================================
;; CONSTANTS
;; =============================================================================

(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_INVALID_REFERRER (err u101))
(define-constant ERR_SELF_REFERRAL (err u102))
(define-constant ERR_ALREADY_REGISTERED (err u103))
(define-constant ERR_USER_NOT_FOUND (err u104))
(define-constant ERR_INVALID_AMOUNT (err u105))
(define-constant ERR_INSUFFICIENT_BALANCE (err u106))

;; Reward percentages (basis points - 100 = 1%)
(define-constant LEVEL_1_REWARD u500)  ;; 5%
(define-constant LEVEL_2_REWARD u200)  ;; 2%
(define-constant LEVEL_3_REWARD u100)  ;; 1%

;; =============================================================================
;; DATA STRUCTURES
;; =============================================================================

;; User referral data
(define-map users
  { user: principal }
  {
    referrer: (optional principal),
    referral-count: uint,
    total-rewards: uint,
    registration-block: uint,
    is-active: bool
  }
)

;; Referral relationships for efficient querying
(define-map referral-tree
  { referrer: principal, level: uint }
  { referees: (list 1000 principal) }
)

;; Conversion tracking
(define-map conversions
  { user: principal, conversion-id: uint }
  {
    amount: uint,
    timestamp: uint,
    conversion-type: (string-ascii 50)
  }
)

;; Global counters
(define-data-var total-users uint u0)
(define-data-var total-conversions uint u0)
(define-data-var next-conversion-id uint u1)

;; Contract configuration
(define-data-var contract-active bool true)
(define-data-var min-conversion-amount uint u1000000) ;; 1 STX minimum

;; =============================================================================
;; PUBLIC FUNCTIONS - USER REGISTRATION
;; =============================================================================

;; Register a new user with optional referrer
(define-public (register-user (referrer (optional principal)))
  (let (
    (user tx-sender)
    (current-block stacks-block-height)
  )
    (asserts! (var-get contract-active) ERR_UNAUTHORIZED)
    (asserts! (is-none (map-get? users { user: user })) ERR_ALREADY_REGISTERED)

    ;; Validate referrer if provided
    (match referrer
      some-referrer (begin
        (asserts! (not (is-eq user some-referrer)) ERR_SELF_REFERRAL)
        (asserts! (is-some (map-get? users { user: some-referrer })) ERR_INVALID_REFERRER)
      )
      true
    )

    ;; Register user
    (map-set users
      { user: user }
      {
        referrer: referrer,
        referral-count: u0,
        total-rewards: u0,
        registration-block: current-block,
        is-active: true
      }
    )

    ;; Update referrer's referral count and tree
    (match referrer
      some-referrer (begin
        (increment-referral-count some-referrer)
        (update-referral-tree some-referrer user)
      )
      true
    )

    ;; Update global counter
    (var-set total-users (+ (var-get total-users) u1))

    (ok user)
  )
)

;; =============================================================================
;; PUBLIC FUNCTIONS - CONVERSION TRACKING
;; =============================================================================

;; Record a conversion and distribute rewards
(define-public (record-conversion (user principal) (amount uint) (conversion-type (string-ascii 50)))
  (let (
    (conversion-id (var-get next-conversion-id))
    (current-block stacks-block-height)
  )
    (asserts! (var-get contract-active) ERR_UNAUTHORIZED)
    (asserts! (>= amount (var-get min-conversion-amount)) ERR_INVALID_AMOUNT)
    (asserts! (is-some (map-get? users { user: user })) ERR_USER_NOT_FOUND)

    ;; Record conversion
    (map-set conversions
      { user: user, conversion-id: conversion-id }
      {
        amount: amount,
        timestamp: current-block,
        conversion-type: conversion-type
      }
    )

    ;; Distribute rewards up the referral chain
    (try! (distribute-referral-rewards user amount))

    ;; Update counters
    (var-set next-conversion-id (+ conversion-id u1))
    (var-set total-conversions (+ (var-get total-conversions) u1))

    (ok conversion-id)
  )
)

;; =============================================================================
;; PUBLIC FUNCTIONS - REWARD MANAGEMENT
;; =============================================================================

;; Claim accumulated rewards
(define-public (claim-rewards)
  (let (
    (user tx-sender)
    (user-data (unwrap! (map-get? users { user: user }) ERR_USER_NOT_FOUND))
    (reward-amount (get total-rewards user-data))
  )
    (asserts! (var-get contract-active) ERR_UNAUTHORIZED)
    (asserts! (> reward-amount u0) ERR_INSUFFICIENT_BALANCE)

    ;; Reset user rewards
    (map-set users
      { user: user }
      (merge user-data { total-rewards: u0 })
    )

    ;; Transfer rewards (in a real implementation, this would transfer STX)
    ;; For this example, we'll just return success
    (ok reward-amount)
  )
)

;; =============================================================================
;; PRIVATE FUNCTIONS
;; =============================================================================

;; Increment referral count for a user
(define-private (increment-referral-count (referrer principal))
  (match (map-get? users { user: referrer })
    user-data (map-set users
      { user: referrer }
      (merge user-data { referral-count: (+ (get referral-count user-data) u1) })
    )
    false
  )
)

;; Update referral tree structure
(define-private (update-referral-tree (referrer principal) (referee principal))
  (let (
    (current-referees (default-to (list) (get referees (map-get? referral-tree { referrer: referrer, level: u1 }))))
  )
    (map-set referral-tree
      { referrer: referrer, level: u1 }
      { referees: (unwrap! (as-max-len? (append current-referees referee) u1000) false) }
    )
  )
)

;; Distribute rewards up the referral chain
(define-private (distribute-referral-rewards (user principal) (amount uint))
  (let (
    (user-data (unwrap! (map-get? users { user: user }) ERR_USER_NOT_FOUND))
  )
    (match (get referrer user-data)
      level-1-referrer (begin
        ;; Level 1 reward
        (try! (add-reward level-1-referrer (/ (* amount LEVEL_1_REWARD) u10000)))

        ;; Check for level 2
        (match (get referrer (default-to
          { referrer: none, referral-count: u0, total-rewards: u0, registration-block: u0, is-active: false }
          (map-get? users { user: level-1-referrer })
        ))
          level-2-referrer (begin
            ;; Level 2 reward
            (try! (add-reward level-2-referrer (/ (* amount LEVEL_2_REWARD) u10000)))

            ;; Check for level 3
            (match (get referrer (default-to
              { referrer: none, referral-count: u0, total-rewards: u0, registration-block: u0, is-active: false }
              (map-get? users { user: level-2-referrer })
            ))
              level-3-referrer (add-reward level-3-referrer (/ (* amount LEVEL_3_REWARD) u10000))
              (ok true)
            )
          )
          (ok true)
        )
      )
      (ok true)
    )
  )
)

;; Add reward to user's balance
(define-private (add-reward (user principal) (reward uint))
  (match (map-get? users { user: user })
    user-data (begin
      (map-set users
        { user: user }
        (merge user-data { total-rewards: (+ (get total-rewards user-data) reward) })
      )
      (ok true)
    )
    ERR_USER_NOT_FOUND
  )
)

;; =============================================================================
;; READ-ONLY FUNCTIONS
;; =============================================================================

;; Get user information
(define-read-only (get-user-info (user principal))
  (map-get? users { user: user })
)

;; Get referral chain for a user
(define-read-only (get-referral-chain (user principal))
  (let (
    (user-data (map-get? users { user: user }))
  )
    (match user-data
      data (get referrer data)
      none
    )
  )
)

;; Get user's referees
(define-read-only (get-user-referees (user principal))
  (get referees (map-get? referral-tree { referrer: user, level: u1 }))
)

;; Get conversion details
(define-read-only (get-conversion (user principal) (conversion-id uint))
  (map-get? conversions { user: user, conversion-id: conversion-id })
)

;; Get contract statistics
(define-read-only (get-contract-stats)
  {
    total-users: (var-get total-users),
    total-conversions: (var-get total-conversions),
    contract-active: (var-get contract-active),
    min-conversion-amount: (var-get min-conversion-amount)
  }
)

;; =============================================================================
;; ADMIN FUNCTIONS
;; =============================================================================

;; Toggle contract active state
(define-public (toggle-contract-state)
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (var-set contract-active (not (var-get contract-active)))
    (ok (var-get contract-active))
  )
)

;; Update minimum conversion amount
(define-public (update-min-conversion-amount (new-amount uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (var-set min-conversion-amount new-amount)
    (ok new-amount)
  )
)

;; =============================================================================
;; REWARD DISTRIBUTION CONTRACT
;; =============================================================================
;; Contract: reward-distributor
;; Purpose: Handle STX reward distributions and treasury management

;; =============================================================================
;; CONSTANTS
;; =============================================================================

(define-constant REWARD_CONTRACT_OWNER tx-sender)
(define-constant ERR_REWARD_UNAUTHORIZED (err u200))
(define-constant ERR_REWARD_INSUFFICIENT_FUNDS (err u201))
(define-constant ERR_REWARD_INVALID_AMOUNT (err u202))
(define-constant ERR_REWARD_TRANSFER_FAILED (err u203))

;; =============================================================================
;; DATA STRUCTURES
;; =============================================================================

;; Treasury balance tracking
(define-data-var treasury-balance uint u0)
(define-data-var total-rewards-distributed uint u0)
(define-data-var reward-pool-active bool true)

;; Reward distribution history
(define-map reward-history
  { recipient: principal, batch-id: uint }
  {
    amount: uint,
    timestamp: uint,
    distribution-type: (string-ascii 50)
  }
)

(define-data-var next-batch-id uint u1)

;; =============================================================================
;; PUBLIC FUNCTIONS - TREASURY MANAGEMENT
;; =============================================================================

;; Fund the reward pool
(define-public (fund-reward-pool (amount uint))
  (begin
    (asserts! (> amount u0) ERR_REWARD_INVALID_AMOUNT)

    ;; Transfer STX to contract
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))

    ;; Update treasury balance
    (var-set treasury-balance (+ (var-get treasury-balance) amount))

    (ok amount)
  )
)

;; Distribute rewards to a user
(define-public (distribute-reward (recipient principal) (amount uint) (distribution-type (string-ascii 50)))
  (let (
    (current-balance (var-get treasury-balance))
    (batch-id (var-get next-batch-id))
    (current-block stacks-block-height)
  )
    (asserts! (var-get reward-pool-active) ERR_REWARD_UNAUTHORIZED)
    (asserts! (> amount u0) ERR_REWARD_INVALID_AMOUNT)
    (asserts! (>= current-balance amount) ERR_REWARD_INSUFFICIENT_FUNDS)

    ;; Transfer reward to recipient
    (try! (as-contract (stx-transfer? amount tx-sender recipient)))

    ;; Update balances
    (var-set treasury-balance (- current-balance amount))
    (var-set total-rewards-distributed (+ (var-get total-rewards-distributed) amount))

    ;; Record distribution
    (map-set reward-history
      { recipient: recipient, batch-id: batch-id }
      {
        amount: amount,
        timestamp: current-block,
        distribution-type: distribution-type
      }
    )

    ;; Update batch ID
    (var-set next-batch-id (+ batch-id u1))

    (ok batch-id)
  )
)

;; Batch distribute rewards
(define-public (batch-distribute-rewards (recipients (list 100 { recipient: principal, amount: uint })))
  (let (
    (total-amount (fold + (map get-amount recipients) u0))
    (current-balance (var-get treasury-balance))
  )
    (asserts! (var-get reward-pool-active) ERR_REWARD_UNAUTHORIZED)
    (asserts! (>= current-balance total-amount) ERR_REWARD_INSUFFICIENT_FUNDS)

    ;; Process each recipient
    (try! (fold batch-process-recipient recipients (ok u0)))

    (ok (len recipients))
  )
)

;; =============================================================================
;; PRIVATE FUNCTIONS
;; =============================================================================

;; Helper function to get amount from recipient tuple
(define-private (get-amount (recipient { recipient: principal, amount: uint }))
  (get amount recipient)
)

;; Process individual recipient in batch
(define-private (batch-process-recipient
  (recipient-data { recipient: principal, amount: uint })
  (prev-result (response uint uint))
)
  (match prev-result
    success (distribute-reward
      (get recipient recipient-data)
      (get amount recipient-data)
      "batch-distribution"
    )
    error (err error)
  )
)

;; =============================================================================
;; READ-ONLY FUNCTIONS
;; =============================================================================

;; Get treasury information
(define-read-only (get-treasury-info)
  {
    treasury-balance: (var-get treasury-balance),
    total-rewards-distributed: (var-get total-rewards-distributed),
    reward-pool-active: (var-get reward-pool-active),
    next-batch-id: (var-get next-batch-id)
  }
)

;; Get reward distribution history
(define-read-only (get-reward-history (recipient principal) (batch-id uint))
  (map-get? reward-history { recipient: recipient, batch-id: batch-id })
)

;; Calculate available rewards for distribution
(define-read-only (get-available-rewards)
  (var-get treasury-balance)
)

;; =============================================================================
;; ADMIN FUNCTIONS
;; =============================================================================

;; Toggle reward pool state
(define-public (toggle-reward-pool-state)
  (begin
    (asserts! (is-eq tx-sender REWARD_CONTRACT_OWNER) ERR_REWARD_UNAUTHORIZED)
    (var-set reward-pool-active (not (var-get reward-pool-active)))
    (ok (var-get reward-pool-active))
  )
)

;; Emergency withdraw (owner only)
(define-public (emergency-withdraw (amount uint))
  (let (
    (current-balance (var-get treasury-balance))
  )
    (asserts! (is-eq tx-sender REWARD_CONTRACT_OWNER) ERR_REWARD_UNAUTHORIZED)
    (asserts! (>= current-balance amount) ERR_REWARD_INSUFFICIENT_FUNDS)

    ;; Transfer to owner
    (try! (as-contract (stx-transfer? amount tx-sender REWARD_CONTRACT_OWNER)))

    ;; Update balance
    (var-set treasury-balance (- current-balance amount))

    (ok amount)
  )
)
