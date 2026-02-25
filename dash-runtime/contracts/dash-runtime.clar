;; FairTrace - Decentralized Fair Trade Verification Platform
;; Clarity Version: 2

;; ============================================================
;; CONSTANTS
;; ============================================================

(define-constant CONTRACT-OWNER tx-sender)

(define-constant ERR-NOT-AUTHORIZED        (err u100))
(define-constant ERR-ALREADY-REGISTERED   (err u101))
(define-constant ERR-NOT-FOUND            (err u102))
(define-constant ERR-INVALID-SCORE        (err u103))
(define-constant ERR-INVALID-AMOUNT       (err u104))
(define-constant ERR-INSUFFICIENT-FUNDS   (err u105))
(define-constant ERR-ALREADY-VOTED        (err u106))
(define-constant ERR-PROPOSAL-CLOSED      (err u107))
(define-constant ERR-MILESTONE-NOT-MET    (err u108))
(define-constant ERR-INVALID-STATUS       (err u109))

;; Impact score range: 0 - 1000 (representing 0.0 - 100.0 with one decimal)
(define-constant MAX-IMPACT-SCORE u1000)
(define-constant MIN-VALIDATOR-STAKE u1000000) ;; 1 STX in microSTX
(define-constant PROPOSAL-DURATION u1440)      ;; ~10 days in blocks

;; Product status codes
(define-constant STATUS-PENDING    u0)
(define-constant STATUS-ACTIVE     u1)
(define-constant STATUS-VERIFIED   u2)
(define-constant STATUS-SUSPENDED  u3)

;; ============================================================
;; DATA MAPS AND VARS
;; ============================================================

;; Global counters
(define-data-var next-product-id uint u1)
(define-data-var next-proposal-id uint u1)
(define-data-var total-dit-supply uint u0)

;; Dynamic Impact Token (DIT) balances
(define-map dit-balances
  principal
  uint
)

;; Registered producers
(define-map producers
  principal
  {
    name: (string-ascii 64),
    region: (string-ascii 64),
    registered-at: uint,
    total-products: uint,
    reputation-score: uint  ;; 0-1000
  }
)

;; Products registered on the platform
(define-map products
  uint  ;; product-id
  {
    producer: principal,
    name: (string-ascii 64),
    category: (string-ascii 32),
    impact-score: uint,         ;; 0-1000
    status: uint,
    registered-at: uint,
    last-updated: uint,
    escrow-balance: uint,       ;; microSTX held in escrow
    milestones-completed: uint
  }
)

;; Supply chain trace entries (one per checkpoint)
(define-map supply-chain-entries
  { product-id: uint, checkpoint: uint }
  {
    location: (string-ascii 64),
    handler: principal,
    timestamp: uint,
    notes: (string-ascii 128),
    verified: bool
  }
)

;; Checkpoint counter per product
(define-map product-checkpoint-count
  uint  ;; product-id
  uint  ;; number of checkpoints
)

;; Validator registry
(define-map validators
  principal
  {
    stake: uint,             ;; microSTX staked
    validations-done: uint,
    joined-at: uint,
    active: bool
  }
)

;; Validation records (validator votes on a product's impact score)
(define-map validations
  { product-id: uint, validator: principal }
  {
    submitted-score: uint,
    timestamp: uint
  }
)

;; Aggregated validation tallies per product
(define-map validation-tallies
  uint  ;; product-id
  {
    total-score: uint,
    validator-count: uint
  }
)

;; DAO governance proposals
(define-map proposals
  uint  ;; proposal-id
  {
    proposer: principal,
    title: (string-ascii 64),
    description: (string-ascii 256),
    votes-for: uint,
    votes-against: uint,
    created-at: uint,
    closes-at: uint,
    executed: bool
  }
)

;; Vote records to prevent double voting
(define-map proposal-votes
  { proposal-id: uint, voter: principal }
  bool
)

;; Milestone definitions per product
(define-map milestones
  { product-id: uint, milestone-index: uint }
  {
    description: (string-ascii 128),
    required-score: uint,
    payment-amount: uint,   ;; microSTX to release on completion
    completed: bool
  }
)

;; ============================================================
;; PRIVATE HELPERS
;; ============================================================

;; Check that caller is a registered, active validator
(define-private (is-active-validator (caller principal))
  (match (map-get? validators caller)
    v (get active v)
    false
  )
)

;; Check that caller is a registered producer
(define-private (is-producer (caller principal))
  (is-some (map-get? producers caller))
)

;; Mint DITs to a recipient
(define-private (mint-dit (recipient principal) (amount uint))
  (let ((current-balance (default-to u0 (map-get? dit-balances recipient))))
    (map-set dit-balances recipient (+ current-balance amount))
    (var-set total-dit-supply (+ (var-get total-dit-supply) amount))
  )
)

;; Burn DITs from a holder
(define-private (burn-dit (holder principal) (amount uint))
  (let ((current-balance (default-to u0 (map-get? dit-balances holder))))
    (asserts! (>= current-balance amount) ERR-INSUFFICIENT-FUNDS)
    (map-set dit-balances holder (- current-balance amount))
    (var-set total-dit-supply (- (var-get total-dit-supply) amount))
    (ok true)
  )
)

;; Recalculate and update a product's aggregated impact score
(define-private (update-product-score (product-id uint))
  (let (
    (tally (default-to { total-score: u0, validator-count: u0 }
                       (map-get? validation-tallies product-id)))
    (count (get validator-count tally))
  )
    (if (> count u0)
      (let ((avg-score (/ (get total-score tally) count)))
        (match (map-get? products product-id)
          p (map-set products product-id
              (merge p {
                impact-score: avg-score,
                last-updated: block-height
              }))
          false
        )
      )
      false
    )
  )
)

;; ============================================================
;; PRODUCER FUNCTIONS
;; ============================================================

;; Register a new producer account
(define-public (register-producer
    (name (string-ascii 64))
    (region (string-ascii 64)))
  (begin
    (asserts! (is-none (map-get? producers tx-sender)) ERR-ALREADY-REGISTERED)
    (map-set producers tx-sender {
      name: name,
      region: region,
      registered-at: block-height,
      total-products: u0,
      reputation-score: u500   ;; start at neutral score
    })
    (ok true)
  )
)

;; Register a new product on the supply chain
(define-public (register-product
    (name (string-ascii 64))
    (category (string-ascii 32)))
  (let (
    (product-id (var-get next-product-id))
    (producer-data (unwrap! (map-get? producers tx-sender) ERR-NOT-AUTHORIZED))
  )
    (map-set products product-id {
      producer: tx-sender,
      name: name,
      category: category,
      impact-score: u0,
      status: STATUS-PENDING,
      registered-at: block-height,
      last-updated: block-height,
      escrow-balance: u0,
      milestones-completed: u0
    })
    (map-set product-checkpoint-count product-id u0)
    (map-set producers tx-sender
      (merge producer-data { total-products: (+ (get total-products producer-data) u1) }))
    (var-set next-product-id (+ product-id u1))
    (ok product-id)
  )
)

;; Add a supply chain checkpoint for a product
(define-public (add-supply-chain-checkpoint
    (product-id uint)
    (location (string-ascii 64))
    (notes (string-ascii 128)))
  (let (
    (product (unwrap! (map-get? products product-id) ERR-NOT-FOUND))
    (checkpoint (default-to u0 (map-get? product-checkpoint-count product-id)))
  )
    (asserts! (is-eq (get producer product) tx-sender) ERR-NOT-AUTHORIZED)
    (map-set supply-chain-entries
      { product-id: product-id, checkpoint: checkpoint }
      {
        location: location,
        handler: tx-sender,
        timestamp: block-height,
        notes: notes,
        verified: false
      }
    )
    (map-set product-checkpoint-count product-id (+ checkpoint u1))
    (ok checkpoint)
  )
)

;; Deposit STX into a product's escrow for milestone payouts
(define-public (fund-product-escrow (product-id uint) (amount uint))
  (let ((product (unwrap! (map-get? products product-id) ERR-NOT-FOUND)))
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (map-set products product-id
      (merge product { escrow-balance: (+ (get escrow-balance product) amount) }))
    (ok true)
  )
)

;; Add a milestone for a product with required impact score and payout
(define-public (add-milestone
    (product-id uint)
    (milestone-index uint)
    (description (string-ascii 128))
    (required-score uint)
    (payment-amount uint))
  (let ((product (unwrap! (map-get? products product-id) ERR-NOT-FOUND)))
    (asserts! (is-eq (get producer product) tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (<= required-score MAX-IMPACT-SCORE) ERR-INVALID-SCORE)
    (map-set milestones
      { product-id: product-id, milestone-index: milestone-index }
      {
        description: description,
        required-score: required-score,
        payment-amount: payment-amount,
        completed: false
      }
    )
    (ok true)
  )
)

;; Claim a milestone payout if the product score meets requirements
(define-public (claim-milestone (product-id uint) (milestone-index uint))
  (let (
    (product (unwrap! (map-get? products product-id) ERR-NOT-FOUND))
    (milestone (unwrap!
      (map-get? milestones { product-id: product-id, milestone-index: milestone-index })
      ERR-NOT-FOUND))
  )
    (asserts! (is-eq (get producer product) tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (not (get completed milestone)) ERR-INVALID-STATUS)
    (asserts! (>= (get impact-score product) (get required-score milestone))
              ERR-MILESTONE-NOT-MET)
    (asserts! (>= (get escrow-balance product) (get payment-amount milestone))
              ERR-INSUFFICIENT-FUNDS)
    ;; Release payment from contract escrow to producer
    (try! (as-contract
      (stx-transfer? (get payment-amount milestone) tx-sender (get producer product))))
    ;; Mark milestone complete and update escrow balance
    (map-set milestones
      { product-id: product-id, milestone-index: milestone-index }
      (merge milestone { completed: true }))
    (map-set products product-id
      (merge product {
        escrow-balance: (- (get escrow-balance product) (get payment-amount milestone)),
        milestones-completed: (+ (get milestones-completed product) u1)
      }))
    ;; Reward producer with DITs for achieving milestone
    (mint-dit tx-sender (get required-score milestone))
    (ok true)
  )
)

;; ============================================================
;; VALIDATOR FUNCTIONS
;; ============================================================

;; Stake STX to become a validator
(define-public (register-validator)
  (begin
    (asserts! (is-none (map-get? validators tx-sender)) ERR-ALREADY-REGISTERED)
    (try! (stx-transfer? MIN-VALIDATOR-STAKE tx-sender (as-contract tx-sender)))
    (map-set validators tx-sender {
      stake: MIN-VALIDATOR-STAKE,
      validations-done: u0,
      joined-at: block-height,
      active: true
    })
    (ok true)
  )
)

;; Submit a validation score for a product (validators only)
(define-public (submit-validation (product-id uint) (score uint))
  (let (
    (validator-data (unwrap! (map-get? validators tx-sender) ERR-NOT-AUTHORIZED))
    (product (unwrap! (map-get? products product-id) ERR-NOT-FOUND))
    (existing-tally (default-to { total-score: u0, validator-count: u0 }
                                (map-get? validation-tallies product-id)))
  )
    (asserts! (get active validator-data) ERR-NOT-AUTHORIZED)
    (asserts! (<= score MAX-IMPACT-SCORE) ERR-INVALID-SCORE)
    (asserts! (is-none (map-get? validations { product-id: product-id, validator: tx-sender }))
              ERR-ALREADY-VOTED)
    ;; Record individual validation
    (map-set validations
      { product-id: product-id, validator: tx-sender }
      { submitted-score: score, timestamp: block-height })
    ;; Update tally
    (map-set validation-tallies product-id {
      total-score: (+ (get total-score existing-tally) score),
      validator-count: (+ (get validator-count existing-tally) u1)
    })
    ;; Update aggregated product score
    (update-product-score product-id)
    ;; Update validator stats and reward with DIT
    (map-set validators tx-sender
      (merge validator-data {
        validations-done: (+ (get validations-done validator-data) u1)
      }))
    (mint-dit tx-sender u10)
    (ok true)
  )
)

;; Verify a supply chain checkpoint (validators only)
(define-public (verify-checkpoint (product-id uint) (checkpoint uint))
  (let (
    (entry (unwrap!
      (map-get? supply-chain-entries { product-id: product-id, checkpoint: checkpoint })
      ERR-NOT-FOUND))
  )
    (asserts! (is-active-validator tx-sender) ERR-NOT-AUTHORIZED)
    (map-set supply-chain-entries
      { product-id: product-id, checkpoint: checkpoint }
      (merge entry { verified: true }))
    (ok true)
  )
)

;; Withdraw validator stake (deactivates validator)
(define-public (withdraw-validator-stake)
  (let ((validator-data (unwrap! (map-get? validators tx-sender) ERR-NOT-FOUND)))
    (asserts! (get active validator-data) ERR-INVALID-STATUS)
    (try! (as-contract (stx-transfer? (get stake validator-data) tx-sender tx-sender)))
    (map-set validators tx-sender
      (merge validator-data { active: false, stake: u0 }))
    (ok true)
  )
)

;; ============================================================
;; DAO GOVERNANCE FUNCTIONS
;; ============================================================

;; Create a new governance proposal (requires DIT balance)
(define-public (create-proposal
    (title (string-ascii 64))
    (description (string-ascii 256)))
  (let (
    (proposal-id (var-get next-proposal-id))
    (caller-balance (default-to u0 (map-get? dit-balances tx-sender)))
  )
    ;; Require at least 100 DITs to propose
    (asserts! (>= caller-balance u100) ERR-NOT-AUTHORIZED)
    (map-set proposals proposal-id {
      proposer: tx-sender,
      title: title,
      description: description,
      votes-for: u0,
      votes-against: u0,
      created-at: block-height,
      closes-at: (+ block-height PROPOSAL-DURATION),
      executed: false
    })
    (var-set next-proposal-id (+ proposal-id u1))
    (ok proposal-id)
  )
)

;; Vote on a proposal; voting power is proportional to DIT holdings
(define-public (vote-on-proposal (proposal-id uint) (support bool))
  (let (
    (proposal (unwrap! (map-get? proposals proposal-id) ERR-NOT-FOUND))
    (voting-power (default-to u0 (map-get? dit-balances tx-sender)))
  )
    (asserts! (< block-height (get closes-at proposal)) ERR-PROPOSAL-CLOSED)
    (asserts! (is-none (map-get? proposal-votes { proposal-id: proposal-id, voter: tx-sender }))
              ERR-ALREADY-VOTED)
    (asserts! (> voting-power u0) ERR-INSUFFICIENT-FUNDS)
    ;; Record vote
    (map-set proposal-votes { proposal-id: proposal-id, voter: tx-sender } true)
    ;; Tally with DIT-weighted votes
    (if support
      (map-set proposals proposal-id
        (merge proposal { votes-for: (+ (get votes-for proposal) voting-power) }))
      (map-set proposals proposal-id
        (merge proposal { votes-against: (+ (get votes-against proposal) voting-power) }))
    )
    (ok true)
  )
)

;; ============================================================
;; ADMIN FUNCTIONS (CONTRACT-OWNER ONLY)
;; ============================================================

;; Update a product's status (e.g., activate or suspend)
(define-public (set-product-status (product-id uint) (new-status uint))
  (let ((product (unwrap! (map-get? products product-id) ERR-NOT-FOUND)))
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (<= new-status STATUS-SUSPENDED) ERR-INVALID-STATUS)
    (map-set products product-id
      (merge product { status: new-status, last-updated: block-height }))
    (ok true)
  )
)

;; Slash a validator's stake for malicious behavior
(define-public (slash-validator (validator principal) (slash-amount uint))
  (let ((validator-data (unwrap! (map-get? validators validator) ERR-NOT-FOUND)))
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (>= (get stake validator-data) slash-amount) ERR-INSUFFICIENT-FUNDS)
    (map-set validators validator
      (merge validator-data {
        stake: (- (get stake validator-data) slash-amount),
        active: false
      }))
    (ok true)
  )
)

;; ============================================================
;; READ-ONLY FUNCTIONS
;; ============================================================

;; Get DIT balance for a principal
(define-read-only (get-dit-balance (account principal))
  (ok (default-to u0 (map-get? dit-balances account)))
)

;; Get total DIT supply
(define-read-only (get-total-dit-supply)
  (ok (var-get total-dit-supply))
)

;; Get producer details
(define-read-only (get-producer (account principal))
  (ok (map-get? producers account))
)

;; Get product details including current impact score
(define-read-only (get-product (product-id uint))
  (ok (map-get? products product-id))
)

;; Get a supply chain checkpoint entry
(define-read-only (get-supply-chain-entry (product-id uint) (checkpoint uint))
  (ok (map-get? supply-chain-entries { product-id: product-id, checkpoint: checkpoint }))
)

;; Get checkpoint count for a product
(define-read-only (get-checkpoint-count (product-id uint))
  (ok (default-to u0 (map-get? product-checkpoint-count product-id)))
)

;; Get validator details
(define-read-only (get-validator (account principal))
  (ok (map-get? validators account))
)

;; Get validation submitted by a specific validator for a product
(define-read-only (get-validation (product-id uint) (validator principal))
  (ok (map-get? validations { product-id: product-id, validator: validator }))
)

;; Get aggregated validation tally for a product
(define-read-only (get-validation-tally (product-id uint))
  (ok (map-get? validation-tallies product-id))
)

;; Get a DAO proposal
(define-read-only (get-proposal (proposal-id uint))
  (ok (map-get? proposals proposal-id))
)

;; Check if a principal has voted on a proposal
(define-read-only (has-voted (proposal-id uint) (voter principal))
  (ok (is-some (map-get? proposal-votes { proposal-id: proposal-id, voter: voter })))
)

;; Get milestone details
(define-read-only (get-milestone (product-id uint) (milestone-index uint))
  (ok (map-get? milestones { product-id: product-id, milestone-index: milestone-index }))
)

;; Compute whether a proposal has passed (majority of weighted votes)
(define-read-only (is-proposal-passed (proposal-id uint))
  (match (map-get? proposals proposal-id)
    proposal
    (ok (and
      (>= block-height (get closes-at proposal))
      (> (get votes-for proposal) (get votes-against proposal))
    ))
    ERR-NOT-FOUND
  )
)
