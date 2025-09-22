
;; title: MarketScrow
;; version: 1.0.0
;; summary: Escrow system for e-commerce marketplace transactions
;; description: A smart contract that provides secure escrow services for marketplace transactions,
;;              protecting both buyers and sellers by holding funds until conditions are met.

;; Error codes
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-ESCROW-NOT-FOUND (err u101))
(define-constant ERR-INVALID-STATE (err u102))
(define-constant ERR-INSUFFICIENT-FUNDS (err u103))
(define-constant ERR-ALREADY-EXISTS (err u104))
(define-constant ERR-INVALID-AMOUNT (err u105))
(define-constant ERR-EXPIRED (err u106))
(define-constant ERR-NOT-EXPIRED (err u107))

;; Escrow states
(define-constant STATE-CREATED u0)
(define-constant STATE-FUNDED u1)
(define-constant STATE-COMPLETED u2)
(define-constant STATE-CANCELLED u3)
(define-constant STATE-DISPUTED u4)

;; Contract owner
(define-data-var contract-owner principal tx-sender)

;; Fee percentage (in basis points, e.g., 250 = 2.5%)
(define-data-var fee-rate uint u250)

;; Escrow counter for unique IDs
(define-data-var escrow-counter uint u0)

;; Escrow data structure
(define-map escrows
  { escrow-id: uint }
  {
    buyer: principal,
    seller: principal,
    arbiter: (optional principal),
    amount: uint,
    fee: uint,
    state: uint,
    created-at: uint,
    expires-at: uint,
    description: (string-ascii 256)
  }
)

;; Arbiter registration
(define-map arbiters
  { arbiter: principal }
  { active: bool }
)

;; Events
(define-data-var last-escrow-id uint u0)

;; Private helper functions

(define-private (is-contract-owner (caller principal))
  (is-eq caller (var-get contract-owner))
)

(define-private (calculate-fee (amount uint))
  (/ (* amount (var-get fee-rate)) u10000)
)

(define-private (is-escrow-expired (escrow-id uint))
  (match (map-get? escrows { escrow-id: escrow-id })
    escrow-data
    (> block-height (get expires-at escrow-data))
    false
  )
)

;; Read-only functions

(define-read-only (get-escrow (escrow-id uint))
  (map-get? escrows { escrow-id: escrow-id })
)

(define-read-only (get-contract-owner)
  (var-get contract-owner)
)

(define-read-only (get-fee-rate)
  (var-get fee-rate)
)

(define-read-only (get-escrow-counter)
  (var-get escrow-counter)
)

(define-read-only (is-arbiter (arbiter principal))
  (default-to false (get active (map-get? arbiters { arbiter: arbiter })))
)

(define-read-only (calculate-total-cost (amount uint))
  (let ((fee (calculate-fee amount)))
    (+ amount fee)
  )
)

;; Public functions

;; Initialize or update contract owner
(define-public (set-contract-owner (new-owner principal))
  (begin
    (asserts! (is-contract-owner tx-sender) ERR-NOT-AUTHORIZED)
    (var-set contract-owner new-owner)
    (ok true)
  )
)

;; Set fee rate (only contract owner)
(define-public (set-fee-rate (new-rate uint))
  (begin
    (asserts! (is-contract-owner tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (<= new-rate u1000) ERR-INVALID-AMOUNT) ;; Max 10%
    (var-set fee-rate new-rate)
    (ok true)
  )
)

;; Register as an arbiter
(define-public (register-arbiter)
  (begin
    (map-set arbiters { arbiter: tx-sender } { active: true })
    (ok true)
  )
)

;; Deactivate arbiter status
(define-public (deactivate-arbiter)
  (begin
    (map-set arbiters { arbiter: tx-sender } { active: false })
    (ok true)
  )
)

;; Create a new escrow
(define-public (create-escrow
  (seller principal)
  (amount uint)
  (expires-in-blocks uint)
  (description (string-ascii 256))
  (arbiter (optional principal))
)
  (let (
    (escrow-id (+ (var-get escrow-counter) u1))
    (fee (calculate-fee amount))
    (expires-at (+ block-height expires-in-blocks))
  )
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (asserts! (> expires-in-blocks u0) ERR-INVALID-AMOUNT)
    (asserts! (not (is-eq tx-sender seller)) ERR-NOT-AUTHORIZED)

    ;; Check if arbiter is valid (if provided)
    (match arbiter
      arbiter-principal (asserts! (is-arbiter arbiter-principal) ERR-NOT-AUTHORIZED)
      true
    )

    ;; Create escrow record
    (map-set escrows
      { escrow-id: escrow-id }
      {
        buyer: tx-sender,
        seller: seller,
        arbiter: arbiter,
        amount: amount,
        fee: fee,
        state: STATE-CREATED,
        created-at: block-height,
        expires-at: expires-at,
        description: description
      }
    )

    (var-set escrow-counter escrow-id)
    (var-set last-escrow-id escrow-id)
    (ok escrow-id)
  )
)

;; Fund the escrow (buyer sends STX)
(define-public (fund-escrow (escrow-id uint))
  (let (
    (escrow-data (unwrap! (map-get? escrows { escrow-id: escrow-id }) ERR-ESCROW-NOT-FOUND))
    (total-amount (+ (get amount escrow-data) (get fee escrow-data)))
  )
    (asserts! (is-eq tx-sender (get buyer escrow-data)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get state escrow-data) STATE-CREATED) ERR-INVALID-STATE)
    (asserts! (not (is-escrow-expired escrow-id)) ERR-EXPIRED)

    ;; Transfer STX to contract
    (try! (stx-transfer? total-amount tx-sender (as-contract tx-sender)))

    ;; Update escrow state
    (map-set escrows
      { escrow-id: escrow-id }
      (merge escrow-data { state: STATE-FUNDED })
    )

    (ok true)
  )
)

;; Complete the escrow (release funds to seller)
(define-public (complete-escrow (escrow-id uint))
  (let (
    (escrow-data (unwrap! (map-get? escrows { escrow-id: escrow-id }) ERR-ESCROW-NOT-FOUND))
  )
    (asserts! (is-eq tx-sender (get buyer escrow-data)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get state escrow-data) STATE-FUNDED) ERR-INVALID-STATE)

    ;; Transfer amount to seller and fee to contract owner
    (try! (as-contract (stx-transfer? (get amount escrow-data) tx-sender (get seller escrow-data))))
    (try! (as-contract (stx-transfer? (get fee escrow-data) tx-sender (var-get contract-owner))))

    ;; Update escrow state
    (map-set escrows
      { escrow-id: escrow-id }
      (merge escrow-data { state: STATE-COMPLETED })
    )

    (ok true)
  )
)

;; Cancel escrow (return funds to buyer)
(define-public (cancel-escrow (escrow-id uint))
  (let (
    (escrow-data (unwrap! (map-get? escrows { escrow-id: escrow-id }) ERR-ESCROW-NOT-FOUND))
    (total-amount (+ (get amount escrow-data) (get fee escrow-data)))
  )
    ;; Only buyer or seller can cancel, or if expired
    (asserts!
      (or
        (is-eq tx-sender (get buyer escrow-data))
        (is-eq tx-sender (get seller escrow-data))
        (is-escrow-expired escrow-id)
      )
      ERR-NOT-AUTHORIZED
    )

    (asserts!
      (or
        (is-eq (get state escrow-data) STATE-CREATED)
        (is-eq (get state escrow-data) STATE-FUNDED)
      )
      ERR-INVALID-STATE
    )

    ;; If funded, return money to buyer
    (if (is-eq (get state escrow-data) STATE-FUNDED)
      (try! (as-contract (stx-transfer? total-amount tx-sender (get buyer escrow-data))))
      true
    )

    ;; Update escrow state
    (map-set escrows
      { escrow-id: escrow-id }
      (merge escrow-data { state: STATE-CANCELLED })
    )

    (ok true)
  )
)

;; Dispute escrow (mark for arbitration)
(define-public (dispute-escrow (escrow-id uint))
  (let (
    (escrow-data (unwrap! (map-get? escrows { escrow-id: escrow-id }) ERR-ESCROW-NOT-FOUND))
  )
    (asserts!
      (or
        (is-eq tx-sender (get buyer escrow-data))
        (is-eq tx-sender (get seller escrow-data))
      )
      ERR-NOT-AUTHORIZED
    )
    (asserts! (is-eq (get state escrow-data) STATE-FUNDED) ERR-INVALID-STATE)
    (asserts! (is-some (get arbiter escrow-data)) ERR-NOT-AUTHORIZED)

    ;; Update escrow state
    (map-set escrows
      { escrow-id: escrow-id }
      (merge escrow-data { state: STATE-DISPUTED })
    )

    (ok true)
  )
)

;; Resolve dispute (arbiter decides)
(define-public (resolve-dispute (escrow-id uint) (award-to-buyer bool))
  (let (
    (escrow-data (unwrap! (map-get? escrows { escrow-id: escrow-id }) ERR-ESCROW-NOT-FOUND))
    (total-amount (+ (get amount escrow-data) (get fee escrow-data)))
  )
    (asserts!
      (is-eq (some tx-sender) (get arbiter escrow-data))
      ERR-NOT-AUTHORIZED
    )
    (asserts! (is-eq (get state escrow-data) STATE-DISPUTED) ERR-INVALID-STATE)

    ;; Award funds based on arbiter's decision
    (if award-to-buyer
      (try! (as-contract (stx-transfer? (get amount escrow-data) tx-sender (get buyer escrow-data))))
      (try! (as-contract (stx-transfer? (get amount escrow-data) tx-sender (get seller escrow-data))))
    )

    ;; Send fee to contract owner
    (try! (as-contract (stx-transfer? (get fee escrow-data) tx-sender (var-get contract-owner))))

    ;; Update escrow state
    (map-set escrows
      { escrow-id: escrow-id }
      (merge escrow-data { state: STATE-COMPLETED })
    )

    (ok true)
  )
)

;; Emergency function for contract owner to withdraw stuck funds
(define-public (emergency-withdraw (escrow-id uint))
  (let (
    (escrow-data (unwrap! (map-get? escrows { escrow-id: escrow-id }) ERR-ESCROW-NOT-FOUND))
    (total-amount (+ (get amount escrow-data) (get fee escrow-data)))
  )
    (asserts! (is-contract-owner tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-escrow-expired escrow-id) ERR-NOT-EXPIRED)
    (asserts! (is-eq (get state escrow-data) STATE-FUNDED) ERR-INVALID-STATE)

    ;; Return funds to buyer
    (try! (as-contract (stx-transfer? total-amount tx-sender (get buyer escrow-data))))

    ;; Update escrow state
    (map-set escrows
      { escrow-id: escrow-id }
      (merge escrow-data { state: STATE-CANCELLED })
    )

    (ok true)
  )
)
