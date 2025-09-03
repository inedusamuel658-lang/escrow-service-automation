;; Escrow Service Automation Contract
;; A secure transaction holding system for real estate, business acquisitions,
;; and large purchases with milestone-based release and dispute resolution

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-unauthorized (err u101))
(define-constant err-escrow-not-found (err u102))
(define-constant err-invalid-state (err u103))
(define-constant err-insufficient-funds (err u104))
(define-constant err-milestone-not-found (err u105))
(define-constant err-already-released (err u106))
(define-constant err-dispute-exists (err u107))
(define-constant err-invalid-milestone (err u108))

;; Data Variables
(define-data-var next-escrow-id uint u1)
(define-data-var dispute-timeout uint u1440) ;; 1440 blocks (~10 days)

;; Escrow States
(define-constant state-active u1)
(define-constant state-completed u2)
(define-constant state-disputed u3)
(define-constant state-cancelled u4)

;; Data Maps
(define-map escrows
  uint
  {
    buyer: principal,
    seller: principal,
    amount: uint,
    state: uint,
    created-at: uint,
    description: (string-ascii 256),
    dispute-resolver: (optional principal)
  }
)

(define-map milestones
  {escrow-id: uint, milestone-id: uint}
  {
    description: (string-ascii 256),
    amount: uint,
    completed: bool,
    released: bool,
    completion-block: (optional uint)
  }
)

(define-map escrow-milestones
  uint
  {milestone-count: uint}
)

(define-map disputes
  uint
  {
    initiated-by: principal,
    reason: (string-ascii 512),
    created-at: uint,
    resolved: bool,
    resolution: (optional (string-ascii 512))
  }
)

(define-map escrow-balances
  uint
  uint
)

;; Authorization Functions
(define-private (is-contract-owner)
  (is-eq tx-sender contract-owner)
)

(define-private (is-escrow-participant (escrow-id uint))
  (match (map-get? escrows escrow-id)
    escrow-data
    (or (is-eq tx-sender (get buyer escrow-data))
        (is-eq tx-sender (get seller escrow-data)))
    false
  )
)

(define-private (is-dispute-resolver (escrow-id uint))
  (match (map-get? escrows escrow-id)
    escrow-data
    (match (get dispute-resolver escrow-data)
      resolver (is-eq tx-sender resolver)
      false)
    false
  )
)

;; Public Functions

;; Create new escrow with milestones
(define-public (create-escrow (seller principal) (amount uint) (description (string-ascii 256))
                             (milestone-descriptions (list 10 (string-ascii 256)))
                             (milestone-amounts (list 10 uint))
                             (dispute-resolver (optional principal)))
  (let ((escrow-id (var-get next-escrow-id))
        (total-milestone-amount (fold + milestone-amounts u0)))
    ;; Validate total milestone amounts equal escrow amount
    (asserts! (is-eq amount total-milestone-amount) err-invalid-milestone)
    ;; Validate sufficient STX balance
    (asserts! (>= (stx-get-balance tx-sender) amount) err-insufficient-funds)
    ;; Transfer STX to contract
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    ;; Create escrow record
    (map-set escrows escrow-id
      {
        buyer: tx-sender,
        seller: seller,
        amount: amount,
        state: state-active,
        created-at: stacks-block-height,
        description: description,
        dispute-resolver: dispute-resolver
      }
    )
    ;; Set escrow balance
    (map-set escrow-balances escrow-id amount)
    ;; Create milestones
    (try! (create-milestones escrow-id milestone-descriptions milestone-amounts))
    ;; Update next escrow ID
    (var-set next-escrow-id (+ escrow-id u1))
    (ok escrow-id)
  )
)

;; Private function to create milestones
(define-private (create-milestones (escrow-id uint)
                                  (descriptions (list 10 (string-ascii 256)))
                                  (amounts (list 10 uint)))
  (let ((milestone-count (len descriptions)))
    (map-set escrow-milestones escrow-id {milestone-count: milestone-count})
    (try! (fold create-milestone-entry
               (zip descriptions amounts (generate-sequence milestone-count))
               (ok escrow-id)))
    (ok true)
  )
)

;; Helper to create individual milestone
(define-private (create-milestone-entry (data {description: (string-ascii 256), amount: uint, id: uint})
                                       (escrow-id-result (response uint uint)))
  (match escrow-id-result
    escrow-id
    (begin
      (map-set milestones
        {escrow-id: escrow-id, milestone-id: (get id data)}
        {
          description: (get description data),
          amount: (get amount data),
          completed: false,
          released: false,
          completion-block: none
        }
      )
      (ok escrow-id)
    )
    error-val (err error-val)
  )
)

;; Generate sequence helper
(define-private (generate-sequence (length uint))
  (if (is-eq length u1)
      (list u1)
      (if (is-eq length u2)
          (list u1 u2)
          (if (is-eq length u3)
              (list u1 u2 u3)
              (if (is-eq length u4)
                  (list u1 u2 u3 u4)
                  (if (is-eq length u5)
                      (list u1 u2 u3 u4 u5)
                      (list u1 u2 u3 u4 u5 u6 u7 u8 u9 u10)
                  )
              )
          )
      )
  )
)

;; Zip function helper
(define-private (zip (list-a (list 10 (string-ascii 256)))
                    (list-b (list 10 uint))
                    (list-c (list 10 uint)))
  (map combine-three list-a list-b list-c)
)

(define-private (combine-three (a (string-ascii 256)) (b uint) (c uint))
  {description: a, amount: b, id: c}
)

;; Complete milestone (seller only)
(define-public (complete-milestone (escrow-id uint) (milestone-id uint))
  (let ((escrow-data (unwrap! (map-get? escrows escrow-id) err-escrow-not-found))
        (milestone-key {escrow-id: escrow-id, milestone-id: milestone-id})
        (milestone-data (unwrap! (map-get? milestones milestone-key) err-milestone-not-found)))
    ;; Only seller can complete milestones
    (asserts! (is-eq tx-sender (get seller escrow-data)) err-unauthorized)
    ;; Escrow must be active
    (asserts! (is-eq (get state escrow-data) state-active) err-invalid-state)
    ;; Milestone must not be completed
    (asserts! (not (get completed milestone-data)) err-already-released)
    ;; Mark milestone as completed
    (map-set milestones milestone-key
      (merge milestone-data {
        completed: true,
        completion-block: (some stacks-block-height)
      })
    )
    (ok true)
  )
)

;; Release milestone payment (buyer only)
(define-public (release-milestone (escrow-id uint) (milestone-id uint))
  (let ((escrow-data (unwrap! (map-get? escrows escrow-id) err-escrow-not-found))
        (milestone-key {escrow-id: escrow-id, milestone-id: milestone-id})
        (milestone-data (unwrap! (map-get? milestones milestone-key) err-milestone-not-found))
        (current-balance (default-to u0 (map-get? escrow-balances escrow-id))))
    ;; Only buyer can release payments
    (asserts! (is-eq tx-sender (get buyer escrow-data)) err-unauthorized)
    ;; Escrow must be active
    (asserts! (is-eq (get state escrow-data) state-active) err-invalid-state)
    ;; Milestone must be completed
    (asserts! (get completed milestone-data) err-invalid-state)
    ;; Milestone must not be already released
    (asserts! (not (get released milestone-data)) err-already-released)
    ;; Ensure sufficient balance
    (asserts! (>= current-balance (get amount milestone-data)) err-insufficient-funds)
    ;; Transfer payment to seller
    (try! (as-contract (stx-transfer? (get amount milestone-data) tx-sender (get seller escrow-data))))
    ;; Mark milestone as released
    (map-set milestones milestone-key
      (merge milestone-data {released: true})
    )
    ;; Update escrow balance
    (map-set escrow-balances escrow-id (- current-balance (get amount milestone-data)))
    ;; Check if all milestones are completed and released
    (try! (check-escrow-completion escrow-id))
    (ok true)
  )
)

;; Check if escrow is fully completed
(define-private (check-escrow-completion (escrow-id uint))
  (let ((milestone-info (unwrap! (map-get? escrow-milestones escrow-id) err-escrow-not-found))
        (milestone-count (get milestone-count milestone-info))
        (current-balance (default-to u0 (map-get? escrow-balances escrow-id)))
        (all-released-result (fold check-milestone-released (generate-sequence milestone-count) {escrow-id: escrow-id, all-released: true})))
    (if (and (is-eq current-balance u0)
             (get all-released all-released-result))
        (begin
          (map-set escrows escrow-id
            (merge (unwrap-panic (map-get? escrows escrow-id)) {state: state-completed})
          )
          (ok true)
        )
        (ok false)
    )
  )
)

;; Helper to check if milestone is released
(define-private (check-milestone-released (milestone-id uint) (data {escrow-id: uint, all-released: bool}))
  (if (get all-released data)
      (let ((milestone-key {escrow-id: (get escrow-id data), milestone-id: milestone-id})
            (milestone-data (map-get? milestones milestone-key)))
        (match milestone-data
          milestone (merge data {all-released: (get released milestone)})
          (merge data {all-released: false})
        )
      )
      data
  )
)

;; Initiate dispute
(define-public (initiate-dispute (escrow-id uint) (reason (string-ascii 512)))
  (let ((escrow-data (unwrap! (map-get? escrows escrow-id) err-escrow-not-found)))
    ;; Only participants can initiate disputes
    (asserts! (is-escrow-participant escrow-id) err-unauthorized)
    ;; Escrow must be active
    (asserts! (is-eq (get state escrow-data) state-active) err-invalid-state)
    ;; No existing dispute
    (asserts! (is-none (map-get? disputes escrow-id)) err-dispute-exists)
    ;; Create dispute
    (map-set disputes escrow-id
      {
        initiated-by: tx-sender,
        reason: reason,
        created-at: stacks-block-height,
        resolved: false,
        resolution: none
      }
    )
    ;; Update escrow state
    (map-set escrows escrow-id
      (merge escrow-data {state: state-disputed})
    )
    (ok true)
  )
)

;; Resolve dispute (dispute resolver only)
(define-public (resolve-dispute (escrow-id uint) (resolution (string-ascii 512)) (refund-buyer bool))
  (let ((escrow-data (unwrap! (map-get? escrows escrow-id) err-escrow-not-found))
        (dispute-data (unwrap! (map-get? disputes escrow-id) err-escrow-not-found))
        (current-balance (default-to u0 (map-get? escrow-balances escrow-id))))
    ;; Only dispute resolver can resolve
    (asserts! (is-dispute-resolver escrow-id) err-unauthorized)
    ;; Dispute must exist and be unresolved
    (asserts! (not (get resolved dispute-data)) err-invalid-state)
    ;; Resolve dispute
    (map-set disputes escrow-id
      (merge dispute-data {
        resolved: true,
        resolution: (some resolution)
      })
    )
    ;; Handle refund or completion based on resolution
    (if refund-buyer
        (begin
          ;; Refund remaining balance to buyer
          (try! (as-contract (stx-transfer? current-balance tx-sender (get buyer escrow-data))))
          (map-set escrow-balances escrow-id u0)
          (map-set escrows escrow-id (merge escrow-data {state: state-cancelled}))
        )
        (begin
          ;; Release remaining balance to seller
          (try! (as-contract (stx-transfer? current-balance tx-sender (get seller escrow-data))))
          (map-set escrow-balances escrow-id u0)
          (map-set escrows escrow-id (merge escrow-data {state: state-completed}))
        )
    )
    (ok true)
  )
)

;; Cancel escrow (participants only, if no milestones completed)
(define-public (cancel-escrow (escrow-id uint))
  (let ((escrow-data (unwrap! (map-get? escrows escrow-id) err-escrow-not-found))
        (current-balance (default-to u0 (map-get? escrow-balances escrow-id))))
    ;; Only participants can cancel
    (asserts! (is-escrow-participant escrow-id) err-unauthorized)
    ;; Escrow must be active
    (asserts! (is-eq (get state escrow-data) state-active) err-invalid-state)
    ;; Check no milestones are completed
    (asserts! (check-no-milestones-completed escrow-id) err-invalid-state)
    ;; Refund buyer
    (try! (as-contract (stx-transfer? current-balance tx-sender (get buyer escrow-data))))
    ;; Update state
    (map-set escrows escrow-id (merge escrow-data {state: state-cancelled}))
    (map-set escrow-balances escrow-id u0)
    (ok true)
  )
)

;; Helper to check if no milestones are completed
(define-private (check-no-milestones-completed (escrow-id uint))
  (let ((milestone-info (unwrap! (map-get? escrow-milestones escrow-id) false))
        (milestone-count (get milestone-count milestone-info))
        (result (fold check-milestone-not-completed (generate-sequence milestone-count) {escrow-id: escrow-id, none-completed: true})))
    (get none-completed result)
  )
)

(define-private (check-milestone-not-completed (milestone-id uint) (data {escrow-id: uint, none-completed: bool}))
  (if (get none-completed data)
      (let ((milestone-key {escrow-id: (get escrow-id data), milestone-id: milestone-id})
            (milestone-data (map-get? milestones milestone-key)))
        (match milestone-data
          milestone (merge data {none-completed: (not (get completed milestone))})
          (merge data {none-completed: false})
        )
      )
      data
  )
)

;; Read-only functions

;; Get escrow details
(define-read-only (get-escrow (escrow-id uint))
  (map-get? escrows escrow-id)
)

;; Get milestone details
(define-read-only (get-milestone (escrow-id uint) (milestone-id uint))
  (map-get? milestones {escrow-id: escrow-id, milestone-id: milestone-id})
)

;; Get escrow balance
(define-read-only (get-escrow-balance (escrow-id uint))
  (default-to u0 (map-get? escrow-balances escrow-id))
)

;; Get dispute details
(define-read-only (get-dispute (escrow-id uint))
  (map-get? disputes escrow-id)
)

;; Get milestone count for escrow
(define-read-only (get-milestone-count (escrow-id uint))
  (get milestone-count (default-to {milestone-count: u0} (map-get? escrow-milestones escrow-id)))
)

;; Get next escrow ID
(define-read-only (get-next-escrow-id)
  (var-get next-escrow-id)
)


;; title: escrow-contract
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

