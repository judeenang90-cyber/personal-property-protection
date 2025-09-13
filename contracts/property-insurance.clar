;; Personal Property Protection Contract
;; A comprehensive platform for renters and homeowners to manage inventory documentation,
;; valuations, claim submission, and settlement processing for personal property insurance.

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u1))
(define-constant ERR_NOT_FOUND (err u2))
(define-constant ERR_INVALID_AMOUNT (err u3))
(define-constant ERR_CLAIM_ALREADY_EXISTS (err u4))
(define-constant ERR_CLAIM_NOT_PENDING (err u5))
(define-constant ERR_INSUFFICIENT_FUNDS (err u6))
(define-constant ERR_ITEM_NOT_FOUND (err u7))

;; Data Variables
(define-data-var next-item-id uint u1)
(define-data-var next-claim-id uint u1)
(define-data-var contract-balance uint u0)

;; Data Maps
;; Property inventory with documentation
(define-map property-items
  { item-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    category: (string-ascii 50),
    description: (string-ascii 500),
    purchase-date: uint,
    purchase-price: uint,
    current-value: uint,
    serial-number: (optional (string-ascii 100)),
    documentation-hash: (string-ascii 64),
    is-active: bool
  }
)

;; Insurance claims
(define-map insurance-claims
  { claim-id: uint }
  {
    claimant: principal,
    item-id: uint,
    claim-amount: uint,
    incident-date: uint,
    incident-type: (string-ascii 50),
    description: (string-ascii 500),
    evidence-hash: (string-ascii 64),
    status: (string-ascii 20),
    created-at: uint,
    settled-at: (optional uint),
    settlement-amount: (optional uint)
  }
)

;; User portfolios
(define-map user-portfolios
  { user: principal }
  {
    total-items: uint,
    total-value: uint,
    active-claims: uint,
    total-claims-filed: uint,
    total-settlements: uint
  }
)

;; Property valuations by authorized appraisers
(define-map property-valuations
  { item-id: uint, appraiser: principal }
  {
    valuation: uint,
    valuation-date: uint,
    notes: (string-ascii 300),
    is-certified: bool
  }
)

;; Authorized appraisers
(define-map authorized-appraisers
  { appraiser: principal }
  { is-authorized: bool, specialization: (string-ascii 100) }
)

;; Read-only functions
(define-read-only (get-property-item (item-id uint))
  (map-get? property-items { item-id: item-id })
)

(define-read-only (get-insurance-claim (claim-id uint))
  (map-get? insurance-claims { claim-id: claim-id })
)

(define-read-only (get-user-portfolio (user principal))
  (map-get? user-portfolios { user: user })
)

(define-read-only (get-property-valuation (item-id uint) (appraiser principal))
  (map-get? property-valuations { item-id: item-id, appraiser: appraiser })
)

(define-read-only (is-authorized-appraiser (appraiser principal))
  (default-to false (get is-authorized (map-get? authorized-appraisers { appraiser: appraiser })))
)

(define-read-only (get-next-item-id)
  (var-get next-item-id)
)

(define-read-only (get-next-claim-id)
  (var-get next-claim-id)
)

(define-read-only (get-contract-balance)
  (var-get contract-balance)
)

;; Public functions

;; Add a new property item to inventory
(define-public (add-property-item
    (name (string-ascii 100))
    (category (string-ascii 50))
    (description (string-ascii 500))
    (purchase-date uint)
    (purchase-price uint)
    (current-value uint)
    (serial-number (optional (string-ascii 100)))
    (documentation-hash (string-ascii 64))
  )
  (let
    (
      (item-id (var-get next-item-id))
      (user tx-sender)
    )
    ;; Add the property item
    (map-set property-items
      { item-id: item-id }
      {
        owner: user,
        name: name,
        category: category,
        description: description,
        purchase-date: purchase-date,
        purchase-price: purchase-price,
        current-value: current-value,
        serial-number: serial-number,
        documentation-hash: documentation-hash,
        is-active: true
      }
    )
    
    ;; Update user portfolio
    (let
      (
        (current-portfolio (default-to 
          { total-items: u0, total-value: u0, active-claims: u0, total-claims-filed: u0, total-settlements: u0 }
          (map-get? user-portfolios { user: user })
        ))
      )
      (map-set user-portfolios
        { user: user }
        {
          total-items: (+ (get total-items current-portfolio) u1),
          total-value: (+ (get total-value current-portfolio) current-value),
          active-claims: (get active-claims current-portfolio),
          total-claims-filed: (get total-claims-filed current-portfolio),
          total-settlements: (get total-settlements current-portfolio)
        }
      )
    )
    
    ;; Increment next item ID
    (var-set next-item-id (+ item-id u1))
    
    (ok item-id)
  )
)

;; Update property item value
(define-public (update-property-value (item-id uint) (new-value uint))
  (let
    (
      (item-data (unwrap! (map-get? property-items { item-id: item-id }) ERR_ITEM_NOT_FOUND))
    )
    (if (is-eq (get owner item-data) tx-sender)
      (begin
        (map-set property-items
          { item-id: item-id }
          (merge item-data { current-value: new-value })
        )
        ;; Update user portfolio total value
        (let
          (
            (user tx-sender)
            (value-difference (if (> new-value (get current-value item-data))
              (- new-value (get current-value item-data))
              (- (get current-value item-data) new-value)
            ))
            (current-portfolio (unwrap! (map-get? user-portfolios { user: user }) ERR_NOT_FOUND))
          )
          (map-set user-portfolios
            { user: user }
            (merge current-portfolio
              {
                total-value: (if (> new-value (get current-value item-data))
                  (+ (get total-value current-portfolio) value-difference)
                  (- (get total-value current-portfolio) value-difference)
                )
              }
            )
          )
        )
        (ok true)
      )
      ERR_UNAUTHORIZED
    )
  )
)

;; Submit insurance claim
(define-public (submit-claim
    (item-id uint)
    (claim-amount uint)
    (incident-date uint)
    (incident-type (string-ascii 50))
    (description (string-ascii 500))
    (evidence-hash (string-ascii 64))
  )
  (let
    (
      (claim-id (var-get next-claim-id))
      (item-data (unwrap! (map-get? property-items { item-id: item-id }) ERR_ITEM_NOT_FOUND))
      (user tx-sender)
    )
    ;; Verify user owns the item
    (asserts! (is-eq (get owner item-data) user) ERR_UNAUTHORIZED)
    (asserts! (> claim-amount u0) ERR_INVALID_AMOUNT)
    
    ;; Create the claim
    (map-set insurance-claims
      { claim-id: claim-id }
      {
        claimant: user,
        item-id: item-id,
        claim-amount: claim-amount,
        incident-date: incident-date,
        incident-type: incident-type,
        description: description,
        evidence-hash: evidence-hash,
        status: "pending",
        created-at: stacks-block-height,
        settled-at: none,
        settlement-amount: none
      }
    )
    
    ;; Update user portfolio
    (let
      (
        (current-portfolio (unwrap! (map-get? user-portfolios { user: user }) ERR_NOT_FOUND))
      )
      (map-set user-portfolios
        { user: user }
        (merge current-portfolio
          {
            active-claims: (+ (get active-claims current-portfolio) u1),
            total-claims-filed: (+ (get total-claims-filed current-portfolio) u1)
          }
        )
      )
    )
    
    ;; Increment next claim ID
    (var-set next-claim-id (+ claim-id u1))
    
    (ok claim-id)
  )
)

;; Process claim settlement (only contract owner)
(define-public (settle-claim (claim-id uint) (settlement-amount uint) (approved bool))
  (let
    (
      (claim-data (unwrap! (map-get? insurance-claims { claim-id: claim-id }) ERR_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status claim-data) "pending") ERR_CLAIM_NOT_PENDING)
    
    (if approved
      (begin
        ;; Approve and settle claim
        (asserts! (>= (var-get contract-balance) settlement-amount) ERR_INSUFFICIENT_FUNDS)
        
        (map-set insurance-claims
          { claim-id: claim-id }
          (merge claim-data
            {
              status: "approved",
              settled-at: (some stacks-block-height),
              settlement-amount: (some settlement-amount)
            }
          )
        )
        
        ;; Deduct from contract balance
        (var-set contract-balance (- (var-get contract-balance) settlement-amount))
        
        ;; Update claimant portfolio
        (let
          (
            (claimant (get claimant claim-data))
            (current-portfolio (unwrap! (map-get? user-portfolios { user: claimant }) ERR_NOT_FOUND))
          )
          (map-set user-portfolios
            { user: claimant }
            (merge current-portfolio
              {
                active-claims: (- (get active-claims current-portfolio) u1),
                total-settlements: (+ (get total-settlements current-portfolio) settlement-amount)
              }
            )
          )
        )
        
        ;; Transfer settlement to claimant
        (try! (stx-transfer? settlement-amount tx-sender (get claimant claim-data)))
        (ok settlement-amount)
      )
      (begin
        ;; Reject claim
        (map-set insurance-claims
          { claim-id: claim-id }
          (merge claim-data
            {
              status: "rejected",
              settled-at: (some stacks-block-height),
              settlement-amount: (some u0)
            }
          )
        )
        
        ;; Update claimant portfolio
        (let
          (
            (claimant (get claimant claim-data))
            (current-portfolio (unwrap! (map-get? user-portfolios { user: claimant }) ERR_NOT_FOUND))
          )
          (map-set user-portfolios
            { user: claimant }
            (merge current-portfolio
              {
                active-claims: (- (get active-claims current-portfolio) u1)
              }
            )
          )
        )
        
        (ok u0)
      )
    )
  )
)

;; Add funds to contract for settlements
(define-public (add-contract-funds (amount uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (var-set contract-balance (+ (var-get contract-balance) amount))
    (ok amount)
  )
)

;; Authorize appraiser (only contract owner)
(define-public (authorize-appraiser (appraiser principal) (specialization (string-ascii 100)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (map-set authorized-appraisers
      { appraiser: appraiser }
      { is-authorized: true, specialization: specialization }
    )
    (ok true)
  )
)

;; Submit property valuation (only authorized appraisers)
(define-public (submit-valuation
    (item-id uint)
    (valuation uint)
    (notes (string-ascii 300))
    (is-certified bool)
  )
  (let
    (
      (item-data (unwrap! (map-get? property-items { item-id: item-id }) ERR_ITEM_NOT_FOUND))
    )
    (asserts! (is-authorized-appraiser tx-sender) ERR_UNAUTHORIZED)
    (asserts! (> valuation u0) ERR_INVALID_AMOUNT)
    
    (map-set property-valuations
      { item-id: item-id, appraiser: tx-sender }
      {
        valuation: valuation,
        valuation-date: stacks-block-height,
        notes: notes,
        is-certified: is-certified
      }
    )
    
    (ok true)
  )
)

;; Deactivate property item
(define-public (deactivate-property-item (item-id uint))
  (let
    (
      (item-data (unwrap! (map-get? property-items { item-id: item-id }) ERR_ITEM_NOT_FOUND))
    )
    (if (is-eq (get owner item-data) tx-sender)
      (begin
        (map-set property-items
          { item-id: item-id }
          (merge item-data { is-active: false })
        )
        (ok true)
      )
      ERR_UNAUTHORIZED
    )
  )
)


;; title: property-insurance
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

