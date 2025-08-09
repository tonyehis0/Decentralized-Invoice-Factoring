;; Decentralized Invoice Factoring Smart Contract
;; Allows businesses to sell invoices to investors for immediate liquidity

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-insufficient-funds (err u103))
(define-constant err-invalid-amount (err u104))
(define-constant err-invoice-expired (err u105))
(define-constant err-already-funded (err u106))
(define-constant err-not-funded (err u107))
(define-constant err-payment-failed (err u108))
(define-constant err-invalid-status (err u109))
(define-constant err-invalid-timestamp (err u110))

;; Data Variables
(define-data-var next-invoice-id uint u1)
(define-data-var platform-fee-rate uint u250) ;; 2.5% in basis points
(define-data-var min-funding-threshold uint u1000000) ;; 1 STX minimum
(define-data-var contract-start-time uint u1704067200) ;; Unix timestamp for contract deployment

;; Invoice Status Enum
(define-constant status-pending u0)
(define-constant status-funded u1)
(define-constant status-paid u2)
(define-constant status-defaulted u3)

;; Data Maps
(define-map invoices
  { invoice-id: uint }
  {
    issuer: principal,
    debtor: principal,
    amount: uint,
    discount-rate: uint, ;; basis points (e.g., 500 = 5%)
    due-timestamp: uint, ;; Unix timestamp
    description: (string-ascii 256),
    status: uint,
    funded-amount: uint,
    investor: (optional principal),
    created-timestamp: uint,
    funded-timestamp: (optional uint)
  })

(define-map investor-balances
  { investor: principal }
  { balance: uint })

(define-map user-invoices
  { user: principal, invoice-id: uint }
  { exists: bool })

;; Time tracking for validation
(define-map time-validators
  { validator: principal }
  { last-update: uint, is-active: bool })

(define-map contract-timestamps
  { action: (string-ascii 32) }
  { timestamp: uint })

;; Read-only functions

(define-read-only (get-invoice (invoice-id uint))
  (map-get? invoices { invoice-id: invoice-id }))

(define-read-only (get-investor-balance (investor principal))
  (default-to u0 (get balance (map-get? investor-balances { investor: investor }))))

(define-read-only (get-platform-fee-rate)
  (var-get platform-fee-rate))

(define-read-only (get-next-invoice-id)
  (var-get next-invoice-id))

(define-read-only (get-contract-start-time)
  (var-get contract-start-time))

(define-read-only (calculate-funding-amount (invoice-amount uint) (discount-rate uint))
  (let ((discount (/ (* invoice-amount discount-rate) u10000)))
    (- invoice-amount discount)))

(define-read-only (calculate-platform-fee (amount uint))
  (/ (* amount (var-get platform-fee-rate)) u10000))

(define-read-only (is-valid-timestamp (timestamp uint))
  (and 
    (>= timestamp (var-get contract-start-time))
    (<= timestamp (+ (var-get contract-start-time) u3153600000)))) ;; Within 100 years

(define-read-only (get-stored-timestamp (action (string-ascii 32)))
  (get timestamp (map-get? contract-timestamps { action: action })))

;; Public functions for timestamp management

;; Update current timestamp (callable by anyone, but with validation)
(define-public (update-timestamp (current-timestamp uint))
  (let ((last-timestamp (default-to u0 (get-stored-timestamp "current"))))
    (asserts! (is-valid-timestamp current-timestamp) err-invalid-timestamp)
    (asserts! (>= current-timestamp last-timestamp) err-invalid-timestamp)
    
    (map-set contract-timestamps
      { action: "current" }
      { timestamp: current-timestamp })
    
    (ok current-timestamp)))

;; Get current stored timestamp
(define-read-only (get-current-timestamp)
  (default-to (var-get contract-start-time) (get-stored-timestamp "current")))

;; Check if invoice is expired based on stored timestamp
(define-read-only (is-invoice-expired (invoice-id uint))
  (match (get-invoice invoice-id)
    invoice (> (get-current-timestamp) (get due-timestamp invoice))
    false))

;; Public functions

;; Create a new invoice for factoring
(define-public (create-invoice 
    (debtor principal)
    (amount uint)
    (discount-rate uint)
    (due-timestamp uint)
    (description (string-ascii 256))
    (current-timestamp uint))
  (let ((invoice-id (var-get next-invoice-id)))
    (asserts! (> amount u0) err-invalid-amount)
    (asserts! (< discount-rate u10000) err-invalid-amount) ;; Max 100%
    (asserts! (is-valid-timestamp due-timestamp) err-invalid-timestamp)
    (asserts! (is-valid-timestamp current-timestamp) err-invalid-timestamp)
    (asserts! (> due-timestamp current-timestamp) err-invoice-expired)
    
    ;; Update current timestamp
    (try! (update-timestamp current-timestamp))
    
    (map-set invoices
      { invoice-id: invoice-id }
      {
        issuer: tx-sender,
        debtor: debtor,
        amount: amount,
        discount-rate: discount-rate,
        due-timestamp: due-timestamp,
        description: description,
        status: status-pending,
        funded-amount: u0,
        investor: none,
        created-timestamp: current-timestamp,
        funded-timestamp: none
      })
    
    (map-set user-invoices
      { user: tx-sender, invoice-id: invoice-id }
      { exists: true })
    
    (var-set next-invoice-id (+ invoice-id u1))
    (ok invoice-id)))

;; Fund an invoice (investor purchases the invoice)
(define-public (fund-invoice (invoice-id uint) (current-timestamp uint))
  (let ((invoice (unwrap! (get-invoice invoice-id) err-not-found))
        (funding-amount (calculate-funding-amount (get amount invoice) (get discount-rate invoice)))
        (platform-fee (calculate-platform-fee funding-amount)))
    
    (asserts! (is-eq (get status invoice) status-pending) err-invalid-status)
    (asserts! (is-valid-timestamp current-timestamp) err-invalid-timestamp)
    
    ;; Update current timestamp
    (try! (update-timestamp current-timestamp))
    
    (asserts! (<= current-timestamp (get due-timestamp invoice)) err-invoice-expired)
    (asserts! (>= funding-amount (var-get min-funding-threshold)) err-insufficient-funds)
    
    ;; Transfer funding amount to issuer
    (try! (stx-transfer? funding-amount tx-sender (get issuer invoice)))
    
    ;; Transfer platform fee to contract owner
    (try! (stx-transfer? platform-fee tx-sender contract-owner))
    
    ;; Update invoice status
    (map-set invoices
      { invoice-id: invoice-id }
      (merge invoice {
        status: status-funded,
        funded-amount: funding-amount,
        investor: (some tx-sender),
        funded-timestamp: (some current-timestamp)
      }))
    
    (ok true)))

;; Pay invoice (debtor pays the full amount to investor)
(define-public (pay-invoice (invoice-id uint) (current-timestamp uint))
  (let ((invoice (unwrap! (get-invoice invoice-id) err-not-found)))
    
    (asserts! (is-eq (get status invoice) status-funded) err-not-funded)
    (asserts! (is-eq tx-sender (get debtor invoice)) err-unauthorized)
    (asserts! (is-valid-timestamp current-timestamp) err-invalid-timestamp)
    
    ;; Update current timestamp
    (try! (update-timestamp current-timestamp))
    
    (match (get investor invoice)
      investor-addr (begin
        ;; Transfer payment to investor
        (try! (stx-transfer? (get amount invoice) tx-sender investor-addr))
        
        ;; Update invoice status
        (map-set invoices
          { invoice-id: invoice-id }
          (merge invoice { status: status-paid }))
        
        (ok true))
      err-not-found)))

;; Mark invoice as defaulted (only contract owner can do this)
(define-public (mark-defaulted (invoice-id uint) (current-timestamp uint))
  (let ((invoice (unwrap! (get-invoice invoice-id) err-not-found)))
    
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-eq (get status invoice) status-funded) err-invalid-status)
    (asserts! (is-valid-timestamp current-timestamp) err-invalid-timestamp)
    
    ;; Update current timestamp
    (try! (update-timestamp current-timestamp))
    
    (asserts! (> current-timestamp (get due-timestamp invoice)) err-invoice-expired)
    
    (map-set invoices
      { invoice-id: invoice-id }
      (merge invoice { status: status-defaulted }))
    
    (ok true)))

;; Withdraw funds for invoice issuer (if not funded after expiry)
(define-public (withdraw-unfunded-invoice (invoice-id uint) (current-timestamp uint))
  (let ((invoice (unwrap! (get-invoice invoice-id) err-not-found)))
    
    (asserts! (is-eq tx-sender (get issuer invoice)) err-unauthorized)
    (asserts! (is-eq (get status invoice) status-pending) err-invalid-status)
    (asserts! (is-valid-timestamp current-timestamp) err-invalid-timestamp)
    
    ;; Update current timestamp
    (try! (update-timestamp current-timestamp))
    
    (asserts! (> current-timestamp (get due-timestamp invoice)) err-invoice-expired)
    
    ;; Mark as expired/withdrawn by changing status
    (map-set invoices
      { invoice-id: invoice-id }
      (merge invoice { status: status-defaulted }))
    
    (ok true)))

;; Update platform fee rate (owner only)
(define-public (set-platform-fee-rate (new-rate uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-rate u1000) err-invalid-amount) ;; Max 10%
    (var-set platform-fee-rate new-rate)
    (ok true)))

;; Update minimum funding threshold (owner only)
(define-public (set-min-funding-threshold (new-threshold uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set min-funding-threshold new-threshold)
    (ok true)))

;; Set contract start time (owner only, for initialization)
(define-public (set-contract-start-time (timestamp uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-valid-timestamp timestamp) err-invalid-timestamp)
    (var-set contract-start-time timestamp)
    (ok true)))

;; Get invoice list for a user
(define-read-only (get-user-invoice-exists (user principal) (invoice-id uint))
  (default-to false (get exists (map-get? user-invoices { user: user, invoice-id: invoice-id }))))

;; Emergency pause function (owner only) - sets funding threshold very high
(define-public (emergency-pause)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set min-funding-threshold u340282366920938463463374607431768211455) ;; Max uint
    (ok true)))

;; Resume normal operations (owner only)
(define-public (resume-operations)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set min-funding-threshold u1000000) ;; Reset to 1 STX
    (ok true)))

;; Helper function to check if user is authorized for invoice
(define-read-only (is-authorized-for-invoice (user principal) (invoice-id uint))
  (match (get-invoice invoice-id)
    invoice (or 
      (is-eq user (get issuer invoice))
      (is-eq user (get debtor invoice))
      (match (get investor invoice)
        inv (is-eq user inv)
        false))
    false))

;; Get invoice details with authorization check
(define-read-only (get-authorized-invoice (invoice-id uint))
  (if (is-authorized-for-invoice tx-sender invoice-id)
    (get-invoice invoice-id)
    none))

;; Batch create invoices (for efficiency)
(define-public (batch-create-invoices 
    (invoices-data (list 10 {
      debtor: principal,
      amount: uint,
      discount-rate: uint,
      due-timestamp: uint,
      description: (string-ascii 256)
    }))
    (current-timestamp uint))
  (begin
    ;; Update timestamp first
    (try! (update-timestamp current-timestamp))
    (ok (map create-single-invoice-with-timestamp 
         (map add-timestamp-to-invoice invoices-data)))))

(define-private (add-timestamp-to-invoice (invoice-data {
    debtor: principal,
    amount: uint,
    discount-rate: uint,
    due-timestamp: uint,
    description: (string-ascii 256)
  }))
  (merge invoice-data { current-timestamp: (get-current-timestamp) }))

(define-private (create-single-invoice-with-timestamp (invoice-data {
    debtor: principal,
    amount: uint,
    discount-rate: uint,
    due-timestamp: uint,
    description: (string-ascii 256),
    current-timestamp: uint
  }))
  (let ((invoice-id (var-get next-invoice-id)))
    (map-set invoices
      { invoice-id: invoice-id }
      {
        issuer: tx-sender,
        debtor: (get debtor invoice-data),
        amount: (get amount invoice-data),
        discount-rate: (get discount-rate invoice-data),
        due-timestamp: (get due-timestamp invoice-data),
        description: (get description invoice-data),
        status: status-pending,
        funded-amount: u0,
        investor: none,
        created-timestamp: (get current-timestamp invoice-data),
        funded-timestamp: none
      })
    
    (map-set user-invoices
      { user: tx-sender, invoice-id: invoice-id }
      { exists: true })
    
    (var-set next-invoice-id (+ invoice-id u1))
    invoice-id))

;; Utility function to get days between timestamps
(define-read-only (days-between-timestamps (start-timestamp uint) (end-timestamp uint))
  (if (>= end-timestamp start-timestamp)
    (/ (- end-timestamp start-timestamp) u86400) ;; 86400 seconds in a day
    u0))

;; Get invoice age in days
(define-read-only (get-invoice-age-days (invoice-id uint))
  (match (get-invoice invoice-id)
    invoice (days-between-timestamps 
             (get created-timestamp invoice) 
             (get-current-timestamp))
    u0))

;; Check if invoice will expire within specified days
(define-read-only (expires-within-days (invoice-id uint) (days uint))
  (match (get-invoice invoice-id)
    invoice (let ((seconds-until-expiry (- (get due-timestamp invoice) (get-current-timestamp))))
              (and (> seconds-until-expiry u0)
                   (<= seconds-until-expiry (* days u86400))))
    false))

;; Contract initialization
(begin
  (var-set next-invoice-id u1)
  (var-set platform-fee-rate u250) ;; 2.5%
  (var-set min-funding-threshold u1000000) ;; 1 STX
  (var-set contract-start-time u1704067200)) ;; Default start time