;; title: consultancy_service_billing
;; version: 1.0.0
;; summary: Smart contract for Consultancy Service Billing

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-INVALID-AMOUNT (err u400))
(define-constant ERR-INVOICE-PAID (err u402))
(define-constant ERR-INVOICE-OVERDUE (err u403))
(define-constant ERR-INSUFFICIENT-BALANCE (err u405))

(define-data-var next-invoice-id uint u1)
(define-data-var total-revenue uint u0)
(define-data-var contract-active bool true)

(define-map consultants
  { consultant-address: principal }
  { 
    name: (string-ascii 256),
    hourly-rate: uint,
    total-billed: uint,
    is-active: bool,
    registration-block: uint
  }
)

(define-map invoices
  { invoice-id: uint }
  {
    consultant: principal,
    client: principal,
    amount: uint,
    hours-billed: uint,
    status: (string-ascii 20),
    due-block: uint,
    created-block: uint,
    paid-block: uint
  }
)

(define-map client-payments
  { client-address: principal }
  {
    total-paid: uint,
    total-owed: uint,
    last-payment-block: uint
  }
)

(define-read-only (get-consultant (consultant-address principal))
  (map-get? consultants { consultant-address: consultant-address })
)

(define-read-only (get-invoice (invoice-id uint))
  (map-get? invoices { invoice-id: invoice-id })
)

(define-read-only (get-client-balance (client-address principal))
  (map-get? client-payments { client-address: client-address })
)

(define-read-only (get-next-invoice-id)
  (var-get next-invoice-id)
)

(define-read-only (get-total-revenue)
  (var-get total-revenue)
)

(define-read-only (calculate-invoice-status (invoice-id uint))
  (match (map-get? invoices { invoice-id: invoice-id })
    invoice-data
      (let
        (
          (current-block burn-block-height)
          (due-block (get due-block invoice-data))
          (status (get status invoice-data))
        )
        (if (is-eq status "paid")
          "paid"
          (if (> current-block due-block)
            "overdue"
            "pending"
          )
        )
      )
    "not-found"
  )
)

(define-public (register-consultant (name (string-ascii 256)) (hourly-rate uint))
  (begin
    (asserts! (var-get contract-active) ERR-UNAUTHORIZED)
    (asserts! (> hourly-rate u0) ERR-INVALID-AMOUNT)
    (map-set consultants
      { consultant-address: tx-sender }
      {
        name: name,
        hourly-rate: hourly-rate,
        total-billed: u0,
        is-active: true,
        registration-block: burn-block-height
      }
    )
    (ok tx-sender)
  )
)

(define-public (create-invoice (consultant principal) (client principal) (hours uint) (due-in-blocks uint))
  (let
    (
      (invoice-id (var-get next-invoice-id))
      (consultant-data (map-get? consultants { consultant-address: consultant }))
      (hourly-rate (default-to u0 (get hourly-rate consultant-data)))
      (amount (* hours hourly-rate))
    )
    (asserts! (var-get contract-active) ERR-UNAUTHORIZED)
    (asserts! (is-some consultant-data) ERR-NOT-FOUND)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (asserts! (> hours u0) ERR-INVALID-AMOUNT)
    (map-set invoices
      { invoice-id: invoice-id }
      {
        consultant: consultant,
        client: client,
        amount: amount,
        hours-billed: hours,
        status: "pending",
        due-block: (+ burn-block-height due-in-blocks),
        created-block: burn-block-height,
        paid-block: u0
      }
    )
    (var-set next-invoice-id (+ invoice-id u1))
    (ok invoice-id)
  )
)

(define-public (record-payment (invoice-id uint) (payment-amount uint))
  (let
    (
      (invoice-data (map-get? invoices { invoice-id: invoice-id }))
      (client tx-sender)
      (consultant (default-to tx-sender (get consultant invoice-data)))
      (invoice-amount (default-to u0 (get amount invoice-data)))
      (current-client-data (map-get? client-payments { client-address: client }))
    )
    (asserts! (is-some invoice-data) ERR-NOT-FOUND)
    (asserts! (> payment-amount u0) ERR-INVALID-AMOUNT)
    (asserts! (<= payment-amount invoice-amount) ERR-INVALID-AMOUNT)
    (asserts! (not (is-eq (get status (unwrap-panic invoice-data)) "paid")) ERR-INVOICE-PAID)
    (map-set invoices
      { invoice-id: invoice-id }
      (merge
        (unwrap-panic invoice-data)
        {
          status: "paid",
          paid-block: burn-block-height
        }
      )
    )
    (map-set client-payments
      { client-address: client }
      {
        total-paid: (+ (default-to u0 (get total-paid current-client-data)) payment-amount),
        total-owed: (- (default-to u0 (get total-owed current-client-data)) invoice-amount),
        last-payment-block: burn-block-height
      }
    )
    (var-set total-revenue (+ (var-get total-revenue) payment-amount))
    (ok true)
  )
)

(define-public (update-consultant-rate (hourly-rate uint))
  (let
    (
      (consultant-data (map-get? consultants { consultant-address: tx-sender }))
    )
    (asserts! (is-some consultant-data) ERR-NOT-FOUND)
    (asserts! (> hourly-rate u0) ERR-INVALID-AMOUNT)
    (map-set consultants
      { consultant-address: tx-sender }
      (merge
        (unwrap-panic consultant-data)
        { hourly-rate: hourly-rate }
      )
    )
    (ok true)
  )
)

(define-public (deactivate-consultant)
  (let
    (
      (consultant-data (map-get? consultants { consultant-address: tx-sender }))
    )
    (asserts! (is-some consultant-data) ERR-NOT-FOUND)
    (map-set consultants
      { consultant-address: tx-sender }
      (merge
        (unwrap-panic consultant-data)
        { is-active: false }
      )
    )
    (ok true)
  )
)

(define-public (toggle-contract-status)
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (var-set contract-active (not (var-get contract-active)))
    (ok (var-get contract-active))
  )
)
