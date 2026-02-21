;; title: debt_restructuring_agreement_system
;; version: 1.0.0
;; summary: Smart contract for Debt Restructuring Agreement System

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-AMOUNT u400)
(define-constant ERR-AGREEMENT-EXISTS u409)
(define-constant ERR-INVALID-STATUS u422)

(define-data-var next-agreement-id uint u0)

(define-map agreements
  {agreement-id: uint}
  {debtor: principal, creditor: principal, original-amount: uint, restructured-amount: uint, original-term-months: uint, new-term-months: uint, status: (string-ascii 20), created-at: uint, approved-at: (optional uint), completed-at: (optional uint)}
)

(define-map agreement-payments
  {agreement-id: uint, payment-number: uint}
  {due-date: uint, amount: uint, paid-amount: uint, paid-at: (optional uint), paid: bool}
)

(define-map debtor-agreements
  {debtor: principal}
  {agreement-ids: (list 100 uint)}
)

(define-private (is-debtor (agreement-id uint))
  (match (map-get? agreements {agreement-id: agreement-id})
    agreement (is-eq tx-sender (get debtor agreement))
    false
  )
)

(define-private (is-creditor (agreement-id uint))
  (match (map-get? agreements {agreement-id: agreement-id})
    agreement (is-eq tx-sender (get creditor agreement))
    false
  )
)

(define-public (create-agreement
  (creditor principal)
  (original-amount uint)
  (original-term uint)
  (new-term uint)
  (restructured-amount uint)
)
  (let
    ((agreement-id (var-get next-agreement-id)))
    (if (< restructured-amount original-amount)
      (begin
        (map-set agreements
          {agreement-id: agreement-id}
          {debtor: tx-sender, creditor: creditor, original-amount: original-amount, restructured-amount: restructured-amount, original-term-months: original-term, new-term-months: new-term, status: "pending", created-at: burn-block-height, approved-at: none, completed-at: none}
        )
        (var-set next-agreement-id (+ agreement-id u1))
        (ok agreement-id)
      )
      (err ERR-INVALID-AMOUNT)
    )
  )
)

(define-public (approve-agreement (agreement-id uint))
  (match (map-get? agreements {agreement-id: agreement-id})
    agreement
      (if (is-eq tx-sender (get creditor agreement))
        (begin
          (map-set agreements
            {agreement-id: agreement-id}
            (merge agreement {status: "approved", approved-at: (some burn-block-height)})
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
    (err ERR-NOT-FOUND)
  )
)

(define-public (record-payment (agreement-id uint) (payment-number uint) (amount uint))
  (if (is-debtor agreement-id)
    (match (map-get? agreement-payments {agreement-id: agreement-id, payment-number: payment-number})
      payment
        (begin
          (map-set agreement-payments
            {agreement-id: agreement-id, payment-number: payment-number}
            (merge payment {paid-amount: (+ (get paid-amount payment) amount), paid-at: (some burn-block-height), paid: true})
          )
          (ok true)
        )
      (err ERR-NOT-FOUND)
    )
    (err ERR-UNAUTHORIZED)
  )
)

(define-public (complete-agreement (agreement-id uint))
  (match (map-get? agreements {agreement-id: agreement-id})
    agreement
      (if (is-eq tx-sender (get creditor agreement))
        (begin
          (map-set agreements
            {agreement-id: agreement-id}
            (merge agreement {status: "completed", completed-at: (some burn-block-height)})
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
    (err ERR-NOT-FOUND)
  )
)

(define-read-only (get-agreement (agreement-id uint))
  (map-get? agreements {agreement-id: agreement-id})
)

(define-read-only (get-payment (agreement-id uint) (payment-number uint))
  (map-get? agreement-payments {agreement-id: agreement-id, payment-number: payment-number})
)

(define-read-only (get-agreement-status (agreement-id uint))
  (match (map-get? agreements {agreement-id: agreement-id})
    agreement (ok (get status agreement))
    (err ERR-NOT-FOUND)
  )
)
