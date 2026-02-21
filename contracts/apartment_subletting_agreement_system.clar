;; title: apartment_subletting_agreement_system
;; version: 1.0.0
;; summary: Smart contract for Apartment Subletting Agreement System

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-AMOUNT u400)
(define-constant ERR-AGREEMENT-EXISTS u409)
(define-constant ERR-INVALID-DATE u422)

(define-data-var contract-owner principal tx-sender)
(define-data-var agreement-counter uint u0)

(define-map agreements
  { agreement-id: uint }
  {
    landlord: principal,
    tenant: principal,
    sublet-address: (string-ascii 100),
    monthly-rent: uint,
    start-block: uint,
    end-block: uint,
    deposit-amount: uint,
    status: (string-ascii 20),
    created-at: uint
  }
)

(define-map tenant-deposits
  { agreement-id: uint }
  { amount: uint, released: bool }
)

(define-map agreement-approvals
  { agreement-id: uint, approver: principal }
  { approved: bool, approval-block: uint }
)

(define-public (create-agreement (tenant principal) (address (string-ascii 100)) (rent uint) (deposit uint) (duration uint))
  (let ((agreement-id (var-get agreement-counter)))
    (if (or (is-eq rent u0) (is-eq deposit u0))
      (err ERR-INVALID-AMOUNT)
      (begin
        (map-set agreements
          { agreement-id: agreement-id }
          {
            landlord: tx-sender,
            tenant: tenant,
            sublet-address: address,
            monthly-rent: rent,
            start-block: burn-block-height,
            end-block: (+ burn-block-height duration),
            deposit-amount: deposit,
            status: "pending",
            created-at: burn-block-height
          }
        )
        (var-set agreement-counter (+ agreement-id u1))
        (ok agreement-id)
      )
    )
  )
)

(define-public (approve-agreement (agreement-id uint))
  (let ((agreement (map-get? agreements { agreement-id: agreement-id })))
    (match agreement
      agreement-data
        (if (or (is-eq tx-sender (get landlord agreement-data)) (is-eq tx-sender (get tenant agreement-data)))
          (begin
            (map-set agreement-approvals
              { agreement-id: agreement-id, approver: tx-sender }
              { approved: true, approval-block: burn-block-height }
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (deposit-security (agreement-id uint) (amount uint))
  (let ((agreement (map-get? agreements { agreement-id: agreement-id })))
    (match agreement
      agreement-data
        (if (is-eq tx-sender (get tenant agreement-data))
          (if (>= amount (get deposit-amount agreement-data))
            (begin
              (map-set tenant-deposits
                { agreement-id: agreement-id }
                { amount: amount, released: false }
              )
              (ok true)
            )
            (err ERR-INVALID-AMOUNT)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (terminate-agreement (agreement-id uint) (release-deposit bool))
  (let ((agreement (map-get? agreements { agreement-id: agreement-id })))
    (match agreement
      agreement-data
        (if (is-eq tx-sender (get landlord agreement-data))
          (begin
            (map-set agreements
              { agreement-id: agreement-id }
              (merge agreement-data { status: "terminated" })
            )
            (if release-deposit
              (map-set tenant-deposits
                { agreement-id: agreement-id }
                { amount: (get deposit-amount agreement-data), released: true }
              )
              true
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-agreement (agreement-id uint))
  (map-get? agreements { agreement-id: agreement-id })
)

(define-read-only (get-tenant-deposit (agreement-id uint))
  (map-get? tenant-deposits { agreement-id: agreement-id })
)

(define-read-only (is-agreement-approved (agreement-id uint) (approver principal))
  (match (map-get? agreement-approvals { agreement-id: agreement-id, approver: approver })
    approval-data (get approved approval-data)
    false
  )
)
