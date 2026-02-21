;; title: municipal_bond_issuance_registry
;; version: 1.0.0
;; summary: Smart contract for Municipal Bond Issuance Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-INVALID-AMOUNT u400)
(define-constant ERR-BOND-EXISTS u409)
(define-constant ERR-STATUS-INVALID u422)

(define-constant BOND-ISSUING u1)
(define-constant BOND-ACTIVE u2)
(define-constant BOND-MATURED u3)

(define-data-var next-bond-id uint u0)
(define-data-var registry-owner principal tx-sender)

(define-map bonds
  { bond-id: uint }
  {
    issuer: principal,
    municipality: (string-ascii 64),
    principal-amount: uint,
    interest-rate: uint,
    maturity-block: uint,
    status: uint,
    issued-block: uint
  }
)

(define-map bond-holders
  { bond-id: uint, holder: principal }
  { amount-held: uint }
)

(define-map municipality-registry
  { municipality-name: (string-ascii 64) }
  {
    issuer: principal,
    total-bonds-issued: uint,
    total-principal: uint,
    registration-block: uint
  }
)

(define-public (register-municipality (municipality (string-ascii 64)) (issuer principal))
  (let (
    (existing (map-get? municipality-registry { municipality-name: municipality }))
  )
    (if (is-some existing)
      (err ERR-BOND-EXISTS)
      (ok (map-set municipality-registry
        { municipality-name: municipality }
        {
          issuer: issuer,
          total-bonds-issued: u0,
          total-principal: u0,
          registration-block: block-height
        }
      ))
    )
  )
)

(define-public (issue-bond (municipality (string-ascii 64)) (principal-amt uint) (interest-rate uint) (maturity-blocks uint))
  (let (
    (bond-id (var-get next-bond-id))
    (current-municipality (map-get? municipality-registry { municipality-name: municipality }))
    (issued-block block-height)
  )
    (if (is-none current-municipality)
      (err ERR-NOT-FOUND)
      (if (<= principal-amt u0)
        (err ERR-INVALID-AMOUNT)
        (begin
          (map-set bonds
            { bond-id: bond-id }
            {
              issuer: (get issuer (unwrap-panic current-municipality)),
              municipality: municipality,
              principal-amount: principal-amt,
              interest-rate: interest-rate,
              maturity-block: (+ issued-block maturity-blocks),
              status: BOND-ISSUING,
              issued-block: issued-block
            }
          )
          (var-set next-bond-id (+ bond-id u1))
          (ok bond-id)
        )
      )
    )
  )
)

(define-public (activate-bond (bond-id uint))
  (let (
    (bond (map-get? bonds { bond-id: bond-id }))
  )
    (if (is-none bond)
      (err ERR-NOT-FOUND)
      (let (
        (bond-data (unwrap-panic bond))
      )
        (if (not (is-eq tx-sender (get issuer bond-data)))
          (err ERR-UNAUTHORIZED)
          (ok (map-set bonds
            { bond-id: bond-id }
            (merge bond-data { status: BOND-ACTIVE })
          ))
        )
      )
    )
  )
)

(define-public (transfer-bond (bond-id uint) (amount uint) (recipient principal))
  (let (
    (bond (map-get? bonds { bond-id: bond-id }))
    (holder-balance (map-get? bond-holders { bond-id: bond-id, holder: tx-sender }))
  )
    (if (is-none bond)
      (err ERR-NOT-FOUND)
      (if (is-none holder-balance)
        (err ERR-INVALID-AMOUNT)
        (let (
          (current-amount (get amount-held (unwrap-panic holder-balance)))
        )
          (if (> amount current-amount)
            (err ERR-INVALID-AMOUNT)
            (begin
              (map-set bond-holders
                { bond-id: bond-id, holder: tx-sender }
                { amount-held: (- current-amount amount) }
              )
              (map-set bond-holders
                { bond-id: bond-id, holder: recipient }
                { amount-held: (+ (default-to u0 (get amount-held (map-get? bond-holders { bond-id: bond-id, holder: recipient }))) amount) }
              )
              (ok true)
            )
          )
        )
      )
    )
  )
)

(define-public (purchase-bond (bond-id uint) (amount uint))
  (let (
    (bond (map-get? bonds { bond-id: bond-id }))
  )
    (if (is-none bond)
      (err ERR-NOT-FOUND)
      (ok (map-set bond-holders
        { bond-id: bond-id, holder: tx-sender }
        { amount-held: (+ (default-to u0 (get amount-held (map-get? bond-holders { bond-id: bond-id, holder: tx-sender }))) amount) }
      ))
    )
  )
)

(define-read-only (get-bond (bond-id uint))
  (map-get? bonds { bond-id: bond-id })
)

(define-read-only (get-bond-holder-balance (bond-id uint) (holder principal))
  (map-get? bond-holders { bond-id: bond-id, holder: holder })
)

(define-read-only (get-municipality-info (municipality (string-ascii 64)))
  (map-get? municipality-registry { municipality-name: municipality })
)
