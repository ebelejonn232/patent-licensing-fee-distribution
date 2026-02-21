;; title: patent_licensing_fee_distribution
;; version: 1.0.0
;; summary: Smart contract for Patent Licensing Fee Distribution

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND u1)
(define-constant ERR-UNAUTHORIZED u2)
(define-constant ERR-INVALID-AMOUNT u3)
(define-constant ERR-INSUFFICIENT-BALANCE u4)
(define-constant ERR-ALREADY-EXISTS u5)
(define-constant ERR-INVALID-PERCENTAGE u6)

(define-data-var total-patents uint u0)
(define-data-var contract-balance uint u0)
(define-data-var fee-distribution-count uint u0)

(define-map patents
  { patent-id: uint }
  {
    patent-owner: principal,
    patent-name: (string-ascii 256),
    royalty-percentage: uint,
    total-fees-earned: uint,
    created-at: uint,
    is-active: bool
  }
)

(define-map licensees
  { licensee-id: uint }
  {
    licensee-principal: principal,
    patent-id: uint,
    license-fee: uint,
    license-start: uint,
    license-end: uint,
    is-active: bool
  }
)

(define-map fee-distributions
  { distribution-id: uint }
  {
    patent-id: uint,
    amount-distributed: uint,
    distribution-date: uint,
    recipient: principal,
    distribution-status: (string-ascii 32)
  }
)

(define-map inventor-balances
  { inventor: principal }
  {
    total-earned: uint,
    total-withdrawn: uint,
    pending-balance: uint
  }
)

(define-read-only (get-patent (patent-id uint))
  (map-get? patents { patent-id: patent-id })
)

(define-read-only (get-licensee (licensee-id uint))
  (map-get? licensees { licensee-id: licensee-id })
)

(define-read-only (get-inventor-balance (inventor principal))
  (map-get? inventor-balances { inventor: inventor })
)

(define-read-only (get-fee-distribution (distribution-id uint))
  (map-get? fee-distributions { distribution-id: distribution-id })
)

(define-read-only (get-contract-balance)
  (var-get contract-balance)
)

(define-read-only (get-total-patents)
  (var-get total-patents)
)

(define-public (register-patent (patent-name (string-ascii 256)) (royalty-percentage uint))
  (let
    (
      (patent-id (+ (var-get total-patents) u1))
    )
    (if (> royalty-percentage u100)
      (err ERR-INVALID-PERCENTAGE)
      (begin
        (map-set patents
          { patent-id: patent-id }
          {
            patent-owner: tx-sender,
            patent-name: patent-name,
            royalty-percentage: royalty-percentage,
            total-fees-earned: u0,
            created-at: burn-block-height,
            is-active: true
          }
        )
        (var-set total-patents patent-id)
        (ok patent-id)
      )
    )
  )
)

(define-public (add-licensee (licensee-principal principal) (patent-id uint) (license-fee uint) (license-duration uint))
  (let
    (
      (patent (map-get? patents { patent-id: patent-id }))
      (licensee-id (+ (var-get fee-distribution-count) u1))
    )
    (if (is-none patent)
      (err ERR-NOT-FOUND)
      (let
        (
          (patent-data (unwrap! patent (err ERR-NOT-FOUND)))
        )
        (if (not (is-eq tx-sender (get patent-owner patent-data)))
          (err ERR-UNAUTHORIZED)
          (if (<= license-fee u0)
            (err ERR-INVALID-AMOUNT)
            (begin
              (map-set licensees
                { licensee-id: licensee-id }
                {
                  licensee-principal: licensee-principal,
                  patent-id: patent-id,
                  license-fee: license-fee,
                  license-start: burn-block-height,
                  license-end: (+ burn-block-height license-duration),
                  is-active: true
                }
              )
              (ok licensee-id)
            )
          )
        )
      )
    )
  )
)

(define-public (submit-license-payment (licensee-id uint) (payment-amount uint))
  (let
    (
      (licensee (map-get? licensees { licensee-id: licensee-id }))
    )
    (if (is-none licensee)
      (err ERR-NOT-FOUND)
      (let
        (
          (licensee-data (unwrap! licensee (err ERR-NOT-FOUND)))
          (patent (map-get? patents { patent-id: (get patent-id licensee-data) }))
        )
        (if (is-none patent)
          (err ERR-NOT-FOUND)
          (let
            (
              (patent-data (unwrap! patent (err ERR-NOT-FOUND)))
              (royalty-amount (/ (* payment-amount (get royalty-percentage patent-data)) u100))
              (distribution-id (+ (var-get fee-distribution-count) u1))
            )
            (if (not (get is-active licensee-data))
              (err ERR-UNAUTHORIZED)
              (begin
                (map-set fee-distributions
                  { distribution-id: distribution-id }
                  {
                    patent-id: (get patent-id licensee-data),
                    amount-distributed: royalty-amount,
                    distribution-date: burn-block-height,
                    recipient: (get patent-owner patent-data),
                    distribution-status: "pending"
                  }
                )
                (var-set fee-distribution-count distribution-id)
                (var-set contract-balance (+ (var-get contract-balance) payment-amount))
                (ok distribution-id)
              )
            )
          )
        )
      )
    )
  )
)

(define-public (distribute-royalties (distribution-id uint))
  (let
    (
      (distribution (map-get? fee-distributions { distribution-id: distribution-id }))
    )
    (if (is-none distribution)
      (err ERR-NOT-FOUND)
      (let
        (
          (dist-data (unwrap! distribution (err ERR-NOT-FOUND)))
          (patent (map-get? patents { patent-id: (get patent-id dist-data) }))
        )
        (if (is-none patent)
          (err ERR-NOT-FOUND)
          (let
            (
              (patent-data (unwrap! patent (err ERR-NOT-FOUND)))
              (recipient (get patent-owner patent-data))
              (amount (get amount-distributed dist-data))
              (current-balance (var-get contract-balance))
            )
            (if (< current-balance amount)
              (err ERR-INSUFFICIENT-BALANCE)
              (let
                (
                  (inventor-balance (default-to
                    { total-earned: u0, total-withdrawn: u0, pending-balance: u0 }
                    (map-get? inventor-balances { inventor: recipient })
                  ))
                )
                (begin
                  (map-set fee-distributions
                    { distribution-id: distribution-id }
                    (merge dist-data { distribution-status: "completed" })
                  )
                  (map-set inventor-balances
                    { inventor: recipient }
                    {
                      total-earned: (+ (get total-earned inventor-balance) amount),
                      total-withdrawn: (get total-withdrawn inventor-balance),
                      pending-balance: (+ (get pending-balance inventor-balance) amount)
                    }
                  )
                  (var-set contract-balance (- current-balance amount))
                  (ok distribution-id)
                )
              )
            )
          )
        )
      )
    )
  )
)

(define-public (withdraw-royalties (amount uint))
  (let
    (
      (inventor-balance (map-get? inventor-balances { inventor: tx-sender }))
    )
    (if (is-none inventor-balance)
      (err ERR-NOT-FOUND)
      (let
        (
          (balance-data (unwrap! inventor-balance (err ERR-NOT-FOUND)))
          (pending (get pending-balance balance-data))
        )
        (if (< pending amount)
          (err ERR-INSUFFICIENT-BALANCE)
          (begin
            (map-set inventor-balances
              { inventor: tx-sender }
              {
                total-earned: (get total-earned balance-data),
                total-withdrawn: (+ (get total-withdrawn balance-data) amount),
                pending-balance: (- pending amount)
              }
            )
            (ok amount)
          )
        )
      )
    )
  )
)

(define-public (deactivate-patent (patent-id uint))
  (let
    (
      (patent (map-get? patents { patent-id: patent-id }))
    )
    (if (is-none patent)
      (err ERR-NOT-FOUND)
      (let
        (
          (patent-data (unwrap! patent (err ERR-NOT-FOUND)))
        )
        (if (not (is-eq tx-sender (get patent-owner patent-data)))
          (err ERR-UNAUTHORIZED)
          (begin
            (map-set patents
              { patent-id: patent-id }
              (merge patent-data { is-active: false })
            )
            (ok true)
          )
        )
      )
    )
  )
)

(define-public (deactivate-licensee (licensee-id uint))
  (let
    (
      (licensee (map-get? licensees { licensee-id: licensee-id }))
    )
    (if (is-none licensee)
      (err ERR-NOT-FOUND)
      (let
        (
          (licensee-data (unwrap! licensee (err ERR-NOT-FOUND)))
          (patent (map-get? patents { patent-id: (get patent-id licensee-data) }))
        )
        (if (is-none patent)
          (err ERR-NOT-FOUND)
          (let
            (
              (patent-data (unwrap! patent (err ERR-NOT-FOUND)))
            )
            (if (not (is-eq tx-sender (get patent-owner patent-data)))
              (err ERR-UNAUTHORIZED)
              (begin
                (map-set licensees
                  { licensee-id: licensee-id }
                  (merge licensee-data { is-active: false })
                )
                (ok true)
              )
            )
          )
        )
      )
    )
  )
)
