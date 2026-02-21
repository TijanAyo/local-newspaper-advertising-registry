;; title: local_newspaper_advertising_registry
;; version: 1.0.0
;; summary: Smart contract for Local Newspaper Advertising Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-EXPIRED u410)

(define-data-var next-ad-id uint u1)
(define-data-var contract-owner principal tx-sender)

(define-map advertisements
  { ad-id: uint }
  {
    advertiser: principal,
    business-name: (string-ascii 100),
    ad-content: (string-ascii 500),
    category: (string-ascii 50),
    rate-per-week: uint,
    is-active: bool,
    created-at: uint,
    expires-at: uint
  }
)

(define-map advertiser-ads
  { advertiser: principal }
  { ad-ids: (list 100 uint) }
)

(define-map payments
  { payment-id: uint }
  {
    ad-id: uint,
    advertiser: principal,
    amount: uint,
    paid-at: uint,
    weeks-paid: uint
  }
)

(define-read-only (get-ad (ad-id uint))
  (map-get? advertisements { ad-id: ad-id })
)

(define-read-only (get-advertiser-ads (advertiser principal))
  (map-get? advertiser-ads { advertiser: advertiser })
)

(define-read-only (is-ad-active (ad-id uint))
  (match (map-get? advertisements { ad-id: ad-id })
    ad-data
      (and
        (get is-active ad-data)
        (< burn-block-height (get expires-at ad-data))
      )
    false
  )
)

(define-public (register-advertisement
  (business-name (string-ascii 100))
  (ad-content (string-ascii 500))
  (category (string-ascii 50))
  (rate-per-week uint)
  (duration-weeks uint)
)
  (let
    (
      (ad-id (var-get next-ad-id))
      (expiration (+ burn-block-height (* duration-weeks u1008)))
    )
    (map-set advertisements
      { ad-id: ad-id }
      {
        advertiser: tx-sender,
        business-name: business-name,
        ad-content: ad-content,
        category: category,
        rate-per-week: rate-per-week,
        is-active: true,
        created-at: burn-block-height,
        expires-at: expiration
      }
    )
    (match (map-get? advertiser-ads { advertiser: tx-sender })
      existing-ads
        (map-set advertiser-ads
          { advertiser: tx-sender }
          { ad-ids: (unwrap! (as-max-len? (append (get ad-ids existing-ads) ad-id) u100) (err ERR-INVALID-INPUT)) }
        )
      (map-set advertiser-ads
        { advertiser: tx-sender }
        { ad-ids: (list ad-id) }
      )
    )
    (var-set next-ad-id (+ ad-id u1))
    (ok ad-id)
  )
)

(define-public (update-advertisement
  (ad-id uint)
  (new-content (string-ascii 500))
  (new-rate uint)
)
  (match (map-get? advertisements { ad-id: ad-id })
    ad-data
      (if (is-eq (get advertiser ad-data) tx-sender)
        (begin
          (map-set advertisements
            { ad-id: ad-id }
            (merge ad-data { ad-content: new-content, rate-per-week: new-rate })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
    (err ERR-NOT-FOUND)
  )
)

(define-public (deactivate-advertisement (ad-id uint))
  (match (map-get? advertisements { ad-id: ad-id })
    ad-data
      (if (is-eq (get advertiser ad-data) tx-sender)
        (begin
          (map-set advertisements
            { ad-id: ad-id }
            (merge ad-data { is-active: false })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
    (err ERR-NOT-FOUND)
  )
)

(define-public (process-payment
  (ad-id uint)
  (weeks uint)
  (amount uint)
)
  (match (map-get? advertisements { ad-id: ad-id })
    ad-data
      (if (is-eq (get advertiser ad-data) tx-sender)
        (if (>= amount (* (get rate-per-week ad-data) weeks))
          (ok ad-id)
          (err ERR-INVALID-INPUT)
        )
        (err ERR-UNAUTHORIZED)
      )
    (err ERR-NOT-FOUND)
  )
)
