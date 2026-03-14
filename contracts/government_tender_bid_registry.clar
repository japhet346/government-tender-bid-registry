;; title: government_tender_bid_registry
;; version: 1.0.0
;; summary: Smart contract for Government Tender Bid Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-TENDER u400)
(define-constant ERR-BID-CLOSED u403)
(define-constant ERR-DUPLICATE-BID u409)

(define-data-var tender-counter uint u0)
(define-data-var bid-counter uint u0)

(define-map tenders
  { tender-id: uint }
  {
    title: (string-ascii 100),
    description: (string-ascii 500),
    budget: uint,
    deadline: uint,
    created-by: principal,
    created-at: uint,
    is-active: bool
  }
)

(define-map bids
  { bid-id: uint }
  {
    tender-id: uint,
    bidder: principal,
    amount: uint,
    proposal: (string-ascii 300),
    submitted-at: uint,
    is-winner: bool
  }
)

(define-map tender-bids
  { tender-id: uint, bidder: principal }
  { bid-id: uint }
)

(define-public (create-tender (title (string-ascii 100)) (description (string-ascii 500)) (budget uint) (deadline uint))
  (let ((tender-id (+ (var-get tender-counter) u1)))
    (map-set tenders
      { tender-id: tender-id }
      {
        title: title,
        description: description,
        budget: budget,
        deadline: deadline,
        created-by: tx-sender,
        created-at: burn-block-height,
        is-active: true
      }
    )
    (var-set tender-counter tender-id)
    (ok tender-id)
  )
)

(define-public (submit-bid (tender-id uint) (amount uint) (proposal (string-ascii 300)))
  (let ((tender (map-get? tenders { tender-id: tender-id }))
        (bid-id (+ (var-get bid-counter) u1)))
    (if (is-none tender)
      (err ERR-NOT-FOUND)
      (if (not (get is-active (unwrap-panic tender)))
        (err ERR-BID-CLOSED)
        (if (is-some (map-get? tender-bids { tender-id: tender-id, bidder: tx-sender }))
          (err ERR-DUPLICATE-BID)
          (begin
            (map-set bids
              { bid-id: bid-id }
              {
                tender-id: tender-id,
                bidder: tx-sender,
                amount: amount,
                proposal: proposal,
                submitted-at: burn-block-height,
                is-winner: false
              }
            )
            (map-set tender-bids
              { tender-id: tender-id, bidder: tx-sender }
              { bid-id: bid-id }
            )
            (var-set bid-counter bid-id)
            (ok bid-id)
          )
        )
      )
    )
  )
)

(define-public (close-tender (tender-id uint))
  (let ((tender (map-get? tenders { tender-id: tender-id })))
    (if (is-none tender)
      (err ERR-NOT-FOUND)
      (if (not (is-eq (get created-by (unwrap-panic tender)) tx-sender))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set tenders
            { tender-id: tender-id }
            (merge (unwrap-panic tender) { is-active: false })
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (award-bid (bid-id uint) (tender-id uint))
  (let ((bid (map-get? bids { bid-id: bid-id }))
        (tender (map-get? tenders { tender-id: tender-id })))
    (if (or (is-none bid) (is-none tender))
      (err ERR-NOT-FOUND)
      (if (not (is-eq (get created-by (unwrap-panic tender)) tx-sender))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set bids
            { bid-id: bid-id }
            (merge (unwrap-panic bid) { is-winner: true })
          )
          (ok true)
        )
      )
    )
  )
)

(define-read-only (get-tender (tender-id uint))
  (map-get? tenders { tender-id: tender-id })
)

(define-read-only (get-bid (bid-id uint))
  (map-get? bids { bid-id: bid-id })
)

(define-read-only (get-bidder-tender-bid (tender-id uint) (bidder principal))
  (map-get? tender-bids { tender-id: tender-id, bidder: bidder })
)
