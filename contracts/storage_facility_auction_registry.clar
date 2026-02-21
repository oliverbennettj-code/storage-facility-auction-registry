;; title: storage_facility_auction_registry
;; version: 1.0.0
;; summary: Smart contract for Storage Facility Auction Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-INVALID-BID u400)
(define-constant ERR-AUCTION-ENDED u409)
(define-constant ERR-ALREADY-EXISTS u409)

(define-map facilities { facility-id: uint } { owner: principal, location: (string-ascii 100), unit-count: uint, created-at: uint })
(define-map auctions { auction-id: uint } { facility-id: uint, start-price: uint, current-bid: uint, highest-bidder: principal, end-block: uint, status: (string-ascii 20) })
(define-map bids { auction-id: uint, bidder: principal } { amount: uint, bid-time: uint })

(define-data-var next-facility-id uint u0)
(define-data-var next-auction-id uint u0)

(define-public (register-facility (location (string-ascii 100)) (unit-count uint))
  (let ((facility-id (var-get next-facility-id)))
    (if (> unit-count u0)
      (begin
        (map-set facilities { facility-id: facility-id } { owner: tx-sender, location: location, unit-count: unit-count, created-at: burn-block-height })
        (var-set next-facility-id (+ facility-id u1))
        (ok facility-id)
      )
      (err ERR-INVALID-BID)
    )
  )
)

(define-public (create-auction (facility-id uint) (start-price uint) (duration-blocks uint))
  (let ((facility (map-get? facilities { facility-id: facility-id })) (auction-id (var-get next-auction-id)))
    (match facility
      facility-data
        (if (is-eq (get owner facility-data) tx-sender)
          (begin
            (map-set auctions { auction-id: auction-id } { facility-id: facility-id, start-price: start-price, current-bid: start-price, highest-bidder: tx-sender, end-block: (+ burn-block-height duration-blocks), status: "active" })
            (var-set next-auction-id (+ auction-id u1))
            (ok auction-id)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (place-bid (auction-id uint) (bid-amount uint))
  (let ((auction (map-get? auctions { auction-id: auction-id })))
    (match auction
      auction-data
        (if (is-eq (get status auction-data) "active")
          (if (>= burn-block-height (get end-block auction-data))
            (err ERR-AUCTION-ENDED)
            (if (> bid-amount (get current-bid auction-data))
              (begin
                (map-set auctions { auction-id: auction-id } { facility-id: (get facility-id auction-data), start-price: (get start-price auction-data), current-bid: bid-amount, highest-bidder: tx-sender, end-block: (get end-block auction-data), status: "active" })
                (map-set bids { auction-id: auction-id, bidder: tx-sender } { amount: bid-amount, bid-time: burn-block-height })
                (ok true)
              )
              (err ERR-INVALID-BID)
            )
          )
          (err ERR-AUCTION-ENDED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (close-auction (auction-id uint))
  (let ((auction (map-get? auctions { auction-id: auction-id })))
    (match auction
      auction-data
        (if (>= burn-block-height (get end-block auction-data))
          (begin
            (map-set auctions { auction-id: auction-id } { facility-id: (get facility-id auction-data), start-price: (get start-price auction-data), current-bid: (get current-bid auction-data), highest-bidder: (get highest-bidder auction-data), end-block: (get end-block auction-data), status: "closed" })
            (ok true)
          )
          (err ERR-AUCTION-ENDED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-facility (facility-id uint))
  (map-get? facilities { facility-id: facility-id })
)

(define-read-only (get-auction (auction-id uint))
  (map-get? auctions { auction-id: auction-id })
)

(define-read-only (get-highest-bid (auction-id uint))
  (let ((auction (map-get? auctions { auction-id: auction-id })))
    (match auction
      auction-data (ok { amount: (get current-bid auction-data), bidder: (get highest-bidder auction-data) })
      (err ERR-NOT-FOUND)
    )
  )
)
