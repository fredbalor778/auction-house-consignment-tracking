;; title: auction_house_consignment_tracking
;; version: 1.0.0
;; summary: Smart contract for Auction House Consignment Tracking

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-STATUS u400)
(define-constant ERR-ALREADY-EXISTS u409)

(define-data-var next-consignment-id uint u0)
(define-data-var auction-house-owner principal tx-sender)

(define-map consignments
  { consignment-id: uint }
  {
    consignor: principal,
    item-description: (string-ascii 256),
    status: (string-ascii 32),
    consignment-date: uint,
    reserve-price: uint,
    final-price: uint,
    sold: bool
  }
)

(define-map consignor-items
  { consignor: principal }
  { item-count: uint }
)

(define-public (register-consignment (description (string-ascii 256)) (reserve uint))
  (let
    (
      (new-id (var-get next-consignment-id))
      (current-height burn-block-height)
    )
    (if (map-insert consignments
      { consignment-id: new-id }
      {
        consignor: tx-sender,
        item-description: description,
        status: "pending",
        consignment-date: current-height,
        reserve-price: reserve,
        final-price: u0,
        sold: false
      })
      (begin
        (var-set next-consignment-id (+ new-id u1))
        (ok new-id)
      )
      (err ERR-ALREADY-EXISTS)
    )
  )
)

(define-public (update-consignment-status (id uint) (new-status (string-ascii 32)))
  (match (map-get? consignments { consignment-id: id })
    item
    (if (is-eq (get consignor item) tx-sender)
      (begin
        (map-set consignments
          { consignment-id: id }
          (merge item { status: new-status })
        )
        (ok true)
      )
      (err ERR-UNAUTHORIZED)
    )
    (err ERR-NOT-FOUND)
  )
)

(define-public (record-sale (id uint) (sale-price uint))
  (match (map-get? consignments { consignment-id: id })
    item
    (if (is-eq tx-sender (var-get auction-house-owner))
      (begin
        (map-set consignments
          { consignment-id: id }
          (merge item {
            status: "sold",
            final-price: sale-price,
            sold: true
          })
        )
        (ok true)
      )
      (err ERR-UNAUTHORIZED)
    )
    (err ERR-NOT-FOUND)
  )
)

(define-public (withdraw-consignment (id uint))
  (match (map-get? consignments { consignment-id: id })
    item
    (if (is-eq (get consignor item) tx-sender)
      (if (get sold item)
        (err ERR-INVALID-STATUS)
        (begin
          (map-set consignments
            { consignment-id: id }
            (merge item { status: "withdrawn" })
          )
          (ok true)
        )
      )
      (err ERR-UNAUTHORIZED)
    )
    (err ERR-NOT-FOUND)
  )
)

(define-read-only (get-consignment (id uint))
  (map-get? consignments { consignment-id: id })
)

(define-read-only (get-consignment-status (id uint))
  (match (map-get? consignments { consignment-id: id })
    item (ok (get status item))
    (err ERR-NOT-FOUND)
  )
)

(define-read-only (get-next-consignment-id)
  (ok (var-get next-consignment-id))
)
