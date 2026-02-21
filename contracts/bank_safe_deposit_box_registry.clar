;; title: bank_safe_deposit_box_registry
;; version: 1.0.0
;; summary: Smart contract for Bank Safe Deposit Box Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-BOX-RENTED u423)

(define-data-var next-box-id uint u1)
(define-data-var total-boxes uint u0)

(define-map boxes
  { box-id: uint }
  { owner: principal, status: (string-ascii 10), rental-fee: uint, created-at: uint, expires-at: uint }
)

(define-map box-contents
  { box-id: uint }
  { item-count: uint, last-accessed: uint, description: (string-ascii 100) }
)

(define-map access-logs
  { box-id: uint, access-num: uint }
  { accessor: principal, access-time: uint, action: (string-ascii 20) }
)

(define-read-only (get-box-details (box-id uint))
  (map-get? boxes { box-id: box-id })
)

(define-read-only (get-box-contents-info (box-id uint))
  (map-get? box-contents { box-id: box-id })
)

(define-read-only (is-box-available (box-id uint))
  (let ((box-data (map-get? boxes { box-id: box-id })))
    (if (is-some box-data)
      (let ((status (get status (unwrap! box-data (err ERR-NOT-FOUND)))))
        (ok (is-eq status "available"))
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (register-deposit-box (rental-fee uint) (duration uint))
  (let ((box-id (var-get next-box-id)))
    (if (> rental-fee u0)
      (begin
        (map-set boxes
          { box-id: box-id }
          { owner: tx-sender, status: "active", rental-fee: rental-fee, created-at: burn-block-height, expires-at: (+ burn-block-height duration) }
        )
        (map-set box-contents
          { box-id: box-id }
          { item-count: u0, last-accessed: burn-block-height, description: "" }
        )
        (var-set next-box-id (+ box-id u1))
        (var-set total-boxes (+ (var-get total-boxes) u1))
        (ok box-id)
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

(define-public (rent-deposit-box (box-id uint))
  (let ((box-data (unwrap! (map-get? boxes { box-id: box-id }) (err ERR-NOT-FOUND))))
    (if (is-eq (get status box-data) "available")
      (begin
        (map-set boxes
          { box-id: box-id }
          { owner: tx-sender, status: "rented", rental-fee: (get rental-fee box-data), created-at: (get created-at box-data), expires-at: (+ burn-block-height u52560) }
        )
        (ok true)
      )
      (err ERR-BOX-RENTED)
    )
  )
)

(define-public (update-box-status (box-id uint) (new-status (string-ascii 10)))
  (let ((box-data (unwrap! (map-get? boxes { box-id: box-id }) (err ERR-NOT-FOUND))))
    (if (is-eq (get owner box-data) tx-sender)
      (begin
        (map-set boxes
          { box-id: box-id }
          { owner: (get owner box-data), status: new-status, rental-fee: (get rental-fee box-data), created-at: (get created-at box-data), expires-at: (get expires-at box-data) }
        )
        (ok true)
      )
      (err ERR-UNAUTHORIZED)
    )
  )
)

(define-public (log-box-access (box-id uint) (action (string-ascii 20)))
  (let ((box-data (unwrap! (map-get? boxes { box-id: box-id }) (err ERR-NOT-FOUND)))
        (contents-data (unwrap! (map-get? box-contents { box-id: box-id }) (err ERR-NOT-FOUND)))
        (access-num (+ (get item-count contents-data) u1)))
    (if (is-eq (get owner box-data) tx-sender)
      (begin
        (map-set access-logs
          { box-id: box-id, access-num: access-num }
          { accessor: tx-sender, access-time: burn-block-height, action: action }
        )
        (map-set box-contents
          { box-id: box-id }
          { item-count: access-num, last-accessed: burn-block-height, description: (get description contents-data) }
        )
        (ok true)
      )
      (err ERR-UNAUTHORIZED)
    )
  )
)

(define-public (close-deposit-box (box-id uint))
  (let ((box-data (unwrap! (map-get? boxes { box-id: box-id }) (err ERR-NOT-FOUND))))
    (if (is-eq (get owner box-data) tx-sender)
      (begin
        (map-set boxes
          { box-id: box-id }
          { owner: (get owner box-data), status: "closed", rental-fee: (get rental-fee box-data), created-at: (get created-at box-data), expires-at: (get expires-at box-data) }
        )
        (ok true)
      )
      (err ERR-UNAUTHORIZED)
    )
  )
)
