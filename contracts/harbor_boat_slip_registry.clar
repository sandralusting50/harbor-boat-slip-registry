;; title: harbor_boat_slip_registry
;; version: 1.0.0
;; summary: Smart contract for Harbor Boat Slip Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-SLIP u400)

(define-data-var slip-counter uint u0)
(define-data-var harbor-owner principal tx-sender)

(define-map boat-slips
  { slip-id: uint }
  { 
    owner: principal,
    boat-name: (string-ascii 50),
    boat-length: uint,
    registration-fee: uint,
    created-at: uint,
    active: bool
  }
)

(define-map slip-occupancy
  { slip-id: uint }
  {
    occupied: bool,
    current-tenant: principal,
    lease-start: uint,
    lease-end: uint
  }
)

(define-map harbor-fees
  { fee-type: (string-ascii 20) }
  { amount: uint }
)

(define-read-only (get-slip-details (slip-id uint))
  (map-get? boat-slips { slip-id: slip-id })
)

(define-read-only (is-slip-available (slip-id uint))
  (let ((occupancy (map-get? slip-occupancy { slip-id: slip-id })))
    (if (is-some occupancy)
      (ok (not (get occupied (unwrap! occupancy (err ERR-NOT-FOUND)))))
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-all-slips-count)
  (ok (var-get slip-counter))
)

(define-public (register-boat-slip (boat-name (string-ascii 50)) (boat-length uint) (registration-fee uint))
  (let ((new-slip-id (+ (var-get slip-counter) u1)))
    (map-set boat-slips
      { slip-id: new-slip-id }
      {
        owner: tx-sender,
        boat-name: boat-name,
        boat-length: boat-length,
        registration-fee: registration-fee,
        created-at: burn-block-height,
        active: true
      }
    )
    (map-set slip-occupancy
      { slip-id: new-slip-id }
      {
        occupied: false,
        current-tenant: tx-sender,
        lease-start: u0,
        lease-end: u0
      }
    )
    (var-set slip-counter new-slip-id)
    (ok new-slip-id)
  )
)

(define-public (lease-slip (slip-id uint) (tenant principal) (lease-duration uint))
  (let ((slip (map-get? boat-slips { slip-id: slip-id }))
        (occupancy (map-get? slip-occupancy { slip-id: slip-id })))
    (if (and (is-some slip) (is-some occupancy))
      (let ((slip-data (unwrap! slip (err ERR-NOT-FOUND)))
            (occ-data (unwrap! occupancy (err ERR-NOT-FOUND))))
        (if (not (is-eq tx-sender (get owner slip-data)))
          (err ERR-UNAUTHORIZED)
          (if (get occupied occ-data)
            (err u409)
            (begin
              (map-set slip-occupancy
                { slip-id: slip-id }
                {
                  occupied: true,
                  current-tenant: tenant,
                  lease-start: burn-block-height,
                  lease-end: (+ burn-block-height lease-duration)
                }
              )
              (ok true)
            )
          )
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (release-slip (slip-id uint))
  (let ((occupancy (map-get? slip-occupancy { slip-id: slip-id })))
    (if (is-none occupancy)
      (err ERR-NOT-FOUND)
      (let ((occ-data (unwrap! occupancy (err ERR-NOT-FOUND))))
        (if (not (is-eq tx-sender (get current-tenant occ-data)))
          (err ERR-UNAUTHORIZED)
          (begin
            (map-set slip-occupancy
              { slip-id: slip-id }
              {
                occupied: false,
                current-tenant: tx-sender,
                lease-start: u0,
                lease-end: u0
              }
            )
            (ok true)
          )
        )
      )
    )
  )
)

(define-public (deactivate-slip (slip-id uint))
  (let ((slip (map-get? boat-slips { slip-id: slip-id })))
    (if (is-none slip)
      (err ERR-NOT-FOUND)
      (let ((slip-data (unwrap! slip (err ERR-NOT-FOUND))))
        (if (not (is-eq tx-sender (get owner slip-data)))
          (err ERR-UNAUTHORIZED)
          (begin
            (map-set boat-slips
              { slip-id: slip-id }
              (merge slip-data { active: false })
            )
            (ok true)
          )
        )
      )
    )
  )
)
