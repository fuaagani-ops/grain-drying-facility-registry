;; title: grain_drying_facility_registry
;; version: 1.0.0
;; summary: Smart contract for Grain Drying Facility Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-CAPACITY-EXCEEDED u413)

(define-map facilities
  { facility-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    location: (string-ascii 100),
    capacity: uint,
    current-load: uint,
    status: (string-ascii 20),
    created-at: uint,
    last-updated: uint
  }
)

(define-map facility-owners
  { owner: principal }
  { facility-count: uint }
)

(define-data-var next-facility-id uint u1)
(define-data-var total-facilities uint u0)

(define-public (register-facility
  (name (string-ascii 100))
  (location (string-ascii 100))
  (capacity uint)
)
  (let (
    (facility-id (var-get next-facility-id))
    (owner tx-sender)
  )
    (asserts! (> capacity u0) (err ERR-INVALID-INPUT))
    (map-set facilities
      { facility-id: facility-id }
      {
        owner: owner,
        name: name,
        location: location,
        capacity: capacity,
        current-load: u0,
        status: "active",
        created-at: burn-block-height,
        last-updated: burn-block-height
      }
    )
    (map-set facility-owners
      { owner: owner }
      { facility-count: (+ (get-owner-facility-count owner) u1) }
    )
    (var-set next-facility-id (+ facility-id u1))
    (var-set total-facilities (+ (var-get total-facilities) u1))
    (ok facility-id)
  )
)

(define-public (update-current-load
  (facility-id uint)
  (new-load uint)
)
  (let (
    (facility (map-get? facilities { facility-id: facility-id }))
  )
    (asserts! (is-some facility) (err ERR-NOT-FOUND))
    (asserts!
      (is-eq tx-sender (get owner (unwrap-panic facility)))
      (err ERR-UNAUTHORIZED)
    )
    (asserts!
      (<= new-load (get capacity (unwrap-panic facility)))
      (err ERR-CAPACITY-EXCEEDED)
    )
    (map-set facilities
      { facility-id: facility-id }
      (merge (unwrap-panic facility) { current-load: new-load, last-updated: burn-block-height })
    )
    (ok true)
  )
)

(define-public (update-facility-status
  (facility-id uint)
  (new-status (string-ascii 20))
)
  (let (
    (facility (map-get? facilities { facility-id: facility-id }))
  )
    (asserts! (is-some facility) (err ERR-NOT-FOUND))
    (asserts!
      (is-eq tx-sender (get owner (unwrap-panic facility)))
      (err ERR-UNAUTHORIZED)
    )
    (map-set facilities
      { facility-id: facility-id }
      (merge (unwrap-panic facility) { status: new-status, last-updated: burn-block-height })
    )
    (ok true)
  )
)

(define-read-only (get-facility (facility-id uint))
  (map-get? facilities { facility-id: facility-id })
)

(define-read-only (get-facility-capacity-utilization (facility-id uint))
  (let (
    (facility (map-get? facilities { facility-id: facility-id }))
  )
    (if (is-some facility)
      (ok (/ (* (get current-load (unwrap-panic facility)) u100) (get capacity (unwrap-panic facility))))
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-owner-facility-count (owner principal))
  (match (map-get? facility-owners { owner: owner })
    facility-data (get facility-count facility-data)
    u0
  )
)

(define-read-only (get-total-facilities)
  (var-get total-facilities)
)
