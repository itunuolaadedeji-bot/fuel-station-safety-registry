;; title: fuel_station_safety_registry
;; version: 1.0.0
;; summary: Smart contract for Fuel Station Safety Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-STATUS u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant STATION-OWNER tx-sender)

(define-map stations
  { station-id: uint }
  {
    name: (string-ascii 100),
    location: (string-ascii 200),
    safety-rating: uint,
    last-inspection: uint,
    is-active: bool,
    owner: principal
  }
)

(define-map inspections
  { inspection-id: uint }
  {
    station-id: uint,
    inspector: principal,
    inspection-date: uint,
    violations-found: uint,
    passed: bool,
    notes: (string-ascii 300)
  }
)

(define-map station-counter
  { dummy: bool }
  { count: uint }
)

(define-map inspection-counter
  { dummy: bool }
  { count: uint }
)

(define-data-var contract-owner principal tx-sender)

(define-private (get-next-station-id)
  (let ((current (map-get? station-counter { dummy: true })))
    (match current
      counter (+ (get count counter) u1)
      u1
    )
  )
)

(define-private (get-next-inspection-id)
  (let ((current (map-get? inspection-counter { dummy: true })))
    (match current
      counter (+ (get count counter) u1)
      u1
    )
  )
)

(define-public (register-station (name (string-ascii 100)) (location (string-ascii 200)))
  (let ((station-id (get-next-station-id)))
    (match (map-get? stations { station-id: station-id })
      existing (err ERR-ALREADY-EXISTS)
      (begin
        (map-set stations
          { station-id: station-id }
          {
            name: name,
            location: location,
            safety-rating: u100,
            last-inspection: burn-block-height,
            is-active: true,
            owner: tx-sender
          }
        )
        (map-set station-counter { dummy: true } { count: station-id })
        (ok station-id)
      )
    )
  )
)

(define-public (submit-inspection (station-id uint) (violations uint) (passed bool) (notes (string-ascii 300)))
  (let ((station (map-get? stations { station-id: station-id })))
    (match station
      s
        (if (is-eq (get owner s) tx-sender)
          (let ((inspection-id (get-next-inspection-id)))
            (map-set inspections
              { inspection-id: inspection-id }
              {
                station-id: station-id,
                inspector: tx-sender,
                inspection-date: burn-block-height,
                violations-found: violations,
                passed: passed,
                notes: notes
              }
            )
            (map-set inspection-counter { dummy: true } { count: inspection-id })
            (let ((new-rating (if passed u100 (- u100 (* violations u5)))))
              (map-set stations
                { station-id: station-id }
                (merge s { safety-rating: new-rating, last-inspection: burn-block-height })
              )
            )
            (ok inspection-id)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (deactivate-station (station-id uint))
  (let ((station (map-get? stations { station-id: station-id })))
    (match station
      s
        (if (is-eq (get owner s) tx-sender)
          (begin
            (map-set stations
              { station-id: station-id }
              (merge s { is-active: false })
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-station-info (station-id uint))
  (map-get? stations { station-id: station-id })
)

(define-read-only (get-inspection-record (inspection-id uint))
  (map-get? inspections { inspection-id: inspection-id })
)

(define-read-only (get-station-safety-rating (station-id uint))
  (let ((station (map-get? stations { station-id: station-id })))
    (match station
      s (ok (get safety-rating s))
      (err ERR-NOT-FOUND)
    )
  )
)
