;; title: heritage_property_preservation_registry
;; version: 1.0.0
;; summary: Smart contract for Heritage Property Preservation Registry

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-REGISTERED u409)
(define-constant ERR-INVALID-DATA u400)

(define-data-var total-properties uint u0)
(define-data-var registry-active bool true)

(define-map properties
  { property-id: uint }
  {
    owner: principal,
    address: (string-ascii 256),
    registration-block: uint,
    heritage-status: (string-ascii 50),
    preservation-level: uint,
    last-inspection: uint
  }
)

(define-map property-inspections
  { property-id: uint, inspection-id: uint }
  {
    inspector: principal,
    inspection-date: uint,
    findings: (string-ascii 512),
    status-code: uint
  }
)

(define-map property-owners
  { owner: principal }
  { property-count: uint }
)

(define-read-only (get-property-details (property-id uint))
  (map-get? properties { property-id: property-id })
)

(define-read-only (get-total-properties)
  (var-get total-properties)
)

(define-read-only (get-owner-property-count (owner principal))
  (default-to { property-count: u0 } (map-get? property-owners { owner: owner }))
)

(define-public (register-property
  (address (string-ascii 256))
  (heritage-status (string-ascii 50))
  (preservation-level uint)
)
  (let
    (
      (property-id (+ (var-get total-properties) u1))
      (current-owner-data (get-owner-property-count tx-sender))
    )
    (if (and
      (> (len address) u0)
      (> (len heritage-status) u0)
      (<= preservation-level u10)
    )
      (begin
        (map-set properties
          { property-id: property-id }
          {
            owner: tx-sender,
            address: address,
            registration-block: burn-block-height,
            heritage-status: heritage-status,
            preservation-level: preservation-level,
            last-inspection: u0
          }
        )
        (map-set property-owners
          { owner: tx-sender }
          { property-count: (+ (get property-count current-owner-data) u1) }
        )
        (var-set total-properties property-id)
        (ok property-id)
      )
      (err ERR-INVALID-DATA)
    )
  )
)

(define-public (update-preservation-level
  (property-id uint)
  (new-level uint)
)
  (let ((property (map-get? properties { property-id: property-id })))
    (if (is-none property)
      (err ERR-NOT-FOUND)
      (if (not (is-eq (get owner (unwrap-panic property)) tx-sender))
        (err ERR-UNAUTHORIZED)
        (if (> new-level u10)
          (err ERR-INVALID-DATA)
          (begin
            (map-set properties
              { property-id: property-id }
              (merge (unwrap-panic property) { preservation-level: new-level })
            )
            (ok true)
          )
        )
      )
    )
  )
)

(define-public (record-inspection
  (property-id uint)
  (findings (string-ascii 512))
  (status-code uint)
)
  (let ((property (map-get? properties { property-id: property-id })))
    (if (is-none property)
      (err ERR-NOT-FOUND)
      (if (> status-code u5)
        (err ERR-INVALID-DATA)
        (begin
          (map-set property-inspections
            { property-id: property-id, inspection-id: (+ property-id burn-block-height) }
            {
              inspector: tx-sender,
              inspection-date: burn-block-height,
              findings: findings,
              status-code: status-code
            }
          )
          (map-set properties
            { property-id: property-id }
            (merge (unwrap-panic property) { last-inspection: burn-block-height })
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (deactivate-registry)
  (if (not (is-eq tx-sender CONTRACT-OWNER))
    (err ERR-UNAUTHORIZED)
    (begin
      (var-set registry-active false)
      (ok true)
    )
  )
)
