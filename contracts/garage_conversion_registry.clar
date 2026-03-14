;; title: garage_conversion_registry
;; version: 1.0.0
;; summary: Smart contract for Garage Conversion Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-STATUS u400)
(define-constant ERR-DUPLICATE u409)
(define-constant CONTRACT-OWNER tx-sender)

(define-data-var next-conversion-id uint u0)

(define-map conversions
  { id: uint }
  {
    owner: principal,
    property-address: (string-ascii 100),
    status: (string-ascii 20),
    sqft: uint,
    permitted: bool,
    created-block: uint,
    updated-block: uint
  }
)

(define-map owner-conversions
  { owner: principal }
  { conversion-ids: (list 100 uint) }
)

(define-map permits
  { id: uint }
  {
    permit-number: (string-ascii 50),
    issued-date: uint,
    inspector: principal,
    notes: (string-ascii 200)
  }
)

(define-read-only (get-conversion (conversion-id uint))
  (map-get? conversions { id: conversion-id })
)

(define-read-only (get-conversion-status (conversion-id uint))
  (let
    ((conversion (map-get? conversions { id: conversion-id })))
    (if (is-some conversion)
      (ok (get status (unwrap! conversion (err ERR-NOT-FOUND))))
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-owner-conversion-count (owner principal))
  (let
    ((owner-data (map-get? owner-conversions { owner: owner })))
    (if (is-some owner-data)
      (ok (len (get conversion-ids (unwrap! owner-data (err ERR-NOT-FOUND)))))
      (ok u0)
    )
  )
)

(define-public (register-conversion (property-address (string-ascii 100)) (sqft uint))
  (let
    ((conversion-id (var-get next-conversion-id)))
    (map-set conversions
      { id: conversion-id }
      {
        owner: tx-sender,
        property-address: property-address,
        status: "pending",
        sqft: sqft,
        permitted: false,
        created-block: burn-block-height,
        updated-block: burn-block-height
      }
    )
    (var-set next-conversion-id (+ conversion-id u1))
    (ok conversion-id)
  )
)

(define-public (update-conversion-status (conversion-id uint) (new-status (string-ascii 20)))
  (let
    ((conversion (map-get? conversions { id: conversion-id })))
    (if (is-none conversion)
      (err ERR-NOT-FOUND)
      (let
        ((current (unwrap! conversion (err ERR-NOT-FOUND))))
        (if (not (is-eq (get owner current) tx-sender))
          (err ERR-UNAUTHORIZED)
          (begin
            (map-set conversions
              { id: conversion-id }
              (merge current { status: new-status, updated-block: burn-block-height })
            )
            (ok true)
          )
        )
      )
    )
  )
)

(define-public (issue-permit (conversion-id uint) (permit-number (string-ascii 50)) (notes (string-ascii 200)))
  (let
    ((conversion (map-get? conversions { id: conversion-id })))
    (if (is-none conversion)
      (err ERR-NOT-FOUND)
      (begin
        (map-set permits
          { id: conversion-id }
          {
            permit-number: permit-number,
            issued-date: burn-block-height,
            inspector: tx-sender,
            notes: notes
          }
        )
        (let
          ((current (unwrap! conversion (err ERR-NOT-FOUND))))
          (map-set conversions
            { id: conversion-id }
            (merge current { permitted: true, status: "approved", updated-block: burn-block-height })
          )
        )
        (ok true)
      )
    )
  )
)

(define-public (get-permit (conversion-id uint))
  (let
    ((permit (map-get? permits { id: conversion-id })))
    (if (is-some permit)
      (ok permit)
      (err ERR-NOT-FOUND)
    )
  )
)
