
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-INVALID-PRODUCT (err u101))
(define-constant ERR-INVALID-FORMULARY (err u102))
(define-constant ERR-CONVERSION-FAILED (err u103))
(define-constant ERR-COMPLIANCE-CHECK (err u104))
(define-constant ERR-PRODUCT-EXISTS (err u105))

(define-data-var next-product-id uint u1)
(define-data-var next-formulary-id uint u1)
(define-data-var next-conversion-id uint u1)
(define-data-var conversion-progress uint u0)

(define-map products
  { product-id: uint }
  { product-name: (string-ascii 256), category: (string-ascii 64), supplier: principal, cost: uint, quality-score: uint, status: (string-ascii 32) })

(define-map formularies
  { formulary-id: uint }
  { created-by: principal, product-list: (string-ascii 512), standardization-level: uint, compliance-status: (string-ascii 32) })

(define-map conversions
  { conversion-id: uint }
  { old-product-id: uint, new-product-id: uint, target-date: uint, affected-units: uint, status: (string-ascii 32), completion-percent: uint })

(define-map product-ratings
  { product-id: uint }
  { rating: uint, review-count: uint, compliance-certified: bool })

(define-public (register-product (name (string-ascii 256)) (category (string-ascii 64)) (cost uint) (quality uint))
  (let ((product-id (var-get next-product-id)))
    (asserts! (> cost u0) ERR-INVALID-PRODUCT)
    (asserts! (<= quality u100) ERR-INVALID-PRODUCT)
    (map-set products
      { product-id: product-id }
      { product-name: name, category: category, supplier: tx-sender, cost: cost, quality-score: quality, status: "active" })
    (map-set product-ratings
      { product-id: product-id }
      { rating: u0, review-count: u0, compliance-certified: false })
    (var-set next-product-id (+ product-id u1))
    (ok product-id)))

(define-public (create-formulary (product-ids (string-ascii 512)) (standardization-level uint))
  (let ((formulary-id (var-get next-formulary-id)))
    (asserts! (<= standardization-level u100) ERR-INVALID-FORMULARY)
    (map-set formularies
      { formulary-id: formulary-id }
      { created-by: tx-sender, product-list: product-ids, standardization-level: standardization-level, compliance-status: "pending" })
    (var-set next-formulary-id (+ formulary-id u1))
    (ok formulary-id)))

(define-public (initiate-conversion (old-product-id uint) (new-product-id uint) (affected-units uint) (days-to-complete uint))
  (let ((conversion-id (var-get next-conversion-id))
        (old-product (map-get? products { product-id: old-product-id }))
        (new-product (map-get? products { product-id: new-product-id })))
    (asserts! (is-some old-product) ERR-INVALID-PRODUCT)
    (asserts! (is-some new-product) ERR-INVALID-PRODUCT)
    (asserts! (> affected-units u0) ERR-CONVERSION-FAILED)
    (map-set conversions
      { conversion-id: conversion-id }
      { old-product-id: old-product-id, new-product-id: new-product-id, target-date: days-to-complete, affected-units: affected-units, status: "pending", completion-percent: u0 })
    (var-set next-conversion-id (+ conversion-id u1))
    (ok conversion-id)))

(define-public (update-conversion-progress (conversion-id uint) (progress-percent uint))
  (let ((conversion (map-get? conversions { conversion-id: conversion-id })))
    (asserts! (is-some conversion) ERR-CONVERSION-FAILED)
    (asserts! (<= progress-percent u100) ERR-CONVERSION-FAILED)
    (let ((current-conversion (unwrap-panic conversion)))
      (map-set conversions
        { conversion-id: conversion-id }
        (merge current-conversion { completion-percent: progress-percent, status: "in-progress" }))
      (var-set conversion-progress progress-percent)
      (ok progress-percent))))

(define-public (verify-compliance (product-id uint))
  (let ((product (map-get? products { product-id: product-id }))
        (rating (map-get? product-ratings { product-id: product-id })))
    (asserts! (is-some product) ERR-INVALID-PRODUCT)
    (asserts! (is-some rating) ERR-COMPLIANCE-CHECK)
    (let ((current-rating (unwrap-panic rating)))
      (map-set product-ratings
        { product-id: product-id }
        (merge current-rating { compliance-certified: true }))
      (ok true))))

(define-public (complete-conversion (conversion-id uint))
  (let ((conversion (map-get? conversions { conversion-id: conversion-id })))
    (asserts! (is-some conversion) ERR-CONVERSION-FAILED)
    (let ((current-conversion (unwrap-panic conversion)))
      (map-set conversions
        { conversion-id: conversion-id }
        (merge current-conversion { status: "completed", completion-percent: u100 }))
      (ok true))))

(define-read-only (get-product (product-id uint))
  (map-get? products { product-id: product-id }))

(define-read-only (get-product-rating (product-id uint))
  (map-get? product-ratings { product-id: product-id }))

(define-read-only (get-formulary (formulary-id uint))
  (map-get? formularies { formulary-id: formulary-id }))

(define-read-only (get-conversion (conversion-id uint))
  (map-get? conversions { conversion-id: conversion-id }))

(define-read-only (get-conversion-progress)
  (var-get conversion-progress))

