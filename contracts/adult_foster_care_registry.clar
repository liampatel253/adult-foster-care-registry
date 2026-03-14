;; title: adult_foster_care_registry
;; version: 1.0.0
;; summary: Smart contract for Adult Foster Care Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INACTIVE u403)

(define-data-var next-caregiver-id uint u1)
(define-data-var registry-owner principal tx-sender)
(define-data-var total-registered uint u0)

(define-map caregivers
  { caregiver-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    license-number: (string-ascii 50),
    status: (string-ascii 20),
    max-residents: uint,
    registered-at: uint,
    updated-at: uint
  }
)

(define-map residents
  { resident-id: uint }
  {
    caregiver-id: uint,
    name: (string-ascii 100),
    date-of-birth: uint,
    status: (string-ascii 20),
    registered-at: uint
  }
)

(define-map caregiver-index
  { owner: principal }
  { caregiver-id: uint }
)

(define-read-only (get-caregiver (caregiver-id uint))
  (map-get? caregivers { caregiver-id: caregiver-id })
)

(define-read-only (get-resident (resident-id uint))
  (map-get? residents { resident-id: resident-id })
)

(define-read-only (get-registry-stats)
  {
    total-caregivers: (var-get total-registered),
    next-id: (var-get next-caregiver-id)
  }
)

(define-public (register-caregiver (name (string-ascii 100)) (license-number (string-ascii 50)) (max-residents uint))
  (let ((caregiver-id (var-get next-caregiver-id)))
    (asserts! (> max-residents u0) (err ERR-INVALID-INPUT))
    (asserts! (is-none (map-get? caregiver-index { owner: tx-sender })) (err ERR-ALREADY-EXISTS))
    (map-set caregivers
      { caregiver-id: caregiver-id }
      {
        owner: tx-sender,
        name: name,
        license-number: license-number,
        status: "active",
        max-residents: max-residents,
        registered-at: burn-block-height,
        updated-at: burn-block-height
      }
    )
    (map-set caregiver-index { owner: tx-sender } { caregiver-id: caregiver-id })
    (var-set next-caregiver-id (+ caregiver-id u1))
    (var-set total-registered (+ (var-get total-registered) u1))
    (ok caregiver-id)
  )
)

(define-public (register-resident (caregiver-id uint) (name (string-ascii 100)) (date-of-birth uint))
  (let ((caregiver (map-get? caregivers { caregiver-id: caregiver-id })))
    (asserts! (is-some caregiver) (err ERR-NOT-FOUND))
    (asserts! (is-eq (get owner (unwrap-panic caregiver)) tx-sender) (err ERR-UNAUTHORIZED))
    (asserts! (is-eq (get status (unwrap-panic caregiver)) "active") (err ERR-INACTIVE))
    (let ((next-resident-id (+ caregiver-id u1000)))
      (map-set residents
        { resident-id: next-resident-id }
        {
          caregiver-id: caregiver-id,
          name: name,
          date-of-birth: date-of-birth,
          status: "active",
          registered-at: burn-block-height
        }
      )
      (ok next-resident-id)
    )
  )
)

(define-public (update-caregiver-status (caregiver-id uint) (new-status (string-ascii 20)))
  (let ((caregiver (map-get? caregivers { caregiver-id: caregiver-id })))
    (asserts! (is-some caregiver) (err ERR-NOT-FOUND))
    (asserts! (is-eq (get owner (unwrap-panic caregiver)) tx-sender) (err ERR-UNAUTHORIZED))
    (map-set caregivers
      { caregiver-id: caregiver-id }
      (merge (unwrap-panic caregiver) { status: new-status, updated-at: burn-block-height })
    )
    (ok true)
  )
)

(define-public (update-resident-status (resident-id uint) (new-status (string-ascii 20)))
  (let ((resident (map-get? residents { resident-id: resident-id })))
    (asserts! (is-some resident) (err ERR-NOT-FOUND))
    (let ((caregiver (map-get? caregivers { caregiver-id: (get caregiver-id (unwrap-panic resident)) })))
      (asserts! (is-some caregiver) (err ERR-NOT-FOUND))
      (asserts! (is-eq (get owner (unwrap-panic caregiver)) tx-sender) (err ERR-UNAUTHORIZED))
      (map-set residents
        { resident-id: resident-id }
        (merge (unwrap-panic resident) { status: new-status })
      )
      (ok true)
    )
  )
)
