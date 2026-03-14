;; title: crop_duster_pilot_registry
;; version: 1.0.0
;; summary: Smart contract for Crop Duster Pilot Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-LICENSE u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-EXPIRED u410)

(define-constant CONTRACT-OWNER tx-sender)

(define-data-var total-pilots uint u0)
(define-data-var total-operations uint u0)

(define-map pilots
  { pilot-id: uint }
  {
    name: (string-ascii 100),
    license-number: (string-ascii 50),
    license-expiry: uint,
    hours-flown: uint,
    registration-date: uint,
    active: bool,
    owner: principal
  }
)

(define-map operations
  { operation-id: uint }
  {
    pilot-id: uint,
    field-location: (string-ascii 100),
    crop-type: (string-ascii 50),
    area-acres: uint,
    operation-date: uint,
    completed: bool
  }
)

(define-map pilot-certifications
  { pilot-id: uint }
  {
    crop-spray: bool,
    aerial-seeding: bool,
    insecticide-application: bool,
    last-training-date: uint
  }
)

(define-public (register-pilot (name (string-ascii 100)) (license-num (string-ascii 50)) (expiry-block uint))
  (let ((pilot-id (+ (var-get total-pilots) u1)))
    (if (> expiry-block burn-block-height)
      (begin
        (map-set pilots
          { pilot-id: pilot-id }
          {
            name: name,
            license-number: license-num,
            license-expiry: expiry-block,
            hours-flown: u0,
            registration-date: burn-block-height,
            active: true,
            owner: tx-sender
          }
        )
        (map-set pilot-certifications
          { pilot-id: pilot-id }
          {
            crop-spray: false,
            aerial-seeding: false,
            insecticide-application: false,
            last-training-date: u0
          }
        )
        (var-set total-pilots pilot-id)
        (ok pilot-id)
      )
      (err ERR-INVALID-LICENSE)
    )
  )
)

(define-public (log-flight-hours (pilot-id uint) (hours-to-add uint))
  (let ((pilot (map-get? pilots { pilot-id: pilot-id })))
    (match pilot
      pilot-data
      (if (is-eq (get owner pilot-data) tx-sender)
        (begin
          (map-set pilots
            { pilot-id: pilot-id }
            (merge pilot-data { hours-flown: (+ (get hours-flown pilot-data) hours-to-add) })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (record-operation (pilot-id uint) (location (string-ascii 100)) (crop-type (string-ascii 50)) (acres uint))
  (let ((operation-id (+ (var-get total-operations) u1)))
    (match (map-get? pilots { pilot-id: pilot-id })
      pilot-data
      (if (and (get active pilot-data) (< burn-block-height (get license-expiry pilot-data)))
        (begin
          (map-set operations
            { operation-id: operation-id }
            {
              pilot-id: pilot-id,
              field-location: location,
              crop-type: crop-type,
              area-acres: acres,
              operation-date: burn-block-height,
              completed: false
            }
          )
          (var-set total-operations operation-id)
          (ok operation-id)
        )
        (err ERR-EXPIRED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (update-certification (pilot-id uint) (cert-type (string-ascii 30)) (certified bool))
  (let ((certs (map-get? pilot-certifications { pilot-id: pilot-id })))
    (match certs
      cert-data
      (if (or (is-eq cert-type "crop-spray") (is-eq cert-type "aerial-seeding") (is-eq cert-type "insecticide-application"))
        (begin
          (map-set pilot-certifications
            { pilot-id: pilot-id }
            (merge cert-data
              (if (is-eq cert-type "crop-spray")
                { crop-spray: certified, aerial-seeding: (get aerial-seeding cert-data), insecticide-application: (get insecticide-application cert-data) }
                (if (is-eq cert-type "aerial-seeding")
                  { crop-spray: (get crop-spray cert-data), aerial-seeding: certified, insecticide-application: (get insecticide-application cert-data) }
                  { crop-spray: (get crop-spray cert-data), aerial-seeding: (get aerial-seeding cert-data), insecticide-application: certified }
                )
              )
            )
          )
          (ok true)
        )
        (err ERR-INVALID-LICENSE)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (deactivate-pilot (pilot-id uint))
  (let ((pilot (map-get? pilots { pilot-id: pilot-id })))
    (match pilot
      pilot-data
      (if (is-eq (get owner pilot-data) tx-sender)
        (begin
          (map-set pilots
            { pilot-id: pilot-id }
            (merge pilot-data { active: false })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-pilot-info (pilot-id uint))
  (map-get? pilots { pilot-id: pilot-id })
)

(define-read-only (get-pilot-certifications (pilot-id uint))
  (map-get? pilot-certifications { pilot-id: pilot-id })
)

(define-read-only (get-operation-details (operation-id uint))
  (map-get? operations { operation-id: operation-id })
)
