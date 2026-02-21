;; title: community_radio_station_licensing
;; version: 1.0.0
;; summary: Smart contract for Community Radio Station Licensing

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-LICENSE u400)
(define-constant ERR-EXPIRED u410)
(define-constant ERR-ALREADY-EXISTS u409)

(define-constant CONTRACT-OWNER tx-sender)
(define-data-var license-counter uint u0)

(define-map stations
  { station-id: uint }
  { 
    owner: principal,
    call-sign: (string-ascii 10),
    frequency: uint,
    status: (string-ascii 20),
    license-expiry: uint,
    created-at: uint
  }
)

(define-map license-applications
  { app-id: uint }
  { 
    applicant: principal,
    call-sign: (string-ascii 10),
    frequency: uint,
    status: (string-ascii 20),
    submitted-at: uint
  }
)

(define-map frequency-registry
  { frequency: uint }
  { station-id: uint, reserved: bool }
)

(define-read-only (get-station (station-id uint))
  (map-get? stations { station-id: station-id })
)

(define-read-only (get-license-application (app-id uint))
  (map-get? license-applications { app-id: app-id })
)

(define-read-only (is-frequency-available (frequency uint))
  (match (map-get? frequency-registry { frequency: frequency })
    freq-data (not (get reserved freq-data))
    true
  )
)

(define-public (submit-license-application (call-sign (string-ascii 10)) (frequency uint))
  (let 
    (
      (current-app-id (var-get license-counter))
      (current-height burn-block-height)
      (available (is-frequency-available frequency))
    )
    (if (not available)
      (err ERR-INVALID-LICENSE)
      (begin
        (map-set license-applications
          { app-id: current-app-id }
          { 
            applicant: tx-sender,
            call-sign: call-sign,
            frequency: frequency,
            status: "pending",
            submitted-at: current-height
          }
        )
        (var-set license-counter (+ current-app-id u1))
        (ok current-app-id)
      )
    )
  )
)

(define-public (issue-license (app-id uint) (license-duration uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
    (let
      (
        (application (unwrap! (map-get? license-applications { app-id: app-id }) (err ERR-NOT-FOUND)))
        (station-id app-id)
        (expiry (+ burn-block-height license-duration))
      )
      (begin
        (map-set stations
          { station-id: station-id }
          { 
            owner: (get applicant application),
            call-sign: (get call-sign application),
            frequency: (get frequency application),
            status: "active",
            license-expiry: expiry,
            created-at: burn-block-height
          }
        )
        (map-set frequency-registry
          { frequency: (get frequency application) }
          { station-id: station-id, reserved: true }
        )
        (map-set license-applications
          { app-id: app-id }
          (merge application { status: "approved" })
        )
        (ok station-id)
      )
    )
  )
)

(define-public (renew-license (station-id uint) (additional-duration uint))
  (let
    (
      (station (unwrap! (map-get? stations { station-id: station-id }) (err ERR-NOT-FOUND)))
      (new-expiry (+ (get license-expiry station) additional-duration))
    )
    (begin
      (asserts! (is-eq tx-sender (get owner station)) (err ERR-UNAUTHORIZED))
      (asserts! (>= (get license-expiry station) burn-block-height) (err ERR-EXPIRED))
      (map-set stations
        { station-id: station-id }
        (merge station { license-expiry: new-expiry })
      )
      (ok new-expiry)
    )
  )
)

(define-public (revoke-license (station-id uint))
  (let
    (
      (station (unwrap! (map-get? stations { station-id: station-id }) (err ERR-NOT-FOUND)))
    )
    (begin
      (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
      (map-set stations
        { station-id: station-id }
        (merge station { status: "revoked" })
      )
      (map-set frequency-registry
        { frequency: (get frequency station) }
        { station-id: station-id, reserved: false }
      )
      (ok true)
    )
  )
)
