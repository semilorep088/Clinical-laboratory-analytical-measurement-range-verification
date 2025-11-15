;; Clinical Laboratory Analytical Measurement Range Verification Contract
;; This contract manages the verification of analytical measurement ranges for laboratory instruments

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-invalid-status (err u104))
(define-constant err-invalid-range (err u105))

;; Data Variables
(define-data-var instrument-id-nonce uint u0)
(define-data-var verification-id-nonce uint u0)
(define-data-var laboratory-count uint u0)

;; Data Maps
(define-map laboratories
  { lab-id: uint }
  {
    name: (string-ascii 100),
    administrator: principal,
    active: bool,
    certification: (string-ascii 50),
    registered-at: uint
  }
)

(define-map instruments
  { instrument-id: uint }
  {
    lab-id: uint,
    instrument-name: (string-ascii 100),
    manufacturer: (string-ascii 100),
    model: (string-ascii 100),
    serial-number: (string-ascii 50),
    test-type: (string-ascii 100),
    measurement-unit: (string-ascii 20),
    min-range: uint,
    max-range: uint,
    active: bool,
    registered-at: uint,
    registered-by: principal
  }
)

(define-map verifications
  { verification-id: uint }
  {
    instrument-id: uint,
    verification-date: uint,
    performed-by: principal,
    verification-type: (string-ascii 50),
    sample-count: uint,
    acceptance-criteria: (string-ascii 200),
    result-status: (string-ascii 20),
    notes: (string-ascii 500),
    approved: bool,
    approved-by: (optional principal),
    approved-at: (optional uint)
  }
)

(define-map verification-data-points
  { verification-id: uint, point-index: uint }
  {
    expected-value: uint,
    measured-value: uint,
    deviation: int,
    within-tolerance: bool
  }
)

(define-map linearity-assessments
  { verification-id: uint }
  {
    correlation-coefficient: uint,
    slope: uint,
    intercept: int,
    passes-linearity: bool,
    assessment-notes: (string-ascii 300)
  }
)

(define-map authorized-personnel
  { lab-id: uint, user: principal }
  { role: (string-ascii 50), active: bool }
)

;; Authorization Functions
(define-private (is-contract-owner)
  (is-eq tx-sender contract-owner)
)

(define-private (is-lab-admin (lab-id uint))
  (match (map-get? laboratories { lab-id: lab-id })
    lab (is-eq tx-sender (get administrator lab))
    false
  )
)

(define-private (is-authorized-personnel (lab-id uint))
  (match (map-get? authorized-personnel { lab-id: lab-id, user: tx-sender })
    auth (get active auth)
    false
  )
)

;; Laboratory Management Functions
(define-public (register-laboratory (name (string-ascii 100)) (admin principal) (certification (string-ascii 50)))
  (let
    (
      (new-lab-id (+ (var-get laboratory-count) u1))
    )
    (asserts! (is-contract-owner) err-owner-only)
    (map-set laboratories
      { lab-id: new-lab-id }
      {
        name: name,
        administrator: admin,
        active: true,
        certification: certification,
        registered-at: block-height
      }
    )
    (var-set laboratory-count new-lab-id)
    (ok new-lab-id)
  )
)

(define-public (add-authorized-personnel (lab-id uint) (user principal) (role (string-ascii 50)))
  (begin
    (asserts! (is-lab-admin lab-id) err-unauthorized)
    (asserts! (is-some (map-get? laboratories { lab-id: lab-id })) err-not-found)
    (ok (map-set authorized-personnel
      { lab-id: lab-id, user: user }
      { role: role, active: true }
    ))
  )
)

(define-public (deactivate-personnel (lab-id uint) (user principal))
  (begin
    (asserts! (is-lab-admin lab-id) err-unauthorized)
    (match (map-get? authorized-personnel { lab-id: lab-id, user: user })
      auth (ok (map-set authorized-personnel
        { lab-id: lab-id, user: user }
        { role: (get role auth), active: false }
      ))
      err-not-found
    )
  )
)

;; Instrument Management Functions
(define-public (register-instrument 
  (lab-id uint)
  (instrument-name (string-ascii 100))
  (manufacturer (string-ascii 100))
  (model (string-ascii 100))
  (serial-number (string-ascii 50))
  (test-type (string-ascii 100))
  (measurement-unit (string-ascii 20))
  (min-range uint)
  (max-range uint)
)
  (let
    (
      (new-instrument-id (+ (var-get instrument-id-nonce) u1))
    )
    (asserts! (or (is-lab-admin lab-id) (is-authorized-personnel lab-id)) err-unauthorized)
    (asserts! (< min-range max-range) err-invalid-range)
    (map-set instruments
      { instrument-id: new-instrument-id }
      {
        lab-id: lab-id,
        instrument-name: instrument-name,
        manufacturer: manufacturer,
        model: model,
        serial-number: serial-number,
        test-type: test-type,
        measurement-unit: measurement-unit,
        min-range: min-range,
        max-range: max-range,
        active: true,
        registered-at: block-height,
        registered-by: tx-sender
      }
    )
    (var-set instrument-id-nonce new-instrument-id)
    (ok new-instrument-id)
  )
)

(define-public (deactivate-instrument (instrument-id uint))
  (match (map-get? instruments { instrument-id: instrument-id })
    instrument
    (begin
      (asserts! (or (is-lab-admin (get lab-id instrument)) (is-authorized-personnel (get lab-id instrument))) err-unauthorized)
      (ok (map-set instruments
        { instrument-id: instrument-id }
        (merge instrument { active: false })
      ))
    )
    err-not-found
  )
)

;; Verification Functions
(define-public (create-verification
  (instrument-id uint)
  (verification-type (string-ascii 50))
  (sample-count uint)
  (acceptance-criteria (string-ascii 200))
  (notes (string-ascii 500))
)
  (let
    (
      (new-verification-id (+ (var-get verification-id-nonce) u1))
      (instrument (unwrap! (map-get? instruments { instrument-id: instrument-id }) err-not-found))
    )
    (asserts! (or (is-lab-admin (get lab-id instrument)) (is-authorized-personnel (get lab-id instrument))) err-unauthorized)
    (map-set verifications
      { verification-id: new-verification-id }
      {
        instrument-id: instrument-id,
        verification-date: block-height,
        performed-by: tx-sender,
        verification-type: verification-type,
        sample-count: sample-count,
        acceptance-criteria: acceptance-criteria,
        result-status: "pending",
        notes: notes,
        approved: false,
        approved-by: none,
        approved-at: none
      }
    )
    (var-set verification-id-nonce new-verification-id)
    (ok new-verification-id)
  )
)

(define-public (add-verification-data-point
  (verification-id uint)
  (point-index uint)
  (expected-value uint)
  (measured-value uint)
)
  (let
    (
      (verification (unwrap! (map-get? verifications { verification-id: verification-id }) err-not-found))
      (instrument (unwrap! (map-get? instruments { instrument-id: (get instrument-id verification) }) err-not-found))
      (deviation (- (to-int measured-value) (to-int expected-value)))
      (tolerance-percent u5)
      (tolerance-value (/ (* expected-value tolerance-percent) u100))
      (within-tolerance (< (abs-int deviation) (to-int tolerance-value)))
    )
    (asserts! (is-eq tx-sender (get performed-by verification)) err-unauthorized)
    (ok (map-set verification-data-points
      { verification-id: verification-id, point-index: point-index }
      {
        expected-value: expected-value,
        measured-value: measured-value,
        deviation: deviation,
        within-tolerance: within-tolerance
      }
    ))
  )
)

(define-public (record-linearity-assessment
  (verification-id uint)
  (correlation-coefficient uint)
  (slope uint)
  (intercept int)
  (passes-linearity bool)
  (assessment-notes (string-ascii 300))
)
  (let
    (
      (verification (unwrap! (map-get? verifications { verification-id: verification-id }) err-not-found))
      (instrument (unwrap! (map-get? instruments { instrument-id: (get instrument-id verification) }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get performed-by verification)) err-unauthorized)
    (ok (map-set linearity-assessments
      { verification-id: verification-id }
      {
        correlation-coefficient: correlation-coefficient,
        slope: slope,
        intercept: intercept,
        passes-linearity: passes-linearity,
        assessment-notes: assessment-notes
      }
    ))
  )
)

(define-public (approve-verification (verification-id uint) (status (string-ascii 20)))
  (match (map-get? verifications { verification-id: verification-id })
    verification
    (let
      (
        (instrument (unwrap! (map-get? instruments { instrument-id: (get instrument-id verification) }) err-not-found))
      )
      (asserts! (is-lab-admin (get lab-id instrument)) err-unauthorized)
      (ok (map-set verifications
        { verification-id: verification-id }
        (merge verification {
          result-status: status,
          approved: true,
          approved-by: (some tx-sender),
          approved-at: (some block-height)
        })
      ))
    )
    err-not-found
  )
)

;; Read-only Functions
(define-read-only (get-laboratory (lab-id uint))
  (map-get? laboratories { lab-id: lab-id })
)

(define-read-only (get-instrument (instrument-id uint))
  (map-get? instruments { instrument-id: instrument-id })
)

(define-read-only (get-verification (verification-id uint))
  (map-get? verifications { verification-id: verification-id })
)

(define-read-only (get-verification-data-point (verification-id uint) (point-index uint))
  (map-get? verification-data-points { verification-id: verification-id, point-index: point-index })
)

(define-read-only (get-linearity-assessment (verification-id uint))
  (map-get? linearity-assessments { verification-id: verification-id })
)

(define-read-only (get-personnel-authorization (lab-id uint) (user principal))
  (map-get? authorized-personnel { lab-id: lab-id, user: user })
)

(define-read-only (get-instrument-count)
  (var-get instrument-id-nonce)
)

(define-read-only (get-verification-count)
  (var-get verification-id-nonce)
)

(define-read-only (get-laboratory-count)
  (var-get laboratory-count)
)

;; Helper function for absolute value
(define-private (abs-int (value int))
  (if (< value 0)
    (* value -1)
    value
  )
)


;; title: measurement-range-verifier
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

