;; Parts Authenticity Verifier Contract
;; Verify automotive parts authenticity and prevent counterfeits, track part origins, 
;; monitor quality standards, ensure OEM compliance, and protect consumer safety

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-status (err u104))
(define-constant err-invalid-part (err u105))

;; Data Variables
(define-data-var part-id-nonce uint u0)
(define-data-var manufacturer-id-nonce uint u0)

;; Part Status Constants
(define-constant status-manufactured u1)
(define-constant status-quality-verified u2)
(define-constant status-distributed u3)
(define-constant status-sold u4)
(define-constant status-installed u5)
(define-constant status-recalled u6)
(define-constant status-counterfeit u7)

;; Data Maps
(define-map parts
  { part-id: uint }
  {
    manufacturer-id: uint,
    part-number: (string-ascii 50),
    part-name: (string-ascii 100),
    manufacturing-date: uint,
    batch-number: (string-ascii 20),
    oem-certification: bool,
    quality-grade: (string-ascii 10),
    material-composition: (string-ascii 200),
    status: uint,
    current-owner: principal,
    verification-hash: (buff 32),
    created-at: uint,
    updated-at: uint
  }
)

(define-map manufacturers
  { manufacturer-id: uint }
  {
    name: (string-ascii 100),
    address: (string-ascii 200),
    certification-level: (string-ascii 20),
    contact-info: (string-ascii 100),
    is-oem: bool,
    registration-date: uint,
    total-parts-produced: uint,
    quality-score: uint
  }
)

(define-map part-history
  { part-id: uint, sequence: uint }
  {
    timestamp: uint,
    action: (string-ascii 50),
    actor: principal,
    location: (string-ascii 100),
    notes: (string-ascii 200)
  }
)

(define-map quality-certifications
  { part-id: uint }
  {
    iso-certification: bool,
    dot-approved: bool,
    sae-standards: bool,
    testing-lab: (string-ascii 100),
    test-date: uint,
    expiry-date: uint,
    certificate-number: (string-ascii 30)
  }
)

(define-map authorized-verifiers
  { verifier: principal }
  { is-authorized: bool, authorization-date: uint }
)

(define-map counterfeit-reports
  { report-id: uint }
  {
    part-id: uint,
    reporter: principal,
    report-date: uint,
    description: (string-ascii 500),
    verified: bool,
    action-taken: (string-ascii 200)
  }
)

;; Public Functions

;; Register a new manufacturer
(define-public (register-manufacturer 
  (name (string-ascii 100))
  (manufacturer-address (string-ascii 200))
  (certification-level (string-ascii 20))
  (contact-info (string-ascii 100))
  (is-oem bool))
  (let
    ((new-manufacturer-id (+ (var-get manufacturer-id-nonce) u1)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set manufacturers
      { manufacturer-id: new-manufacturer-id }
      {
        name: name,
        address: manufacturer-address,
        certification-level: certification-level,
        contact-info: contact-info,
        is-oem: is-oem,
        registration-date: stacks-block-height,
        total-parts-produced: u0,
        quality-score: u100
      }
    )
    (var-set manufacturer-id-nonce new-manufacturer-id)
    (ok new-manufacturer-id)
  )
)

;; Register a new automotive part
(define-public (register-part
  (manufacturer-id uint)
  (part-number (string-ascii 50))
  (part-name (string-ascii 100))
  (batch-number (string-ascii 20))
  (oem-certification bool)
  (quality-grade (string-ascii 10))
  (material-composition (string-ascii 200))
  (verification-hash (buff 32)))
  (let
    ((new-part-id (+ (var-get part-id-nonce) u1))
     (manufacturer-data (unwrap! (map-get? manufacturers { manufacturer-id: manufacturer-id }) err-not-found)))
    (asserts! (is-some (map-get? manufacturers { manufacturer-id: manufacturer-id })) err-not-found)
    (map-set parts
      { part-id: new-part-id }
      {
        manufacturer-id: manufacturer-id,
        part-number: part-number,
        part-name: part-name,
        manufacturing-date: stacks-block-height,
        batch-number: batch-number,
        oem-certification: oem-certification,
        quality-grade: quality-grade,
        material-composition: material-composition,
        status: status-manufactured,
        current-owner: tx-sender,
        verification-hash: verification-hash,
        created-at: stacks-block-height,
        updated-at: stacks-block-height
      }
    )
    (add-part-history new-part-id u0 "Part Manufactured" tx-sender "Manufacturing Facility" "Initial part creation")
    (update-manufacturer-stats manufacturer-id)
    (var-set part-id-nonce new-part-id)
    (ok new-part-id)
  )
)

;; Verify part authenticity
(define-public (verify-part (part-id uint) (verification-hash (buff 32)))
  (let
    ((part-data (unwrap! (map-get? parts { part-id: part-id }) err-not-found)))
    (asserts! (is-eq (get verification-hash part-data) verification-hash) err-invalid-part)
    (add-part-history part-id u1 "Authenticity Verified" tx-sender "Verification Point" "Part authenticity confirmed")
    (ok true)
  )
)

;; Update part status
(define-public (update-part-status (part-id uint) (new-status uint) (location (string-ascii 100)) (notes (string-ascii 200)))
  (let
    ((part-data (unwrap! (map-get? parts { part-id: part-id }) err-not-found))
     (current-owner (get current-owner part-data)))
    (asserts! (or (is-eq tx-sender current-owner) (is-eq tx-sender contract-owner)) err-unauthorized)
    (asserts! (and (>= new-status status-manufactured) (<= new-status status-counterfeit)) err-invalid-status)
    (map-set parts
      { part-id: part-id }
      (merge part-data { status: new-status, updated-at: stacks-block-height })
    )
    (add-part-history part-id u2 "Status Updated" tx-sender location notes)
    (ok true)
  )
)

;; Transfer part ownership
(define-public (transfer-part-ownership (part-id uint) (new-owner principal))
  (let
    ((part-data (unwrap! (map-get? parts { part-id: part-id }) err-not-found))
     (current-owner (get current-owner part-data)))
    (asserts! (is-eq tx-sender current-owner) err-unauthorized)
    (map-set parts
      { part-id: part-id }
      (merge part-data { current-owner: new-owner, updated-at: stacks-block-height })
    )
    (add-part-history part-id u3 "Ownership Transferred" tx-sender "Transfer Point" "Part ownership changed")
    (ok true)
  )
)

;; Add quality certification
(define-public (add-quality-certification
  (part-id uint)
  (iso-cert bool)
  (dot-approved bool)
  (sae-standards bool)
  (testing-lab (string-ascii 100))
  (expiry-date uint)
  (certificate-number (string-ascii 30)))
  (let
    ((part-data (unwrap! (map-get? parts { part-id: part-id }) err-not-found)))
    (asserts! (is-authorized-verifier tx-sender) err-unauthorized)
    (map-set quality-certifications
      { part-id: part-id }
      {
        iso-certification: iso-cert,
        dot-approved: dot-approved,
        sae-standards: sae-standards,
        testing-lab: testing-lab,
        test-date: stacks-block-height,
        expiry-date: expiry-date,
        certificate-number: certificate-number
      }
    )
    (ok true)
  )
)

;; Report counterfeit part
(define-public (report-counterfeit (part-id uint) (description (string-ascii 500)))
  (let
    ((report-id (+ (var-get part-id-nonce) u1000))) ;; Using offset to avoid collision
    (map-set counterfeit-reports
      { report-id: report-id }
      {
        part-id: part-id,
        reporter: tx-sender,
        report-date: stacks-block-height,
        description: description,
        verified: false,
        action-taken: ""
      }
    )
    (add-part-history part-id u4 "Counterfeit Reported" tx-sender "Unknown" "Counterfeit report filed")
    (ok report-id)
  )
)

;; Authorize verifier
(define-public (authorize-verifier (verifier principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set authorized-verifiers
      { verifier: verifier }
      { is-authorized: true, authorization-date: stacks-block-height }
    )
    (ok true)
  )
)

;; Read-only Functions

;; Get part details
(define-read-only (get-part-details (part-id uint))
  (map-get? parts { part-id: part-id })
)

;; Get manufacturer details
(define-read-only (get-manufacturer-details (manufacturer-id uint))
  (map-get? manufacturers { manufacturer-id: manufacturer-id })
)

;; Get part history
(define-read-only (get-part-history (part-id uint) (sequence uint))
  (map-get? part-history { part-id: part-id, sequence: sequence })
)

;; Get quality certifications
(define-read-only (get-quality-certifications (part-id uint))
  (map-get? quality-certifications { part-id: part-id })
)

;; Check if part is authentic
(define-read-only (is-part-authentic (part-id uint) (verification-hash (buff 32)))
  (match (map-get? parts { part-id: part-id })
    part-data (is-eq (get verification-hash part-data) verification-hash)
    false
  )
)

;; Check if verifier is authorized
(define-read-only (is-authorized-verifier (verifier principal))
  (default-to false (get is-authorized (map-get? authorized-verifiers { verifier: verifier })))
)

;; Get current part owner
(define-read-only (get-part-owner (part-id uint))
  (get current-owner (map-get? parts { part-id: part-id }))
)

;; Get part status
(define-read-only (get-part-status (part-id uint))
  (get status (map-get? parts { part-id: part-id }))
)

;; Private Functions

;; Add entry to part history
(define-private (add-part-history 
  (part-id uint) 
  (sequence uint) 
  (action (string-ascii 50)) 
  (actor principal) 
  (location (string-ascii 100)) 
  (notes (string-ascii 200)))
  (begin
    (map-set part-history
      { part-id: part-id, sequence: sequence }
      {
        timestamp: stacks-block-height,
        action: action,
        actor: actor,
        location: location,
        notes: notes
      }
    )
    true
  )
)

;; Update manufacturer statistics
(define-private (update-manufacturer-stats (manufacturer-id uint))
  (match (map-get? manufacturers { manufacturer-id: manufacturer-id })
    manufacturer-data 
    (let
      ((current-count (get total-parts-produced manufacturer-data)))
      (map-set manufacturers
        { manufacturer-id: manufacturer-id }
        (merge manufacturer-data { total-parts-produced: (+ current-count u1) })
      )
      true
    )
    false
  )
)

