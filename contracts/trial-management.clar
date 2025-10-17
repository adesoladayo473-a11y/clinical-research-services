;; Clinical Research Trial Management Smart Contract
;; Manages site selection, patient recruitment, data collection, and regulatory compliance

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_TRIAL_NOT_FOUND (err u101))
(define-constant ERR_SITE_NOT_FOUND (err u102))
(define-constant ERR_INVALID_DATA (err u103))
(define-constant ERR_PATIENT_NOT_FOUND (err u104))

;; Data variables
(define-data-var next-trial-id uint u0)
(define-data-var next-site-id uint u0)
(define-data-var next-patient-id uint u0)

;; Data maps
(define-map clinical-trials
  { trial-id: uint }
  {
    trial-name: (string-ascii 150),
    protocol-number: (string-ascii 50),
    phase: uint,
    target-enrollment: uint,
    current-enrollment: uint,
    trial-status: (string-ascii 20),
    start-date: uint,
    estimated-completion: uint,
    principal-investigator: principal
  }
)

(define-map research-sites
  { site-id: uint }
  {
    site-name: (string-ascii 100),
    site-location: (string-ascii 150),
    trial-id: uint,
    site-capacity: uint,
    enrolled-patients: uint,
    site-status: (string-ascii 20),
    compliance-rating: uint,
    site-coordinator: principal
  }
)

(define-map patient-records
  { patient-id: uint }
  {
    patient-identifier: (string-ascii 50),
    trial-id: uint,
    site-id: uint,
    enrollment-date: uint,
    treatment-arm: (string-ascii 50),
    patient-status: (string-ascii 20),
    data-complete: bool,
    adverse-events: uint
  }
)

(define-map regulatory-compliance
  { trial-id: uint }
  {
    irb-approval: bool,
    fda-approval: bool,
    gcp-compliant: bool,
    audit-status: (string-ascii 20),
    last-inspection: uint,
    compliance-score: uint
  }
)

;; Public functions

;; Register new clinical trial
(define-public (register-trial (trial-name (string-ascii 150)) (protocol-number (string-ascii 50)) (phase uint) (target-enrollment uint) (start-date uint) (estimated-completion uint))
  (let
    (
      (trial-id (var-get next-trial-id))
    )
    (asserts! (and (>= phase u1) (<= phase u4)) ERR_INVALID_DATA)
    (asserts! (> target-enrollment u0) ERR_INVALID_DATA)
    (map-set clinical-trials
      { trial-id: trial-id }
      {
        trial-name: trial-name,
        protocol-number: protocol-number,
        phase: phase,
        target-enrollment: target-enrollment,
        current-enrollment: u0,
        trial-status: "recruiting",
        start-date: start-date,
        estimated-completion: estimated-completion,
        principal-investigator: tx-sender
      }
    )
    (map-set regulatory-compliance
      { trial-id: trial-id }
      {
        irb-approval: false,
        fda-approval: false,
        gcp-compliant: false,
        audit-status: "pending",
        last-inspection: u0,
        compliance-score: u0
      }
    )
    (var-set next-trial-id (+ trial-id u1))
    (ok trial-id)
  )
)

;; Add research site
(define-public (add-research-site (site-name (string-ascii 100)) (site-location (string-ascii 150)) (trial-id uint) (site-capacity uint))
  (let
    (
      (site-id (var-get next-site-id))
      (trial (unwrap! (map-get? clinical-trials { trial-id: trial-id }) ERR_TRIAL_NOT_FOUND))
    )
    (asserts! (is-eq (get principal-investigator trial) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (> site-capacity u0) ERR_INVALID_DATA)
    (map-set research-sites
      { site-id: site-id }
      {
        site-name: site-name,
        site-location: site-location,
        trial-id: trial-id,
        site-capacity: site-capacity,
        enrolled-patients: u0,
        site-status: "active",
        compliance-rating: u85,
        site-coordinator: tx-sender
      }
    )
    (var-set next-site-id (+ site-id u1))
    (ok site-id)
  )
)

;; Enroll patient
(define-public (enroll-patient (patient-identifier (string-ascii 50)) (trial-id uint) (site-id uint) (enrollment-date uint) (treatment-arm (string-ascii 50)))
  (let
    (
      (patient-id (var-get next-patient-id))
      (trial (unwrap! (map-get? clinical-trials { trial-id: trial-id }) ERR_TRIAL_NOT_FOUND))
      (site (unwrap! (map-get? research-sites { site-id: site-id }) ERR_SITE_NOT_FOUND))
      (new-enrollment (+ (get current-enrollment trial) u1))
      (new-site-enrollment (+ (get enrolled-patients site) u1))
    )
    (asserts! (is-eq (get site-coordinator site) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (< (get current-enrollment trial) (get target-enrollment trial)) ERR_INVALID_DATA)
    (asserts! (< (get enrolled-patients site) (get site-capacity site)) ERR_INVALID_DATA)
    
    (map-set patient-records
      { patient-id: patient-id }
      {
        patient-identifier: patient-identifier,
        trial-id: trial-id,
        site-id: site-id,
        enrollment-date: enrollment-date,
        treatment-arm: treatment-arm,
        patient-status: "enrolled",
        data-complete: false,
        adverse-events: u0
      }
    )
    
    (map-set clinical-trials
      { trial-id: trial-id }
      (merge trial { current-enrollment: new-enrollment })
    )
    
    (map-set research-sites
      { site-id: site-id }
      (merge site { enrolled-patients: new-site-enrollment })
    )
    
    (var-set next-patient-id (+ patient-id u1))
    (ok patient-id)
  )
)

;; Update regulatory compliance
(define-public (update-compliance (trial-id uint) (irb-approval bool) (fda-approval bool) (gcp-compliant bool) (audit-status (string-ascii 20)) (compliance-score uint))
  (let
    (
      (trial (unwrap! (map-get? clinical-trials { trial-id: trial-id }) ERR_TRIAL_NOT_FOUND))
    )
    (asserts! (is-eq (get principal-investigator trial) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (<= compliance-score u100) ERR_INVALID_DATA)
    (map-set regulatory-compliance
      { trial-id: trial-id }
      {
        irb-approval: irb-approval,
        fda-approval: fda-approval,
        gcp-compliant: gcp-compliant,
        audit-status: audit-status,
        last-inspection: u0,
        compliance-score: compliance-score
      }
    )
    (ok true)
  )
)

;; Update patient status
(define-public (update-patient-status (patient-id uint) (new-status (string-ascii 20)) (data-complete bool) (adverse-events uint))
  (let
    (
      (patient (unwrap! (map-get? patient-records { patient-id: patient-id }) ERR_PATIENT_NOT_FOUND))
      (site (unwrap! (map-get? research-sites { site-id: (get site-id patient) }) ERR_SITE_NOT_FOUND))
    )
    (asserts! (is-eq (get site-coordinator site) tx-sender) ERR_UNAUTHORIZED)
    (map-set patient-records
      { patient-id: patient-id }
      (merge patient {
        patient-status: new-status,
        data-complete: data-complete,
        adverse-events: adverse-events
      })
    )
    (ok true)
  )
)

;; Read-only functions

;; Get trial details
(define-read-only (get-trial (trial-id uint))
  (map-get? clinical-trials { trial-id: trial-id })
)

;; Get site details
(define-read-only (get-site (site-id uint))
  (map-get? research-sites { site-id: site-id })
)

;; Get patient details
(define-read-only (get-patient (patient-id uint))
  (map-get? patient-records { patient-id: patient-id })
)

;; Get compliance status
(define-read-only (get-compliance (trial-id uint))
  (map-get? regulatory-compliance { trial-id: trial-id })
)

;; Get enrollment progress
(define-read-only (get-enrollment-progress (trial-id uint))
  (match (map-get? clinical-trials { trial-id: trial-id })
    trial (/ (* (get current-enrollment trial) u100) (get target-enrollment trial))
    u0
  )
)

;; Get total counts
(define-read-only (get-trial-count)
  (var-get next-trial-id)
)

(define-read-only (get-site-count)
  (var-get next-site-id)
)

(define-read-only (get-patient-count)
  (var-get next-patient-id)
)

