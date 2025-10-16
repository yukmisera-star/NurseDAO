;; title: staff-registry
;; version: 1.0.0
;; summary: NurseDAO Staff Registry and Profile Management
;; description: A smart contract for managing nursing staff profiles, credentials, skills, and availability

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-invalid-input (err u103))
(define-constant err-unauthorized (err u104))
(define-constant err-invalid-status (err u105))
(define-constant err-invalid-license (err u106))

;; Staff status constants
(define-constant status-active u1)
(define-constant status-inactive u2)
(define-constant status-suspended u3)
(define-constant status-on-leave u4)

;; Experience level constants
(define-constant level-new-grad u1)
(define-constant level-junior u2)
(define-constant level-experienced u3)
(define-constant level-senior u4)
(define-constant level-expert u5)

;; Nursing specialties constants
(define-constant specialty-general u1)
(define-constant specialty-icu u2)
(define-constant specialty-emergency u3)
(define-constant specialty-pediatrics u4)
(define-constant specialty-surgery u5)
(define-constant specialty-oncology u6)
(define-constant specialty-cardiology u7)
(define-constant specialty-mental-health u8)

;; data vars
(define-data-var next-staff-id uint u1)
(define-data-var total-staff uint u0)
(define-data-var contract-admin principal tx-sender)
(define-data-var min-experience-years uint u0)
(define-data-var max-weekly-hours uint u60)

;; data maps
(define-map staff-profiles
  principal
  {
    staff-id: uint,
    full-name: (string-ascii 128),
    license-number: (string-ascii 32),
    license-expiry: uint,
    education-level: (string-ascii 64),
    experience-years: uint,
    experience-level: uint,
    specialties: (list 10 uint),
    certifications: (list 15 (string-ascii 64)),
    status: uint,
    hourly-rate: uint,
    preferred-shifts: (list 7 uint),
    max-weekly-hours: uint,
    reliability-score: uint,
    total-shifts-worked: uint,
    registered-at: uint,
    last-updated: uint,
    emergency-contact: (optional (string-ascii 128)),
    notes: (optional (string-ascii 512))
  }
)

(define-map staff-availability
  { staff: principal, date: uint }
  {
    is-available: bool,
    preferred-shift: uint,
    max-hours: uint,
    notes: (optional (string-ascii 256))
  }
)

(define-map staff-skills
  principal
  {
    technical-skills: (list 20 (string-ascii 64)),
    soft-skills: (list 10 (string-ascii 64)),
    equipment-certifications: (list 15 (string-ascii 64)),
    language-skills: (list 5 (string-ascii 32)),
    skill-ratings: (list 20 uint)
  }
)

(define-map staff-preferences
  principal
  {
    preferred-units: (list 10 uint),
    preferred-shift-types: (list 5 uint),
    avoided-assignments: (list 5 uint),
    travel-distance-max: uint,
    weekend-availability: bool,
    night-shift-preference: bool,
    overtime-willingness: bool,
    on-call-availability: bool
  }
)

(define-map facility-staff
  { facility-id: uint, staff: principal }
  {
    assigned-at: uint,
    primary-facility: bool,
    access-level: uint
  }
)

(define-map staff-performance
  principal
  {
    punctuality-score: uint,
    quality-score: uint,
    teamwork-score: uint,
    communication-score: uint,
    last-evaluation: uint,
    total-evaluations: uint,
    improvement-areas: (list 5 (string-ascii 64))
  }
)

(define-map staff-licenses
  { staff: principal, license-type: (string-ascii 32) }
  {
    license-number: (string-ascii 32),
    issuing-authority: (string-ascii 64),
    issue-date: uint,
    expiry-date: uint,
    is-verified: bool,
    verification-date: uint
  }
)

;; public functions

;; Register new nursing staff
(define-public (register-staff (full-name (string-ascii 128)) (license-number (string-ascii 32)) (license-expiry uint) (education-level (string-ascii 64)) (experience-years uint) (specialties (list 10 uint)))
  (let
    (
      (staff-id (var-get next-staff-id))
      (current-time stacks-block-height)
    )
    (begin
      ;; Validate inputs
      (asserts! (> (len full-name) u0) err-invalid-input)
      (asserts! (> (len license-number) u0) err-invalid-input)
      (asserts! (> license-expiry current-time) err-invalid-license)
      
      ;; Check if staff already exists
      (asserts! (is-none (map-get? staff-profiles tx-sender)) err-already-exists)
      
      ;; Create staff profile
      (map-set staff-profiles tx-sender {
        staff-id: staff-id,
        full-name: full-name,
        license-number: license-number,
        license-expiry: license-expiry,
        education-level: education-level,
        experience-years: experience-years,
        experience-level: (calculate-experience-level experience-years),
        specialties: specialties,
        certifications: (list),
        status: status-active,
        hourly-rate: u30,
        preferred-shifts: (list),
        max-weekly-hours: (var-get max-weekly-hours),
        reliability-score: u100,
        total-shifts-worked: u0,
        registered-at: current-time,
        last-updated: current-time,
        emergency-contact: none,
        notes: none
      })
      
      ;; Initialize skills profile
      (map-set staff-skills tx-sender {
        technical-skills: (list),
        soft-skills: (list),
        equipment-certifications: (list),
        language-skills: (list),
        skill-ratings: (list)
      })
      
      ;; Initialize preferences
      (map-set staff-preferences tx-sender {
        preferred-units: (list),
        preferred-shift-types: (list),
        avoided-assignments: (list),
        travel-distance-max: u50,
        weekend-availability: true,
        night-shift-preference: false,
        overtime-willingness: true,
        on-call-availability: false
      })
      
      ;; Initialize performance tracking
      (map-set staff-performance tx-sender {
        punctuality-score: u100,
        quality-score: u100,
        teamwork-score: u100,
        communication-score: u100,
        last-evaluation: current-time,
        total-evaluations: u0,
        improvement-areas: (list)
      })
      
      ;; Update counters
      (var-set next-staff-id (+ staff-id u1))
      (var-set total-staff (+ (var-get total-staff) u1))
      
      (ok staff-id)
    )
  )
)

;; Update staff profile information
(define-public (update-profile (full-name (string-ascii 128)) (education-level (string-ascii 64)) (hourly-rate uint) (emergency-contact (optional (string-ascii 128))) (notes (optional (string-ascii 512))))
  (let
    (
      (profile (unwrap! (map-get? staff-profiles tx-sender) err-not-found))
      (current-time stacks-block-height)
    )
    (begin
      ;; Validate inputs
      (asserts! (> (len full-name) u0) err-invalid-input)
      
      ;; Update profile
      (map-set staff-profiles tx-sender (merge profile {
        full-name: full-name,
        education-level: education-level,
        hourly-rate: hourly-rate,
        last-updated: current-time,
        emergency-contact: emergency-contact,
        notes: notes
      }))
      
      (ok true)
    )
  )
)

;; Set staff availability for a specific date
(define-public (set-availability (date uint) (is-available bool) (preferred-shift uint) (max-hours uint) (notes (optional (string-ascii 256))))
  (let
    (
      (current-time stacks-block-height)
    )
    (begin
      ;; Validate staff exists
      (asserts! (is-some (map-get? staff-profiles tx-sender)) err-not-found)
      
      ;; Validate inputs
      (asserts! (>= date current-time) err-invalid-input)
      (asserts! (<= max-hours u24) err-invalid-input)
      
      ;; Set availability
      (map-set staff-availability { staff: tx-sender, date: date } {
        is-available: is-available,
        preferred-shift: preferred-shift,
        max-hours: max-hours,
        notes: notes
      })
      
      (ok true)
    )
  )
)

;; Update staff skills and certifications
(define-public (update-skills (technical-skills (list 20 (string-ascii 64))) (soft-skills (list 10 (string-ascii 64))) (equipment-certifications (list 15 (string-ascii 64))) (language-skills (list 5 (string-ascii 32))) (skill-ratings (list 20 uint)))
  (begin
    ;; Validate staff exists
    (asserts! (is-some (map-get? staff-profiles tx-sender)) err-not-found)
    
    ;; Update skills
    (map-set staff-skills tx-sender {
      technical-skills: technical-skills,
      soft-skills: soft-skills,
      equipment-certifications: equipment-certifications,
      language-skills: language-skills,
      skill-ratings: skill-ratings
    })
    
    (ok true)
  )
)

;; Update staff preferences
(define-public (update-preferences (preferred-units (list 10 uint)) (preferred-shift-types (list 5 uint)) (travel-distance-max uint) (weekend-availability bool) (night-shift-preference bool) (overtime-willingness bool) (on-call-availability bool))
  (begin
    ;; Validate staff exists
    (asserts! (is-some (map-get? staff-profiles tx-sender)) err-not-found)
    
    ;; Update preferences
    (match (map-get? staff-preferences tx-sender)
      existing-prefs 
        (map-set staff-preferences tx-sender (merge existing-prefs {
          preferred-units: preferred-units,
          preferred-shift-types: preferred-shift-types,
          travel-distance-max: travel-distance-max,
          weekend-availability: weekend-availability,
          night-shift-preference: night-shift-preference,
          overtime-willingness: overtime-willingness,
          on-call-availability: on-call-availability
        }))
      false ;; Should not happen if staff exists
    )
    
    (ok true)
  )
)

;; Update staff status (admin only)
(define-public (update-staff-status (staff-member principal) (new-status uint))
  (let
    (
      (profile (unwrap! (map-get? staff-profiles staff-member) err-not-found))
      (current-time stacks-block-height)
    )
    (begin
      ;; Only admin can update status
      (asserts! (is-eq tx-sender (var-get contract-admin)) err-owner-only)
      
      ;; Validate status
      (asserts! (and (>= new-status status-active) (<= new-status status-on-leave)) err-invalid-status)
      
      ;; Update status
      (map-set staff-profiles staff-member (merge profile {
        status: new-status,
        last-updated: current-time
      }))
      
      (ok true)
    )
  )
)

;; Add license verification (admin only)
(define-public (add-license (staff-member principal) (license-type (string-ascii 32)) (license-number (string-ascii 32)) (issuing-authority (string-ascii 64)) (issue-date uint) (expiry-date uint))
  (let
    (
      (current-time stacks-block-height)
    )
    (begin
      ;; Only admin can add licenses
      (asserts! (is-eq tx-sender (var-get contract-admin)) err-owner-only)
      
      ;; Validate staff exists
      (asserts! (is-some (map-get? staff-profiles staff-member)) err-not-found)
      
      ;; Validate dates
      (asserts! (< issue-date expiry-date) err-invalid-input)
      (asserts! (> expiry-date current-time) err-invalid-license)
      
      ;; Add license
      (map-set staff-licenses { staff: staff-member, license-type: license-type } {
        license-number: license-number,
        issuing-authority: issuing-authority,
        issue-date: issue-date,
        expiry-date: expiry-date,
        is-verified: true,
        verification-date: current-time
      })
      
      (ok true)
    )
  )
)

;; read only functions

;; Get staff profile
(define-read-only (get-staff-profile (staff-member principal))
  (map-get? staff-profiles staff-member)
)

;; Get staff availability for a date
(define-read-only (get-staff-availability (staff-member principal) (date uint))
  (map-get? staff-availability { staff: staff-member, date: date })
)

;; Get staff skills
(define-read-only (get-staff-skills (staff-member principal))
  (map-get? staff-skills staff-member)
)

;; Get staff preferences
(define-read-only (get-staff-preferences (staff-member principal))
  (map-get? staff-preferences staff-member)
)

;; Get staff performance data
(define-read-only (get-staff-performance (staff-member principal))
  (map-get? staff-performance staff-member)
)

;; Get license information
(define-read-only (get-staff-license (staff-member principal) (license-type (string-ascii 32)))
  (map-get? staff-licenses { staff: staff-member, license-type: license-type })
)

;; Check if staff is active and available
(define-read-only (is-staff-active (staff-member principal))
  (match (map-get? staff-profiles staff-member)
    profile (is-eq (get status profile) status-active)
    false
  )
)

;; Get total staff count
(define-read-only (get-total-staff)
  (var-get total-staff)
)

;; Get contract admin
(define-read-only (get-contract-admin)
  (var-get contract-admin)
)

;; Check if staff has required specialties
(define-read-only (has-specialty (staff-member principal) (required-specialty uint))
  (match (map-get? staff-profiles staff-member)
    profile (is-some (index-of (get specialties profile) required-specialty))
    false
  )
)

;; private functions

;; Calculate experience level based on years
(define-private (calculate-experience-level (years uint))
  (if (<= years u1)
    level-new-grad
    (if (<= years u3)
      level-junior
      (if (<= years u7)
        level-experienced
        (if (<= years u15)
          level-senior
          level-expert
        )
      )
    )
  )
)

;; Validate skill ratings
(define-private (is-valid-skill-rating (rating uint))
  (and (>= rating u1) (<= rating u10))
)
