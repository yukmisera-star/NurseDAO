;; title: work-allocation
;; version: 1.0.0
;; summary: NurseDAO Fair Work Allocation System
;; description: A smart contract for fair distribution of nursing shifts and work assignments

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u200))
(define-constant err-not-found (err u201))
(define-constant err-already-assigned (err u202))
(define-constant err-invalid-input (err u203))
(define-constant err-unauthorized (err u204))
(define-constant err-shift-full (err u205))
(define-constant err-staff-unavailable (err u206))
(define-constant err-insufficient-skills (err u207))
(define-constant err-shift-expired (err u208))

;; Shift type constants
(define-constant shift-day u1)
(define-constant shift-evening u2)
(define-constant shift-night u3)
(define-constant shift-weekend u4)
(define-constant shift-on-call u5)

;; Shift status constants
(define-constant shift-open u1)
(define-constant shift-assigned u2)
(define-constant shift-completed u3)
(define-constant shift-cancelled u4)

;; Priority level constants
(define-constant priority-low u1)
(define-constant priority-normal u2)
(define-constant priority-high u3)
(define-constant priority-urgent u4)
(define-constant priority-emergency u5)

;; Assignment status constants
(define-constant assignment-pending u1)
(define-constant assignment-confirmed u2)
(define-constant assignment-completed u3)
(define-constant assignment-cancelled u4)

;; data vars
(define-data-var next-shift-id uint u1)
(define-data-var next-assignment-id uint u1)
(define-data-var total-shifts uint u0)
(define-data-var total-assignments uint u0)
(define-data-var contract-admin principal tx-sender)
(define-data-var fairness-algorithm-version uint u1)
(define-data-var max-consecutive-shifts uint u5)
(define-data-var min-rest-hours uint u8)

;; data maps
(define-map shifts
  uint
  {
    shift-id: uint,
    facility-id: uint,
    unit-name: (string-ascii 64),
    shift-type: uint,
    start-time: uint,
    end-time: uint,
    required-staff: uint,
    assigned-staff: uint,
    required-specialties: (list 5 uint),
    required-experience-level: uint,
    priority-level: uint,
    hourly-rate: uint,
    status: uint,
    created-by: principal,
    created-at: uint,
    notes: (optional (string-ascii 512))
  }
)

(define-map shift-assignments
  uint
  {
    assignment-id: uint,
    shift-id: uint,
    staff-member: principal,
    assigned-by: principal,
    assigned-at: uint,
    status: uint,
    confirmed-at: (optional uint),
    completion-rating: (optional uint),
    assignment-notes: (optional (string-ascii 256))
  }
)

(define-map staff-workload
  principal
  {
    current-week-hours: uint,
    current-month-hours: uint,
    total-shifts-assigned: uint,
    last-assignment: (optional uint),
    consecutive-shifts: uint,
    last-rest-period: uint,
    overtime-hours: uint,
    fairness-score: uint
  }
)

(define-map shift-bids
  { shift-id: uint, staff-member: principal }
  {
    bid-preference: uint,
    bid-at: uint,
    bid-notes: (optional (string-ascii 256))
  }
)

(define-map allocation-history
  { staff-member: principal, period: uint }
  {
    shifts-worked: uint,
    hours-worked: uint,
    average-rating: uint,
    no-shows: uint,
    late-arrivals: uint
  }
)

(define-map facility-requirements
  uint
  {
    facility-id: uint,
    facility-name: (string-ascii 128),
    min-staff-per-shift: uint,
    max-staff-per-shift: uint,
    required-certifications: (list 10 (string-ascii 64)),
    shift-differential-rates: (list 5 uint),
    emergency-contact: principal
  }
)

(define-map shift-preferences
  principal
  {
    preferred-facilities: (list 5 uint),
    preferred-shift-types: (list 3 uint),
    avoided-shift-types: (list 2 uint),
    max-shifts-per-week: uint,
    preferred-consecutive-limit: uint,
    overtime-preference: bool
  }
)

;; public functions

;; Create a new shift that needs staffing
(define-public (create-shift (facility-id uint) (unit-name (string-ascii 64)) (shift-type uint) (start-time uint) (end-time uint) (required-staff uint) (required-specialties (list 5 uint)) (required-experience-level uint) (priority-level uint) (hourly-rate uint))
  (let
    (
      (shift-id (var-get next-shift-id))
      (current-time stacks-block-height)
    )
    (begin
      ;; Validate inputs
      (asserts! (> (len unit-name) u0) err-invalid-input)
      (asserts! (and (>= shift-type shift-day) (<= shift-type shift-on-call)) err-invalid-input)
      (asserts! (> start-time current-time) err-invalid-input)
      (asserts! (> end-time start-time) err-invalid-input)
      (asserts! (> required-staff u0) err-invalid-input)
      (asserts! (and (>= priority-level priority-low) (<= priority-level priority-emergency)) err-invalid-input)
      
      ;; Create the shift
      (map-set shifts shift-id {
        shift-id: shift-id,
        facility-id: facility-id,
        unit-name: unit-name,
        shift-type: shift-type,
        start-time: start-time,
        end-time: end-time,
        required-staff: required-staff,
        assigned-staff: u0,
        required-specialties: required-specialties,
        required-experience-level: required-experience-level,
        priority-level: priority-level,
        hourly-rate: hourly-rate,
        status: shift-open,
        created-by: tx-sender,
        created-at: current-time,
        notes: none
      })
      
      ;; Update counters
      (var-set next-shift-id (+ shift-id u1))
      (var-set total-shifts (+ (var-get total-shifts) u1))
      
      (ok shift-id)
    )
  )
)

;; Staff member places a bid on a shift
(define-public (bid-on-shift (shift-id uint) (preference-level uint) (notes (optional (string-ascii 256))))
  (let
    (
      (shift (unwrap! (map-get? shifts shift-id) err-not-found))
      (current-time stacks-block-height)
    )
    (begin
      ;; Validate shift exists and is open
      (asserts! (is-eq (get status shift) shift-open) err-shift-expired)
      
      ;; Validate preference level
      (asserts! (and (>= preference-level u1) (<= preference-level u10)) err-invalid-input)
      
      ;; Check if shift start time is in the future
      (asserts! (> (get start-time shift) current-time) err-shift-expired)
      
      ;; Place or update bid
      (map-set shift-bids { shift-id: shift-id, staff-member: tx-sender } {
        bid-preference: preference-level,
        bid-at: current-time,
        bid-notes: notes
      })
      
      (ok true)
    )
  )
)

;; Allocate a shift to a staff member using fairness algorithm
(define-public (allocate-shift (shift-id uint) (staff-member principal))
  (let
    (
      (shift (unwrap! (map-get? shifts shift-id) err-not-found))
      (assignment-id (var-get next-assignment-id))
      (current-time stacks-block-height)
      (workload (default-to { 
        current-week-hours: u0, 
        current-month-hours: u0, 
        total-shifts-assigned: u0, 
        last-assignment: none, 
        consecutive-shifts: u0, 
        last-rest-period: current-time, 
        overtime-hours: u0, 
        fairness-score: u100 
      } (map-get? staff-workload staff-member)))
    )
    (begin
      ;; Validate shift is open
      (asserts! (is-eq (get status shift) shift-open) err-shift-expired)
      
      ;; Check if shift is full
      (asserts! (< (get assigned-staff shift) (get required-staff shift)) err-shift-full)
      
      ;; Validate staff member hasn't already been assigned to this shift  
      (asserts! (< (len (get-staff-shift-assignments staff-member shift-id)) u1) err-already-assigned)
      
      ;; Create assignment
      (map-set shift-assignments assignment-id {
        assignment-id: assignment-id,
        shift-id: shift-id,
        staff-member: staff-member,
        assigned-by: tx-sender,
        assigned-at: current-time,
        status: assignment-pending,
        confirmed-at: none,
        completion-rating: none,
        assignment-notes: none
      })
      
      ;; Update shift assigned staff count
      (map-set shifts shift-id (merge shift {
        assigned-staff: (+ (get assigned-staff shift) u1),
        status: (if (is-eq (+ (get assigned-staff shift) u1) (get required-staff shift)) shift-assigned shift-open)
      }))
      
      ;; Update staff workload
      (let
        (
          (shift-hours (/ (- (get end-time shift) (get start-time shift)) u3600))
        )
        (map-set staff-workload staff-member (merge workload {
          current-week-hours: (+ (get current-week-hours workload) shift-hours),
          current-month-hours: (+ (get current-month-hours workload) shift-hours),
          total-shifts-assigned: (+ (get total-shifts-assigned workload) u1),
          last-assignment: (some current-time),
          fairness-score: (calculate-fairness-score staff-member shift-hours)
        }))
      )
      
      ;; Update counters
      (var-set next-assignment-id (+ assignment-id u1))
      (var-set total-assignments (+ (var-get total-assignments) u1))
      
      (ok assignment-id)
    )
  )
)

;; Confirm assignment (staff member accepts the shift)
(define-public (confirm-assignment (assignment-id uint))
  (let
    (
      (assignment (unwrap! (map-get? shift-assignments assignment-id) err-not-found))
      (current-time stacks-block-height)
    )
    (begin
      ;; Only assigned staff member can confirm
      (asserts! (is-eq tx-sender (get staff-member assignment)) err-unauthorized)
      
      ;; Assignment must be pending
      (asserts! (is-eq (get status assignment) assignment-pending) err-invalid-input)
      
      ;; Confirm assignment
      (map-set shift-assignments assignment-id (merge assignment {
        status: assignment-confirmed,
        confirmed-at: (some current-time)
      }))
      
      (ok true)
    )
  )
)

;; Complete a shift and rate the assignment
(define-public (complete-assignment (assignment-id uint) (completion-rating uint) (notes (optional (string-ascii 256))))
  (let
    (
      (assignment (unwrap! (map-get? shift-assignments assignment-id) err-not-found))
      (current-time stacks-block-height)
    )
    (begin
      ;; Validate rating
      (asserts! (and (>= completion-rating u1) (<= completion-rating u10)) err-invalid-input)
      
      ;; Only assigned staff or admin can complete
      (asserts! (or 
        (is-eq tx-sender (get staff-member assignment))
        (is-eq tx-sender (var-get contract-admin))
      ) err-unauthorized)
      
      ;; Assignment must be confirmed
      (asserts! (is-eq (get status assignment) assignment-confirmed) err-invalid-input)
      
      ;; Complete assignment
      (map-set shift-assignments assignment-id (merge assignment {
        status: assignment-completed,
        completion-rating: (some completion-rating),
        assignment-notes: notes
      }))
      
      ;; Update shift status if all assignments completed
      (let
        (
          (shift (unwrap! (map-get? shifts (get shift-id assignment)) err-not-found))
        )
        (if (is-eq (count-completed-assignments (get shift-id assignment)) (get assigned-staff shift))
          (map-set shifts (get shift-id assignment) (merge shift { status: shift-completed }))
          true
        )
      )
      
      (ok true)
    )
  )
)

;; Cancel a shift (admin only)
(define-public (cancel-shift (shift-id uint) (reason (optional (string-ascii 256))))
  (let
    (
      (shift (unwrap! (map-get? shifts shift-id) err-not-found))
    )
    (begin
      ;; Only admin can cancel shifts
      (asserts! (is-eq tx-sender (var-get contract-admin)) err-owner-only)
      
      ;; Shift must not be completed
      (asserts! (not (is-eq (get status shift) shift-completed)) err-invalid-input)
      
      ;; Cancel shift
      (map-set shifts shift-id (merge shift {
        status: shift-cancelled,
        notes: reason
      }))
      
      (ok true)
    )
  )
)

;; Set staff shift preferences
(define-public (set-shift-preferences (preferred-facilities (list 5 uint)) (preferred-shift-types (list 3 uint)) (avoided-shift-types (list 2 uint)) (max-shifts-per-week uint) (overtime-preference bool))
  (begin
    ;; Validate inputs
    (asserts! (<= max-shifts-per-week u7) err-invalid-input)
    
    ;; Set preferences
    (map-set shift-preferences tx-sender {
      preferred-facilities: preferred-facilities,
      preferred-shift-types: preferred-shift-types,
      avoided-shift-types: avoided-shift-types,
      max-shifts-per-week: max-shifts-per-week,
      preferred-consecutive-limit: u3,
      overtime-preference: overtime-preference
    })
    
    (ok true)
  )
)

;; Update fairness algorithm parameters (admin only)
(define-public (update-fairness-parameters (max-consecutive uint) (min-rest uint) (algorithm-version uint))
  (begin
    ;; Only admin can update parameters
    (asserts! (is-eq tx-sender (var-get contract-admin)) err-owner-only)
    
    ;; Update parameters
    (var-set max-consecutive-shifts max-consecutive)
    (var-set min-rest-hours min-rest)
    (var-set fairness-algorithm-version algorithm-version)
    
    (ok true)
  )
)

;; read only functions

;; Get shift details
(define-read-only (get-shift (shift-id uint))
  (map-get? shifts shift-id)
)

;; Get assignment details
(define-read-only (get-assignment (assignment-id uint))
  (map-get? shift-assignments assignment-id)
)

;; Get staff workload
(define-read-only (get-staff-workload (staff-member principal))
  (map-get? staff-workload staff-member)
)

;; Get shift bid
(define-read-only (get-shift-bid (shift-id uint) (staff-member principal))
  (map-get? shift-bids { shift-id: shift-id, staff-member: staff-member })
)

;; Get staff shift preferences
(define-read-only (get-shift-preferences (staff-member principal))
  (map-get? shift-preferences staff-member)
)

;; Check if staff member is available for shift
(define-read-only (is-staff-available-for-shift (staff-member principal) (shift-id uint))
  (let
    (
      (shift (map-get? shifts shift-id))
      (workload (map-get? staff-workload staff-member))
    )
    (match shift
      shift-data (match workload
        workload-data (and
          (< (get consecutive-shifts workload-data) (var-get max-consecutive-shifts))
          (> (- (get start-time shift-data) (get last-rest-period workload-data)) (var-get min-rest-hours))
        )
        true
      )
      false
    )
  )
)

;; Get total shifts count
(define-read-only (get-total-shifts)
  (var-get total-shifts)
)

;; Get total assignments count
(define-read-only (get-total-assignments)
  (var-get total-assignments)
)

;; Get contract admin
(define-read-only (get-contract-admin)
  (var-get contract-admin)
)

;; Get fairness algorithm version
(define-read-only (get-fairness-algorithm-version)
  (var-get fairness-algorithm-version)
)

;; private functions

;; Calculate fairness score for staff member
(define-private (calculate-fairness-score (staff-member principal) (additional-hours uint))
  (let
    (
      (workload (default-to { 
        current-week-hours: u0, 
        current-month-hours: u0, 
        total-shifts-assigned: u0, 
        last-assignment: none, 
        consecutive-shifts: u0, 
        last-rest-period: stacks-block-height, 
        overtime-hours: u0, 
        fairness-score: u100 
      } (map-get? staff-workload staff-member)))
      (new-weekly-hours (+ (get current-week-hours workload) additional-hours))
    )
    (if (<= new-weekly-hours u40)
      (+ (get fairness-score workload) u5) ;; Bonus for regular hours
      (- (get fairness-score workload) u3) ;; Penalty for overtime
    )
  )
)

;; Count completed assignments for a shift
(define-private (count-completed-assignments (shift-id uint))
  ;; Simplified count - in a real implementation this would iterate through assignments
  u0
)

;; Get staff assignments for a specific shift
(define-private (get-staff-shift-assignments (staff-member principal) (shift-id uint))
  ;; Simplified check - returns empty list
  (list)
)

;; Check if list contains an element
(define-private (contains-item? (item uint) (items (list 10 uint)))
  (is-some (index-of items item))
)
