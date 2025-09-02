;; Food Safety Inspector Contract
;; A comprehensive system for tracking restaurant and food facility inspections,
;; violations, and public health reporting

;; constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-FACILITY-NOT-FOUND (err u101))
(define-constant ERR-INSPECTION-NOT-FOUND (err u102))
(define-constant ERR-INVALID-STATUS (err u103))
(define-constant ERR-INVALID-SCORE (err u104))

;; Inspection statuses
(define-constant STATUS-SCHEDULED u0)
(define-constant STATUS-IN-PROGRESS u1)
(define-constant STATUS-COMPLETED u2)
(define-constant STATUS-FAILED u3)

;; Violation severity levels
(define-constant VIOLATION-MINOR u1)
(define-constant VIOLATION-MAJOR u2)
(define-constant VIOLATION-CRITICAL u3)

;; data maps and vars
;; Counter for unique IDs
(define-data-var facility-id-counter uint u0)
(define-data-var inspection-id-counter uint u0)
(define-data-var violation-id-counter uint u0)

;; Authorized inspectors
(define-map authorized-inspectors principal bool)

;; Food facilities registry
(define-map facilities 
  uint 
  {
    name: (string-ascii 100),
    address: (string-ascii 200),
    owner: principal,
    license-number: (string-ascii 50),
    facility-type: (string-ascii 50),
    is-active: bool,
    registration-date: uint
  }
)

;; Inspections registry
(define-map inspections 
  uint 
  {
    facility-id: uint,
    inspector: principal,
    scheduled-date: uint,
    inspection-date: uint,
    status: uint,
    score: uint,
    notes: (string-ascii 500),
    is-public: bool
  }
)

;; Violations registry
(define-map violations 
  uint 
  {
    inspection-id: uint,
    facility-id: uint,
    violation-type: (string-ascii 100),
    severity: uint,
    description: (string-ascii 300),
    corrected: bool,
    correction-deadline: uint
  }
)

;; Facility inspection history
(define-map facility-inspections 
  uint 
  (list 100 uint)
)

;; Inspector performance tracking
(define-map inspector-stats 
  principal 
  {
    inspections-conducted: uint,
    violations-found: uint,
    last-inspection: uint
  }
)

;; private functions
(define-private (is-authorized (caller principal))
  (or 
    (is-eq caller CONTRACT-OWNER)
    (default-to false (map-get? authorized-inspectors caller))
  )
)

(define-private (is-valid-status (status uint))
  (or 
    (is-eq status STATUS-SCHEDULED)
    (is-eq status STATUS-IN-PROGRESS)
    (is-eq status STATUS-COMPLETED)
    (is-eq status STATUS-FAILED)
  )
)

(define-private (is-valid-score (score uint))
  (and (>= score u0) (<= score u100))
)

(define-private (is-valid-severity (severity uint))
  (or 
    (is-eq severity VIOLATION-MINOR)
    (is-eq severity VIOLATION-MAJOR)
    (is-eq severity VIOLATION-CRITICAL)
  )
)

(define-private (update-inspector-stats (inspector principal) (violations-count uint))
  (let 
    ((current-stats (default-to 
                      {inspections-conducted: u0, violations-found: u0, last-inspection: u0}
                      (map-get? inspector-stats inspector)))
    )
    (map-set inspector-stats inspector {
      inspections-conducted: (+ (get inspections-conducted current-stats) u1),
      violations-found: (+ (get violations-found current-stats) violations-count),
      last-inspection: stacks-block-height
    })
  )
)

;; public functions

;; Authorization management
(define-public (add-inspector (inspector principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (ok (map-set authorized-inspectors inspector true))
  )
)

(define-public (remove-inspector (inspector principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (ok (map-delete authorized-inspectors inspector))
  )
)

;; Facility management
(define-public (register-facility 
  (name (string-ascii 100))
  (address (string-ascii 200))
  (license-number (string-ascii 50))
  (facility-type (string-ascii 50))
)
  (let 
    ((facility-id (+ (var-get facility-id-counter) u1)))
    (var-set facility-id-counter facility-id)
    (map-set facilities facility-id {
      name: name,
      address: address,
      owner: tx-sender,
      license-number: license-number,
      facility-type: facility-type,
      is-active: true,
      registration-date: stacks-block-height
    })
    (map-set facility-inspections facility-id (list))
    (ok facility-id)
  )
)

(define-public (update-facility-status (facility-id uint) (is-active bool))
  (begin
    (asserts! (is-authorized tx-sender) ERR-NOT-AUTHORIZED)
    (match (map-get? facilities facility-id)
      facility-data (ok (map-set facilities facility-id 
                          (merge facility-data {is-active: is-active})))
      ERR-FACILITY-NOT-FOUND
    )
  )
)

;; Inspection scheduling and management
(define-public (schedule-inspection 
  (facility-id uint)
  (scheduled-date uint)
)
  (begin
    (asserts! (is-authorized tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-some (map-get? facilities facility-id)) ERR-FACILITY-NOT-FOUND)
    (let 
      ((inspection-id (+ (var-get inspection-id-counter) u1)))
      (var-set inspection-id-counter inspection-id)
      (map-set inspections inspection-id {
        facility-id: facility-id,
        inspector: tx-sender,
        scheduled-date: scheduled-date,
        inspection-date: u0,
        status: STATUS-SCHEDULED,
        score: u0,
        notes: "",
        is-public: false
      })
      
      ;; Add to facility inspection history
      (let ((current-inspections (default-to (list) 
                                   (map-get? facility-inspections facility-id))))
        (map-set facility-inspections facility-id 
                 (unwrap-panic (as-max-len? (append current-inspections inspection-id) u100)))
      )
      (ok inspection-id)
    )
  )
)

(define-public (start-inspection (inspection-id uint))
  (begin
    (asserts! (is-authorized tx-sender) ERR-NOT-AUTHORIZED)
    (match (map-get? inspections inspection-id)
      inspection-data 
        (begin
          (asserts! (is-eq (get inspector inspection-data) tx-sender) ERR-NOT-AUTHORIZED)
          (ok (map-set inspections inspection-id 
                       (merge inspection-data {
                         status: STATUS-IN-PROGRESS,
                         inspection-date: stacks-block-height
                       })))
        )
      ERR-INSPECTION-NOT-FOUND
    )
  )
)

(define-public (complete-inspection 
  (inspection-id uint)
  (score uint)
  (notes (string-ascii 500))
  (make-public bool)
)
  (begin
    (asserts! (is-authorized tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-valid-score score) ERR-INVALID-SCORE)
    (match (map-get? inspections inspection-id)
      inspection-data 
        (begin
          (asserts! (is-eq (get inspector inspection-data) tx-sender) ERR-NOT-AUTHORIZED)
          (map-set inspections inspection-id 
                   (merge inspection-data {
                     status: STATUS-COMPLETED,
                     score: score,
                     notes: notes,
                     is-public: make-public
                   }))
          (update-inspector-stats tx-sender u0)
          (ok true)
        )
      ERR-INSPECTION-NOT-FOUND
    )
  )
)

;; Violation management
(define-public (record-violation 
  (inspection-id uint)
  (violation-type (string-ascii 100))
  (severity uint)
  (description (string-ascii 300))
  (correction-deadline uint)
)
  (begin
    (asserts! (is-authorized tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-valid-severity severity) ERR-INVALID-STATUS)
    (match (map-get? inspections inspection-id)
      inspection-data 
        (let 
          ((violation-id (+ (var-get violation-id-counter) u1)))
          (var-set violation-id-counter violation-id)
          (map-set violations violation-id {
            inspection-id: inspection-id,
            facility-id: (get facility-id inspection-data),
            violation-type: violation-type,
            severity: severity,
            description: description,
            corrected: false,
            correction-deadline: correction-deadline
          })
          (ok violation-id)
        )
      ERR-INSPECTION-NOT-FOUND
    )
  )
)

(define-public (mark-violation-corrected (violation-id uint))
  (begin
    (asserts! (is-authorized tx-sender) ERR-NOT-AUTHORIZED)
    (match (map-get? violations violation-id)
      violation-data 
        (ok (map-set violations violation-id 
                     (merge violation-data {corrected: true})))
      ERR-INSPECTION-NOT-FOUND
    )
  )
)

;; Public read-only functions for transparency
(define-read-only (get-facility-info (facility-id uint))
  (map-get? facilities facility-id)
)

(define-read-only (get-inspection-info (inspection-id uint))
  (match (map-get? inspections inspection-id)
    inspection-data 
      (if (get is-public inspection-data)
          (some inspection-data)
          none)
    none
  )
)

(define-read-only (get-facility-inspection-history (facility-id uint))
  (map-get? facility-inspections facility-id)
)

(define-read-only (get-inspector-stats (inspector principal))
  (map-get? inspector-stats inspector)
)

(define-read-only (get-violation-info (violation-id uint))
  (map-get? violations violation-id)
)

(define-read-only (is-inspector-authorized (inspector principal))
  (is-authorized inspector)
)

(define-read-only (get-facility-count)
  (var-get facility-id-counter)
)

(define-read-only (get-inspection-count)
  (var-get inspection-id-counter)
)

(define-read-only (get-violation-count)
  (var-get violation-id-counter)
)
