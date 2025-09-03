
;; title: inspection-manager
;; version: 1.0
;; summary: Home Inspection Management System
;; description: Smart contract for managing property inspections, inspector scheduling, and repair recommendations

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-invalid-status (err u103))
(define-constant err-unauthorized (err u104))

;; data vars
(define-data-var next-inspection-id uint u1)
(define-data-var next-inspector-id uint u1)
(define-data-var next-report-id uint u1)

;; data maps
(define-map inspectors
    uint
    {
        wallet: principal,
        name: (string-ascii 50),
        license: (string-ascii 20),
        active: bool
    }
)

(define-map inspections
    uint
    {
        property-address: (string-ascii 100),
        inspector-id: uint,
        owner: principal,
        buyer: (optional principal),
        status: (string-ascii 20),
        scheduled-date: uint,
        created-at: uint
    }
)

(define-map inspection-reports
    uint
    {
        inspection-id: uint,
        overall-condition: (string-ascii 20),
        major-issues: (list 10 (string-ascii 100)),
        minor-issues: (list 20 (string-ascii 100)),
        repair-estimates: (list 10 {item: (string-ascii 100), cost: uint}),
        created-at: uint
    }
)

;; public functions

;; Register a new inspector (contract owner only)
(define-public (register-inspector (name (string-ascii 50)) (license (string-ascii 20)))
    (let ((inspector-id (var-get next-inspector-id)))
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set inspectors inspector-id {
            wallet: tx-sender,
            name: name,
            license: license,
            active: true
        })
        (var-set next-inspector-id (+ inspector-id u1))
        (ok inspector-id)
    )
)

;; Schedule a new inspection
(define-public (schedule-inspection 
    (property-address (string-ascii 100))
    (inspector-id uint)
    (scheduled-date uint)
    (buyer (optional principal))
)
    (let ((inspection-id (var-get next-inspection-id)))
        (asserts! (is-some (map-get? inspectors inspector-id)) err-not-found)
        (map-set inspections inspection-id {
            property-address: property-address,
            inspector-id: inspector-id,
            owner: tx-sender,
            buyer: buyer,
            status: "scheduled",
            scheduled-date: scheduled-date,
            created-at: stacks-block-height
        })
        (var-set next-inspection-id (+ inspection-id u1))
        (ok inspection-id)
    )
)

;; Update inspection status
(define-public (update-inspection-status (inspection-id uint) (new-status (string-ascii 20)))
    (let ((inspection (unwrap! (map-get? inspections inspection-id) err-not-found)))
        (asserts! (or (is-eq tx-sender (get owner inspection))
                     (is-eq tx-sender contract-owner)
                     (is-inspector-wallet tx-sender (get inspector-id inspection))) err-unauthorized)
        (map-set inspections inspection-id (merge inspection {status: new-status}))
        (ok true)
    )
)

;; Create inspection report
(define-public (create-report
    (inspection-id uint)
    (overall-condition (string-ascii 20))
    (major-issues (list 10 (string-ascii 100)))
    (minor-issues (list 20 (string-ascii 100)))
    (repair-estimates (list 10 {item: (string-ascii 100), cost: uint}))
)
    (let 
        (
            (report-id (var-get next-report-id))
            (inspection (unwrap! (map-get? inspections inspection-id) err-not-found))
        )
        (asserts! (is-inspector-wallet tx-sender (get inspector-id inspection)) err-unauthorized)
        (map-set inspection-reports report-id {
            inspection-id: inspection-id,
            overall-condition: overall-condition,
            major-issues: major-issues,
            minor-issues: minor-issues,
            repair-estimates: repair-estimates,
            created-at: stacks-block-height
        })
        (try! (update-inspection-status inspection-id "completed"))
        (var-set next-report-id (+ report-id u1))
        (ok report-id)
    )
)

;; Deactivate inspector (contract owner only)
(define-public (deactivate-inspector (inspector-id uint))
    (let ((inspector (unwrap! (map-get? inspectors inspector-id) err-not-found)))
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set inspectors inspector-id (merge inspector {active: false}))
        (ok true)
    )
)

;; read only functions

;; Get inspector details
(define-read-only (get-inspector (inspector-id uint))
    (map-get? inspectors inspector-id)
)

;; Get inspection details
(define-read-only (get-inspection (inspection-id uint))
    (map-get? inspections inspection-id)
)

;; Get inspection report
(define-read-only (get-report (report-id uint))
    (map-get? inspection-reports report-id)
)

;; Get current inspection counter
(define-read-only (get-next-inspection-id)
    (var-get next-inspection-id)
)

;; Get current inspector counter
(define-read-only (get-next-inspector-id)
    (var-get next-inspector-id)
)

;; Get current report counter
(define-read-only (get-next-report-id)
    (var-get next-report-id)
)

;; Check if address is an inspector wallet
(define-read-only (is-inspector-wallet (wallet principal) (inspector-id uint))
    (match (map-get? inspectors inspector-id)
        inspector (is-eq wallet (get wallet inspector))
        false
    )
)
