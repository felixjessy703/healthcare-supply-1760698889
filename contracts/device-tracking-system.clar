;; Device Tracking System Contract
;; Track medical devices and equipment throughout healthcare facilities, 
;; monitor usage and maintenance, ensure regulatory compliance, manage recalls, and optimize device utilization

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u200))
(define-constant ERR_DEVICE_NOT_FOUND (err u201))
(define-constant ERR_INVALID_STATUS (err u202))
(define-constant ERR_INVALID_PARAMETERS (err u203))
(define-constant ERR_MAINTENANCE_NOT_FOUND (err u204))
(define-constant ERR_RECALL_NOT_FOUND (err u205))
(define-constant ERR_ALREADY_EXISTS (err u206))
(define-constant MAINTENANCE_INTERVAL_DAYS u90)
(define-constant COMPLIANCE_CHECK_DAYS u365)
(define-constant DEVICE_WARRANTY_YEARS u5)

;; Device Status Constants
(define-constant STATUS_ACTIVE "active")
(define-constant STATUS_MAINTENANCE "maintenance")
(define-constant STATUS_RECALLED "recalled")
(define-constant STATUS_RETIRED "retired")
(define-constant STATUS_QUARANTINE "quarantine")

;; Data Variables
(define-data-var next-device-id uint u1)
(define-data-var next-maintenance-id uint u1)
(define-data-var next-recall-id uint u1)
(define-data-var contract-admin principal CONTRACT_OWNER)
(define-data-var total-devices-tracked uint u0)
(define-data-var devices-under-maintenance uint u0)
(define-data-var devices-recalled uint u0)
(define-data-var compliance-alerts-enabled bool true)

;; Data Maps
(define-map medical-devices 
    uint 
    {
        serial-number: (string-ascii 100),
        device-name: (string-ascii 150),
        manufacturer: (string-ascii 100),
        model: (string-ascii 100),
        category: (string-ascii 50),
        purchase-date: uint,
        warranty-expiry: uint,
        location: (string-ascii 100),
        department: (string-ascii 50),
        status: (string-ascii 20),
        last-maintenance: uint,
        next-maintenance: uint,
        total-usage-hours: uint,
        certification-status: (string-ascii 30),
        assigned-technician: principal,
        is-critical: bool,
        compliance-score: uint
    }
)

(define-map maintenance-records 
    uint 
    {
        device-id: uint,
        maintenance-type: (string-ascii 50),
        scheduled-date: uint,
        completed-date: uint,
        technician: principal,
        description: (string-ascii 500),
        cost: uint,
        status: (string-ascii 20),
        next-maintenance: uint,
        parts-replaced: (string-ascii 200),
        compliance-verified: bool
    }
)

(define-map device-usage-logs 
    { device-id: uint, log-id: uint }
    {
        usage-date: uint,
        duration-hours: uint,
        operator: principal,
        department: (string-ascii 50),
        patient-count: uint,
        performance-rating: uint,
        notes: (string-ascii 200)
    }
)

(define-map recall-notices 
    uint 
    {
        manufacturer: (string-ascii 100),
        affected-models: (string-ascii 200),
        recall-reason: (string-ascii 300),
        severity-level: uint,
        recall-date: uint,
        action-required: (string-ascii 200),
        deadline: uint,
        affected-device-count: uint,
        compliance-status: (string-ascii 30)
    }
)

(define-map device-certifications 
    { device-id: uint, cert-type: (string-ascii 50) }
    {
        issuing-authority: (string-ascii 100),
        certification-number: (string-ascii 100),
        issue-date: uint,
        expiry-date: uint,
        renewal-required: bool,
        compliance-level: (string-ascii 20)
    }
)

(define-map authorized-technicians principal 
    {
        name: (string-ascii 100),
        specialization: (string-ascii 100),
        certification-level: uint,
        devices-assigned: uint,
        performance-rating: uint
    }
)

(define-map device-analytics 
    uint 
    {
        device-id: uint,
        utilization-rate: uint,
        maintenance-frequency: uint,
        downtime-hours: uint,
        cost-per-hour: uint,
        reliability-score: uint,
        last-updated: uint
    }
)

(define-map authorized-personnel principal bool)

;; Utility Functions
(define-private (min-uint (a uint) (b uint))
    (if (< a b) a b)
)

;; Authorization Functions
(define-private (is-authorized (user principal))
    (or 
        (is-eq user (var-get contract-admin))
        (default-to false (map-get? authorized-personnel user))
        (is-some (map-get? authorized-technicians user))
    )
)

(define-public (add-authorized-personnel (user principal))
    (begin
        (asserts! (is-eq tx-sender (var-get contract-admin)) ERR_UNAUTHORIZED)
        (ok (map-set authorized-personnel user true))
    )
)

(define-public (register-technician 
    (technician principal)
    (name (string-ascii 100))
    (specialization (string-ascii 100))
    (certification-level uint)
)
    (begin
        (asserts! (is-eq tx-sender (var-get contract-admin)) ERR_UNAUTHORIZED)
        (asserts! (<= certification-level u5) ERR_INVALID_PARAMETERS)
        (map-set authorized-technicians technician {
            name: name,
            specialization: specialization,
            certification-level: certification-level,
            devices-assigned: u0,
            performance-rating: u50
        })
        (ok true)
    )
)

;; Device Registration and Management
(define-public (register-medical-device 
    (serial-number (string-ascii 100))
    (device-name (string-ascii 150))
    (manufacturer (string-ascii 100))
    (model (string-ascii 100))
    (category (string-ascii 50))
    (location (string-ascii 100))
    (department (string-ascii 50))
    (assigned-technician principal)
    (is-critical bool)
)
    (let 
        (
            (device-id (var-get next-device-id))
            (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
            (warranty-expiry (+ current-time (* DEVICE_WARRANTY_YEARS u31536000)))
        )
        (asserts! (is-authorized tx-sender) ERR_UNAUTHORIZED)
        (asserts! (is-some (map-get? authorized-technicians assigned-technician)) ERR_UNAUTHORIZED)
        
        (map-set medical-devices device-id {
            serial-number: serial-number,
            device-name: device-name,
            manufacturer: manufacturer,
            model: model,
            category: category,
            purchase-date: current-time,
            warranty-expiry: warranty-expiry,
            location: location,
            department: department,
            status: STATUS_ACTIVE,
            last-maintenance: current-time,
            next-maintenance: (+ current-time (* MAINTENANCE_INTERVAL_DAYS u86400)),
            total-usage-hours: u0,
            certification-status: "pending",
            assigned-technician: assigned-technician,
            is-critical: is-critical,
            compliance-score: u100
        })
        
        ;; Update technician assignment count
        (let 
            (
                (tech-info (unwrap-panic (map-get? authorized-technicians assigned-technician)))
            )
            (map-set authorized-technicians assigned-technician 
                (merge tech-info { devices-assigned: (+ (get devices-assigned tech-info) u1) })
            )
        )
        
        (var-set next-device-id (+ device-id u1))
        (var-set total-devices-tracked (+ (var-get total-devices-tracked) u1))
        (ok device-id)
    )
)

(define-public (update-device-status (device-id uint) (new-status (string-ascii 20)))
    (let 
        (
            (device (unwrap! (map-get? medical-devices device-id) ERR_DEVICE_NOT_FOUND))
            (old-status (get status device))
        )
        (asserts! (is-authorized tx-sender) ERR_UNAUTHORIZED)
        (asserts! (or 
                    (is-eq new-status STATUS_ACTIVE)
                    (is-eq new-status STATUS_MAINTENANCE)
                    (is-eq new-status STATUS_RECALLED)
                    (is-eq new-status STATUS_RETIRED)
                    (is-eq new-status STATUS_QUARANTINE)
                ) ERR_INVALID_STATUS)
        
        (map-set medical-devices device-id (merge device { status: new-status }))
        
        ;; Update counters
        (if (is-eq new-status STATUS_MAINTENANCE)
            (var-set devices-under-maintenance (+ (var-get devices-under-maintenance) u1))
            true
        )
        (if (is-eq new-status STATUS_RECALLED)
            (var-set devices-recalled (+ (var-get devices-recalled) u1))
            true
        )
        (if (is-eq old-status STATUS_MAINTENANCE)
            (var-set devices-under-maintenance (- (var-get devices-under-maintenance) u1))
            true
        )
        (if (is-eq old-status STATUS_RECALLED)
            (var-set devices-recalled (- (var-get devices-recalled) u1))
            true
        )
        
        (ok true)
    )
)

(define-public (update-device-location (device-id uint) (new-location (string-ascii 100)) (new-department (string-ascii 50)))
    (let 
        (
            (device (unwrap! (map-get? medical-devices device-id) ERR_DEVICE_NOT_FOUND))
        )
        (asserts! (is-authorized tx-sender) ERR_UNAUTHORIZED)
        (map-set medical-devices device-id (merge device {
            location: new-location,
            department: new-department
        }))
        (ok true)
    )
)

;; Maintenance Management
(define-public (schedule-maintenance 
    (device-id uint)
    (maintenance-type (string-ascii 50))
    (scheduled-date uint)
    (technician principal)
    (description (string-ascii 500))
)
    (let 
        (
            (maintenance-id (var-get next-maintenance-id))
            (device (unwrap! (map-get? medical-devices device-id) ERR_DEVICE_NOT_FOUND))
        )
        (asserts! (is-authorized tx-sender) ERR_UNAUTHORIZED)
        (asserts! (is-some (map-get? authorized-technicians technician)) ERR_UNAUTHORIZED)
        
        (map-set maintenance-records maintenance-id {
            device-id: device-id,
            maintenance-type: maintenance-type,
            scheduled-date: scheduled-date,
            completed-date: u0,
            technician: technician,
            description: description,
            cost: u0,
            status: "scheduled",
            next-maintenance: u0,
            parts-replaced: "",
            compliance-verified: false
        })
        
        (var-set next-maintenance-id (+ maintenance-id u1))
        (ok maintenance-id)
    )
)

(define-public (complete-maintenance 
    (maintenance-id uint)
    (cost uint)
    (parts-replaced (string-ascii 200))
    (next-maintenance-date uint)
)
    (let 
        (
            (maintenance (unwrap! (map-get? maintenance-records maintenance-id) ERR_MAINTENANCE_NOT_FOUND))
            (device-id (get device-id maintenance))
            (device (unwrap! (map-get? medical-devices device-id) ERR_DEVICE_NOT_FOUND))
            (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
        )
        (asserts! (is-authorized tx-sender) ERR_UNAUTHORIZED)
        (asserts! (is-eq tx-sender (get technician maintenance)) ERR_UNAUTHORIZED)
        
        ;; Update maintenance record
        (map-set maintenance-records maintenance-id (merge maintenance {
            completed-date: current-time,
            cost: cost,
            status: "completed",
            next-maintenance: next-maintenance-date,
            parts-replaced: parts-replaced,
            compliance-verified: true
        }))
        
        ;; Update device maintenance info
        (map-set medical-devices device-id (merge device {
            last-maintenance: current-time,
            next-maintenance: next-maintenance-date,
            status: STATUS_ACTIVE
        }))
        
        ;; Update technician performance
        (let 
            (
                (tech-info (unwrap-panic (map-get? authorized-technicians (get technician maintenance))))
            )
            (map-set authorized-technicians (get technician maintenance) 
                (merge tech-info { performance-rating: (min-uint u100 (+ (get performance-rating tech-info) u2)) })
            )
        )
        
        (ok true)
    )
)

;; Usage Tracking
(define-public (log-device-usage 
    (device-id uint)
    (duration-hours uint)
    (department (string-ascii 50))
    (patient-count uint)
    (performance-rating uint)
    (notes (string-ascii 200))
)
    (let 
        (
            (device (unwrap! (map-get? medical-devices device-id) ERR_DEVICE_NOT_FOUND))
            (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
            (log-id (+ (get total-usage-hours device) u1))
        )
        (asserts! (is-authorized tx-sender) ERR_UNAUTHORIZED)
        (asserts! (<= performance-rating u10) ERR_INVALID_PARAMETERS)
        
        (map-set device-usage-logs { device-id: device-id, log-id: log-id } {
            usage-date: current-time,
            duration-hours: duration-hours,
            operator: tx-sender,
            department: department,
            patient-count: patient-count,
            performance-rating: performance-rating,
            notes: notes
        })
        
        ;; Update device usage hours
        (map-set medical-devices device-id (merge device {
            total-usage-hours: (+ (get total-usage-hours device) duration-hours)
        }))
        
        (ok true)
    )
)

;; Recall Management
(define-public (issue-recall-notice 
    (manufacturer (string-ascii 100))
    (affected-models (string-ascii 200))
    (recall-reason (string-ascii 300))
    (severity-level uint)
    (action-required (string-ascii 200))
    (deadline uint)
)
    (let 
        (
            (recall-id (var-get next-recall-id))
            (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
        )
        (asserts! (is-eq tx-sender (var-get contract-admin)) ERR_UNAUTHORIZED)
        (asserts! (<= severity-level u5) ERR_INVALID_PARAMETERS)
        
        (map-set recall-notices recall-id {
            manufacturer: manufacturer,
            affected-models: affected-models,
            recall-reason: recall-reason,
            severity-level: severity-level,
            recall-date: current-time,
            action-required: action-required,
            deadline: deadline,
            affected-device-count: u0,
            compliance-status: "active"
        })
        
        (var-set next-recall-id (+ recall-id u1))
        (ok recall-id)
    )
)

;; Certification Management
(define-public (add-device-certification 
    (device-id uint)
    (cert-type (string-ascii 50))
    (issuing-authority (string-ascii 100))
    (certification-number (string-ascii 100))
    (expiry-date uint)
)
    (let 
        (
            (device (unwrap! (map-get? medical-devices device-id) ERR_DEVICE_NOT_FOUND))
            (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
        )
        (asserts! (is-authorized tx-sender) ERR_UNAUTHORIZED)
        (asserts! (> expiry-date current-time) ERR_INVALID_PARAMETERS)
        
        (map-set device-certifications { device-id: device-id, cert-type: cert-type } {
            issuing-authority: issuing-authority,
            certification-number: certification-number,
            issue-date: current-time,
            expiry-date: expiry-date,
            renewal-required: false,
            compliance-level: "valid"
        })
        
        ;; Update device certification status
        (map-set medical-devices device-id (merge device {
            certification-status: "certified",
            compliance-score: (min-uint u100 (+ (get compliance-score device) u10))
        }))
        
        (ok true)
    )
)

;; Analytics Functions
(define-public (calculate-device-analytics (device-id uint))
    (let 
        (
            (device (unwrap! (map-get? medical-devices device-id) ERR_DEVICE_NOT_FOUND))
            (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
            (days-since-purchase (/ (- current-time (get purchase-date device)) u86400))
            (utilization-rate (if (> days-since-purchase u0)
                                 (/ (get total-usage-hours device) (* days-since-purchase u24))
                                 u0))
        )
        (asserts! (is-authorized tx-sender) ERR_UNAUTHORIZED)
        
        (map-set device-analytics device-id {
            device-id: device-id,
            utilization-rate: utilization-rate,
            maintenance-frequency: u4,  ;; quarterly
            downtime-hours: u0,
            cost-per-hour: u50,
            reliability-score: (get compliance-score device),
            last-updated: current-time
        })
        (ok true)
    )
)

;; Read-Only Functions
(define-read-only (get-device (device-id uint))
    (map-get? medical-devices device-id)
)

(define-read-only (get-maintenance-record (maintenance-id uint))
    (map-get? maintenance-records maintenance-id)
)

(define-read-only (get-recall-notice (recall-id uint))
    (map-get? recall-notices recall-id)
)

(define-read-only (get-device-certification (device-id uint) (cert-type (string-ascii 50)))
    (map-get? device-certifications { device-id: device-id, cert-type: cert-type })
)

(define-read-only (get-technician-info (technician principal))
    (map-get? authorized-technicians technician)
)

(define-read-only (get-device-analytics (device-id uint))
    (map-get? device-analytics device-id)
)

(define-read-only (get-usage-log (device-id uint) (log-id uint))
    (map-get? device-usage-logs { device-id: device-id, log-id: log-id })
)

(define-read-only (get-contract-stats)
    (ok {
        total-devices: (var-get total-devices-tracked),
        devices-maintenance: (var-get devices-under-maintenance),
        devices-recalled: (var-get devices-recalled),
        next-device-id: (var-get next-device-id),
        compliance-alerts: (var-get compliance-alerts-enabled)
    })
)

(define-read-only (is-device-due-maintenance (device-id uint))
    (let 
        (
            (device (map-get? medical-devices device-id))
            (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
        )
        (match device
            device-data (ok (>= current-time (get next-maintenance device-data)))
            (err ERR_DEVICE_NOT_FOUND)
        )
    )
)

(define-read-only (is-certification-expired (device-id uint) (cert-type (string-ascii 50)))
    (let 
        (
            (cert (map-get? device-certifications { device-id: device-id, cert-type: cert-type }))
            (current-time (unwrap-panic (get-stacks-block-info? time (- stacks-block-height u1))))
        )
        (match cert
            cert-data (ok (>= current-time (get expiry-date cert-data)))
            (err ERR_DEVICE_NOT_FOUND)
        )
    )
)

;; Emergency and Compliance Functions
(define-public (enable-compliance-alerts)
    (begin
        (asserts! (is-eq tx-sender (var-get contract-admin)) ERR_UNAUTHORIZED)
        (var-set compliance-alerts-enabled true)
        (ok true)
    )
)

(define-public (disable-compliance-alerts)
    (begin
        (asserts! (is-eq tx-sender (var-get contract-admin)) ERR_UNAUTHORIZED)
        (var-set compliance-alerts-enabled false)
        (ok true)
    )
)

