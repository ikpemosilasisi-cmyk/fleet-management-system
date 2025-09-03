;; Fleet Management System
;; A comprehensive vehicle tracking platform with maintenance scheduling, fuel monitoring, and driver performance tracking

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-VEHICLE-NOT-FOUND (err u101))
(define-constant ERR-DRIVER-NOT-FOUND (err u102))
(define-constant ERR-INVALID-INPUT (err u103))
(define-constant ERR-ALREADY-EXISTS (err u104))
(define-constant ERR-INSUFFICIENT-FUEL (err u105))

;; Data Variables
(define-data-var next-vehicle-id uint u1)
(define-data-var next-driver-id uint u1)
(define-data-var next-maintenance-id uint u1)

;; Vehicle Management
(define-map vehicles uint {
    owner: principal,
    make: (string-ascii 20),
    model: (string-ascii 20),
    year: uint,
    vin: (string-ascii 17),
    license-plate: (string-ascii 10),
    fuel-level: uint, ;; percentage 0-100
    mileage: uint,
    status: (string-ascii 10), ;; "active", "inactive", "maintenance"
    last-location: {lat: int, lng: int},
    created-at: uint
})

;; Driver Management
(define-map drivers uint {
    name: (string-ascii 50),
    license-number: (string-ascii 20),
    phone: (string-ascii 15),
    rating: uint, ;; 1-100 scale
    total-miles: uint,
    vehicle-assigned: (optional uint),
    status: (string-ascii 10), ;; "active", "inactive", "on-duty"
    created-at: uint
})

;; Maintenance Records
(define-map maintenance-records uint {
    vehicle-id: uint,
    type: (string-ascii 30), ;; "oil-change", "tire-rotation", "inspection", etc.
    description: (string-ascii 200),
    cost: uint,
    scheduled-date: uint,
    completed-date: (optional uint),
    mechanic: (string-ascii 50),
    status: (string-ascii 10) ;; "scheduled", "completed", "overdue"
})

;; Fuel Records
(define-map fuel-records {vehicle-id: uint, timestamp: uint} {
    amount: uint, ;; in liters
    cost: uint, ;; in micro-STX
    location: (string-ascii 50),
    fuel-type: (string-ascii 10)
})

;; Route Tracking
(define-map route-logs {vehicle-id: uint, timestamp: uint} {
    driver-id: uint,
    start-location: {lat: int, lng: int},
    end-location: {lat: int, lng: int},
    distance: uint, ;; in meters
    duration: uint, ;; in minutes
    fuel-consumed: uint, ;; in liters
    status: (string-ascii 15) ;; "in-progress", "completed"
})

;; Public Functions

;; Vehicle Management Functions
(define-public (register-vehicle 
    (make (string-ascii 20))
    (model (string-ascii 20))
    (year uint)
    (vin (string-ascii 17))
    (license-plate (string-ascii 10)))
    (let ((vehicle-id (var-get next-vehicle-id)))
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
        (asserts! (> year u1900) ERR-INVALID-INPUT)
        (asserts! (< year u2050) ERR-INVALID-INPUT)
        (map-set vehicles vehicle-id {
            owner: tx-sender,
            make: make,
            model: model,
            year: year,
            vin: vin,
            license-plate: license-plate,
            fuel-level: u100,
            mileage: u0,
            status: "active",
            last-location: {lat: 0, lng: 0},
            created-at: stacks-block-height
        })
        (var-set next-vehicle-id (+ vehicle-id u1))
        (ok vehicle-id)))

(define-public (update-vehicle-location (vehicle-id uint) (lat int) (lng int))
    (let ((vehicle (unwrap! (map-get? vehicles vehicle-id) ERR-VEHICLE-NOT-FOUND)))
        (asserts! (is-eq tx-sender (get owner vehicle)) ERR-NOT-AUTHORIZED)
        (map-set vehicles vehicle-id 
            (merge vehicle {last-location: {lat: lat, lng: lng}}))
        (ok true)))

(define-public (update-fuel-level (vehicle-id uint) (fuel-level uint))
    (let ((vehicle (unwrap! (map-get? vehicles vehicle-id) ERR-VEHICLE-NOT-FOUND)))
        (asserts! (is-eq tx-sender (get owner vehicle)) ERR-NOT-AUTHORIZED)
        (asserts! (<= fuel-level u100) ERR-INVALID-INPUT)
        (map-set vehicles vehicle-id 
            (merge vehicle {fuel-level: fuel-level}))
        (ok true)))

;; Driver Management Functions
(define-public (register-driver
    (name (string-ascii 50))
    (license-number (string-ascii 20))
    (phone (string-ascii 15)))
    (let ((driver-id (var-get next-driver-id)))
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
        (map-set drivers driver-id {
            name: name,
            license-number: license-number,
            phone: phone,
            rating: u50,
            total-miles: u0,
            vehicle-assigned: none,
            status: "active",
            created-at: stacks-block-height
        })
        (var-set next-driver-id (+ driver-id u1))
        (ok driver-id)))

(define-public (assign-driver-to-vehicle (driver-id uint) (vehicle-id uint))
    (let ((driver (unwrap! (map-get? drivers driver-id) ERR-DRIVER-NOT-FOUND))
          (vehicle (unwrap! (map-get? vehicles vehicle-id) ERR-VEHICLE-NOT-FOUND)))
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
        (map-set drivers driver-id 
            (merge driver {vehicle-assigned: (some vehicle-id)}))
        (ok true)))

(define-public (update-driver-rating (driver-id uint) (rating uint))
    (let ((driver (unwrap! (map-get? drivers driver-id) ERR-DRIVER-NOT-FOUND)))
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
        (asserts! (and (>= rating u1) (<= rating u100)) ERR-INVALID-INPUT)
        (map-set drivers driver-id 
            (merge driver {rating: rating}))
        (ok true)))

;; Maintenance Functions
(define-public (schedule-maintenance
    (vehicle-id uint)
    (maintenance-type (string-ascii 30))
    (description (string-ascii 200))
    (scheduled-date uint)
    (estimated-cost uint)
    (mechanic (string-ascii 50)))
    (let ((maintenance-id (var-get next-maintenance-id))
          (vehicle (unwrap! (map-get? vehicles vehicle-id) ERR-VEHICLE-NOT-FOUND)))
        (asserts! (is-eq tx-sender (get owner vehicle)) ERR-NOT-AUTHORIZED)
        (map-set maintenance-records maintenance-id {
            vehicle-id: vehicle-id,
            type: maintenance-type,
            description: description,
            cost: estimated-cost,
            scheduled-date: scheduled-date,
            completed-date: none,
            mechanic: mechanic,
            status: "scheduled"
        })
        (var-set next-maintenance-id (+ maintenance-id u1))
        (ok maintenance-id)))

(define-public (complete-maintenance (maintenance-id uint) (actual-cost uint))
    (let ((maintenance (unwrap! (map-get? maintenance-records maintenance-id) ERR-INVALID-INPUT)))
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
        (map-set maintenance-records maintenance-id 
            (merge maintenance {
                cost: actual-cost,
                completed-date: (some stacks-block-height),
                status: "completed"
            }))
        (ok true)))

;; Fuel Tracking Functions
(define-public (log-fuel-purchase
    (vehicle-id uint)
    (amount uint)
    (cost uint)
    (location (string-ascii 50))
    (fuel-type (string-ascii 10)))
    (let ((vehicle (unwrap! (map-get? vehicles vehicle-id) ERR-VEHICLE-NOT-FOUND))
          (timestamp stacks-block-height))
        (asserts! (is-eq tx-sender (get owner vehicle)) ERR-NOT-AUTHORIZED)
        (map-set fuel-records {vehicle-id: vehicle-id, timestamp: timestamp} {
            amount: amount,
            cost: cost,
            location: location,
            fuel-type: fuel-type
        })
        (ok true)))

;; Route Tracking Functions
(define-public (start-route
    (vehicle-id uint)
    (driver-id uint)
    (start-lat int)
    (start-lng int))
    (let ((vehicle (unwrap! (map-get? vehicles vehicle-id) ERR-VEHICLE-NOT-FOUND))
          (driver (unwrap! (map-get? drivers driver-id) ERR-DRIVER-NOT-FOUND))
          (timestamp stacks-block-height))
        (asserts! (is-eq tx-sender (get owner vehicle)) ERR-NOT-AUTHORIZED)
        (map-set route-logs {vehicle-id: vehicle-id, timestamp: timestamp} {
            driver-id: driver-id,
            start-location: {lat: start-lat, lng: start-lng},
            end-location: {lat: 0, lng: 0},
            distance: u0,
            duration: u0,
            fuel-consumed: u0,
            status: "in-progress"
        })
        (ok timestamp)))

(define-public (complete-route
    (vehicle-id uint)
    (timestamp uint)
    (end-lat int)
    (end-lng int)
    (distance uint)
    (fuel-consumed uint))
    (let ((route (unwrap! (map-get? route-logs {vehicle-id: vehicle-id, timestamp: timestamp}) ERR-INVALID-INPUT))
          (vehicle (unwrap! (map-get? vehicles vehicle-id) ERR-VEHICLE-NOT-FOUND))
          (driver-id (get driver-id route))
          (driver (unwrap! (map-get? drivers driver-id) ERR-DRIVER-NOT-FOUND))
          (duration (- stacks-block-height timestamp)))
        (asserts! (is-eq tx-sender (get owner vehicle)) ERR-NOT-AUTHORIZED)
        (map-set route-logs {vehicle-id: vehicle-id, timestamp: timestamp}
            (merge route {
                end-location: {lat: end-lat, lng: end-lng},
                distance: distance,
                duration: duration,
                fuel-consumed: fuel-consumed,
                status: "completed"
            }))
        ;; Update vehicle mileage and driver total miles
        (map-set vehicles vehicle-id 
            (merge vehicle {mileage: (+ (get mileage vehicle) distance)}))
        (map-set drivers driver-id 
            (merge driver {total-miles: (+ (get total-miles driver) distance)}))
        (ok true)))

;; Read-Only Functions

(define-read-only (get-vehicle (vehicle-id uint))
    (map-get? vehicles vehicle-id))

(define-read-only (get-driver (driver-id uint))
    (map-get? drivers driver-id))

(define-read-only (get-maintenance-record (maintenance-id uint))
    (map-get? maintenance-records maintenance-id))

(define-read-only (get-fuel-record (vehicle-id uint) (timestamp uint))
    (map-get? fuel-records {vehicle-id: vehicle-id, timestamp: timestamp}))

(define-read-only (get-route-log (vehicle-id uint) (timestamp uint))
    (map-get? route-logs {vehicle-id: vehicle-id, timestamp: timestamp}))

(define-read-only (get-vehicle-fuel-status (vehicle-id uint))
    (match (map-get? vehicles vehicle-id)
        vehicle (ok (get fuel-level vehicle))
        ERR-VEHICLE-NOT-FOUND))

(define-read-only (get-driver-performance (driver-id uint))
    (match (map-get? drivers driver-id)
        driver (ok {
            rating: (get rating driver),
            total-miles: (get total-miles driver),
            status: (get status driver)
        })
        ERR-DRIVER-NOT-FOUND))

(define-read-only (get-fleet-summary)
    (ok {
        total-vehicles: (- (var-get next-vehicle-id) u1),
        total-drivers: (- (var-get next-driver-id) u1),
        total-maintenance-records: (- (var-get next-maintenance-id) u1)
    }))

