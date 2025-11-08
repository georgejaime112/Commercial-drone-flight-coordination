;; Drone Flight Coordinator
;; Comprehensive smart contract for processing drone flight permits, coordinating airspace clearances,
;; preventing collisions, tracking operations, and ensuring FAA compliance

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-airspace-conflict (err u103))
(define-constant err-invalid-altitude (err u104))
(define-constant err-permit-expired (err u105))

;; Data Variables
(define-data-var permit-id-nonce uint u0)
(define-data-var flight-id-nonce uint u0)
(define-data-var airspace-id-nonce uint u0)

;; Permit status codes
(define-constant status-pending u1)
(define-constant status-approved u2)
(define-constant status-active u3)
(define-constant status-completed u4)
(define-constant status-cancelled u5)

;; Data Maps

;; Drone operators registry
(define-map operators
    { operator-id: principal }
    {
        company-name: (string-ascii 100),
        faa-registration: (string-ascii 50),
        is-authorized: bool,
        total-flights: uint,
        violations: uint
    }
)

;; Flight permits
(define-map flight-permits
    { permit-id: uint }
    {
        operator: principal,
        departure-location: (string-ascii 100),
        destination-location: (string-ascii 100),
        planned-altitude-meters: uint,
        duration-blocks: uint,
        status: uint,
        issue-date: uint,
        expiry-date: uint,
        cleared: bool
    }
)

;; Active flights tracking
(define-map active-flights
    { flight-id: uint }
    {
        permit-id: uint,
        operator: principal,
        current-latitude: int,
        current-longitude: int,
        current-altitude: uint,
        start-time: uint,
        status: uint,
        airspace-ids: (list 10 uint)
    }
)

;; Airspace sectors
(define-map airspace-sectors
    { airspace-id: uint }
    {
        sector-name: (string-ascii 100),
        center-latitude: int,
        center-longitude: int,
        radius-meters: uint,
        min-altitude: uint,
        max-altitude: uint,
        is-restricted: bool,
        active-flights-count: uint
    }
)

;; Airspace clearances
(define-map clearances
    { permit-id: uint, airspace-id: uint }
    {
        granted-date: uint,
        valid-until: uint,
        altitude-restriction: uint,
        is-active: bool
    }
)

;; Collision alerts
(define-map collision-alerts
    { alert-id: uint }
    {
        flight-id-1: uint,
        flight-id-2: uint,
        detection-time: uint,
        distance-meters: uint,
        altitude-diff-meters: uint,
        severity: uint,
        resolved: bool
    }
)

;; Violation records
(define-map violations
    { operator: principal, violation-number: uint }
    {
        violation-date: uint,
        flight-id: (optional uint),
        violation-type: (string-ascii 100),
        fine-amount: uint,
        resolved: bool
    }
)

;; Violation counter
(define-map operator-violation-count
    { operator: principal }
    { count: uint }
)

;; Read-only functions

(define-read-only (get-operator (operator principal))
    (map-get? operators { operator-id: operator })
)

(define-read-only (get-permit (id uint))
    (map-get? flight-permits { permit-id: id })
)

(define-read-only (get-active-flight (id uint))
    (map-get? active-flights { flight-id: id })
)

(define-read-only (get-airspace-sector (id uint))
    (map-get? airspace-sectors { airspace-id: id })
)

(define-read-only (get-clearance (permit-id uint) (airspace-id uint))
    (map-get? clearances { permit-id: permit-id, airspace-id: airspace-id })
)

(define-read-only (is-operator-authorized (operator principal))
    (match (get-operator operator)
        operator-data (get is-authorized operator-data)
        false
    )
)

;; Public functions

;; Register drone operator
(define-public (register-operator
    (operator principal)
    (company (string-ascii 100))
    (faa-reg (string-ascii 50)))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (ok (map-set operators
            { operator-id: operator }
            {
                company-name: company,
                faa-registration: faa-reg,
                is-authorized: true,
                total-flights: u0,
                violations: u0
            }
        ))
    )
)

;; Register airspace sector
(define-public (register-airspace
    (sector-name (string-ascii 100))
    (lat int)
    (lon int)
    (radius uint)
    (min-alt uint)
    (max-alt uint)
    (restricted bool))
    (let
        (
            (airspace-id (+ (var-get airspace-id-nonce) u1))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        (map-set airspace-sectors
            { airspace-id: airspace-id }
            {
                sector-name: sector-name,
                center-latitude: lat,
                center-longitude: lon,
                radius-meters: radius,
                min-altitude: min-alt,
                max-altitude: max-alt,
                is-restricted: restricted,
                active-flights-count: u0
            }
        )
        
        (var-set airspace-id-nonce airspace-id)
        (ok airspace-id)
    )
)

;; Apply for flight permit
(define-public (apply-for-permit
    (departure (string-ascii 100))
    (destination (string-ascii 100))
    (altitude uint)
    (duration uint))
    (let
        (
            (permit-id (+ (var-get permit-id-nonce) u1))
            (current-block stacks-block-height)
        )
        (asserts! (is-operator-authorized tx-sender) err-unauthorized)
        (asserts! (<= altitude u400) err-invalid-altitude)
        
        (map-set flight-permits
            { permit-id: permit-id }
            {
                operator: tx-sender,
                departure-location: departure,
                destination-location: destination,
                planned-altitude-meters: altitude,
                duration-blocks: duration,
                status: status-pending,
                issue-date: current-block,
                expiry-date: (+ current-block duration),
                cleared: false
            }
        )
        
        (var-set permit-id-nonce permit-id)
        (ok permit-id)
    )
)

;; Approve flight permit
(define-public (approve-permit (permit-id uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (match (get-permit permit-id)
            permit-data
            (ok (map-set flight-permits
                { permit-id: permit-id }
                (merge permit-data { 
                    status: status-approved,
                    cleared: true
                })
            ))
            err-not-found
        )
    )
)

;; Grant airspace clearance
(define-public (grant-clearance
    (permit-id uint)
    (airspace-id uint)
    (altitude-limit uint)
    (valid-duration uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        (ok (map-set clearances
            { permit-id: permit-id, airspace-id: airspace-id }
            {
                granted-date: stacks-block-height,
                valid-until: (+ stacks-block-height valid-duration),
                altitude-restriction: altitude-limit,
                is-active: true
            }
        ))
    )
)

;; Start flight
(define-public (start-flight
    (permit-id uint)
    (start-lat int)
    (start-lon int)
    (airspace-ids (list 10 uint)))
    (let
        (
            (flight-id (+ (var-get flight-id-nonce) u1))
        )
        (asserts! (is-operator-authorized tx-sender) err-unauthorized)
        
        (match (get-permit permit-id)
            permit-data
            (begin
                (asserts! (is-eq (get operator permit-data) tx-sender) err-unauthorized)
                (asserts! (get cleared permit-data) err-airspace-conflict)
                
                (map-set active-flights
                    { flight-id: flight-id }
                    {
                        permit-id: permit-id,
                        operator: tx-sender,
                        current-latitude: start-lat,
                        current-longitude: start-lon,
                        current-altitude: (get planned-altitude-meters permit-data),
                        start-time: stacks-block-height,
                        status: status-active,
                        airspace-ids: airspace-ids
                    }
                )
                
                (map-set flight-permits
                    { permit-id: permit-id }
                    (merge permit-data { status: status-active })
                )
                
                (match (get-operator tx-sender)
                    operator-data
                    (map-set operators
                        { operator-id: tx-sender }
                        (merge operator-data {
                            total-flights: (+ (get total-flights operator-data) u1)
                        })
                    )
                    false
                )
                
                (var-set flight-id-nonce flight-id)
                (ok flight-id)
            )
            err-not-found
        )
    )
)

;; Update flight position
(define-public (update-flight-position
    (flight-id uint)
    (lat int)
    (lon int)
    (altitude uint))
    (match (get-active-flight flight-id)
        flight-data
        (begin
            (asserts! (is-eq (get operator flight-data) tx-sender) err-unauthorized)
            (ok (map-set active-flights
                { flight-id: flight-id }
                (merge flight-data {
                    current-latitude: lat,
                    current-longitude: lon,
                    current-altitude: altitude
                })
            ))
        )
        err-not-found
    )
)

;; Complete flight
(define-public (complete-flight (flight-id uint))
    (match (get-active-flight flight-id)
        flight-data
        (begin
            (asserts! (is-eq (get operator flight-data) tx-sender) err-unauthorized)
            
            (map-set active-flights
                { flight-id: flight-id }
                (merge flight-data { status: status-completed })
            )
            
            (match (get-permit (get permit-id flight-data))
                permit-data
                (map-set flight-permits
                    { permit-id: (get permit-id flight-data) }
                    (merge permit-data { status: status-completed })
                )
                false
            )
            
            (ok true)
        )
        err-not-found
    )
)

;; Record violation
(define-public (record-violation
    (operator principal)
    (violation-type (string-ascii 100))
    (fine uint))
    (let
        (
            (current-count (default-to u0 
                (get count (map-get? operator-violation-count { operator: operator }))))
            (new-count (+ current-count u1))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        (map-set violations
            { operator: operator, violation-number: new-count }
            {
                violation-date: stacks-block-height,
                flight-id: none,
                violation-type: violation-type,
                fine-amount: fine,
                resolved: false
            }
        )
        
        (map-set operator-violation-count
            { operator: operator }
            { count: new-count }
        )
        
        (match (get-operator operator)
            operator-data
            (map-set operators
                { operator-id: operator }
                (merge operator-data {
                    violations: new-count
                })
            )
            false
        )
        
        (ok new-count)
    )
)
