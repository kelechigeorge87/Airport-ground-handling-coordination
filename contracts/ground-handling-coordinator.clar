;; ground-handling-coordinator
;; Coordinate baggage operations, schedule aircraft servicing, manage boarding processes,
;; optimize ramp operations, and track turnaround times

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-data (err u103))
(define-constant err-already-complete (err u104))
(define-constant err-not-started (err u105))

;; Service type constants
(define-constant service-baggage u1)
(define-constant service-refueling u2)
(define-constant service-catering u3)
(define-constant service-cleaning u4)
(define-constant service-maintenance u5)
(define-constant service-boarding u6)
(define-constant service-pushback u7)

;; Status constants
(define-constant status-scheduled u0)
(define-constant status-in-progress u1)
(define-constant status-completed u2)
(define-constant status-delayed u3)
(define-constant status-cancelled u4)

;; Data Variables
(define-data-var turnaround-counter uint u0)
(define-data-var service-task-counter uint u0)
(define-data-var baggage-operation-counter uint u0)
(define-data-var boarding-counter uint u0)

;; Data Maps
(define-map aircraft-turnarounds
    uint
    {
        flight-number: (string-ascii 20),
        aircraft-registration: (string-ascii 20),
        airline: (string-ascii 50),
        arrival-time: uint,
        departure-time: uint,
        gate: (string-ascii 10),
        actual-departure: (optional uint),
        turnaround-duration: (optional uint),
        status: uint,
        coordinator: principal
    }
)

(define-map service-tasks
    uint
    {
        turnaround-id: uint,
        service-type: uint,
        assigned-to: principal,
        scheduled-start: uint,
        scheduled-end: uint,
        actual-start: (optional uint),
        actual-end: (optional uint),
        status: uint,
        notes: (string-ascii 500)
    }
)

(define-map baggage-operations
    uint
    {
        turnaround-id: uint,
        operation-type: (string-ascii 20),
        bag-count: uint,
        start-time: uint,
        end-time: (optional uint),
        handler: principal,
        status: uint,
        destination: (string-ascii 50)
    }
)

(define-map boarding-operations
    uint
    {
        turnaround-id: uint,
        total-passengers: uint,
        boarded-passengers: uint,
        boarding-start: uint,
        boarding-complete: (optional uint),
        gate-agent: principal,
        status: uint,
        boarding-group: uint
    }
)

(define-map ground-staff
    principal
    {
        name: (string-ascii 100),
        role: (string-ascii 50),
        airline: (string-ascii 50),
        authorized: bool,
        certifications: (string-ascii 200)
    }
)

(define-map ramp-equipment
    { turnaround-id: uint, equipment-id: (string-ascii 50) }
    {
        equipment-type: (string-ascii 50),
        assigned-time: uint,
        released-time: (optional uint),
        operator: principal,
        status: uint
    }
)

(define-map turnaround-metrics
    uint
    {
        total-tasks: uint,
        completed-tasks: uint,
        delayed-tasks: uint,
        average-task-duration: uint,
        critical-path-duration: uint,
        on-time: bool
    }
)

;; Authorization Functions
(define-private (is-contract-owner)
    (is-eq tx-sender contract-owner)
)

(define-private (is-authorized-staff)
    (match (map-get? ground-staff tx-sender)
        staff (get authorized staff)
        false
    )
)

;; Public Functions

;; Register ground staff
(define-public (register-staff (staff-address principal)
                              (name (string-ascii 100))
                              (role (string-ascii 50))
                              (airline (string-ascii 50))
                              (certifications (string-ascii 200)))
    (begin
        (asserts! (is-contract-owner) err-owner-only)
        (map-set ground-staff staff-address
            {
                name: name,
                role: role,
                airline: airline,
                authorized: true,
                certifications: certifications
            }
        )
        (ok true)
    )
)

;; Revoke staff authorization
(define-public (revoke-staff (staff-address principal))
    (begin
        (asserts! (is-contract-owner) err-owner-only)
        (match (map-get? ground-staff staff-address)
            staff (map-set ground-staff staff-address
                (merge staff { authorized: false })
            )
            false
        )
        (ok true)
    )
)

;; Create aircraft turnaround
(define-public (create-turnaround (flight-number (string-ascii 20))
                                 (aircraft-registration (string-ascii 20))
                                 (airline (string-ascii 50))
                                 (arrival-time uint)
                                 (departure-time uint)
                                 (gate (string-ascii 10)))
    (let
        (
            (turnaround-id (+ (var-get turnaround-counter) u1))
        )
        (asserts! (is-authorized-staff) err-unauthorized)
        (asserts! (> (len flight-number) u0) err-invalid-data)
        (asserts! (< arrival-time departure-time) err-invalid-data)
        (map-set aircraft-turnarounds turnaround-id
            {
                flight-number: flight-number,
                aircraft-registration: aircraft-registration,
                airline: airline,
                arrival-time: arrival-time,
                departure-time: departure-time,
                gate: gate,
                actual-departure: none,
                turnaround-duration: none,
                status: status-scheduled,
                coordinator: tx-sender
            }
        )
        (var-set turnaround-counter turnaround-id)
        (ok turnaround-id)
    )
)

;; Schedule service task
(define-public (schedule-service-task (turnaround-id uint)
                                     (service-type uint)
                                     (assigned-to principal)
                                     (scheduled-start uint)
                                     (scheduled-end uint)
                                     (notes (string-ascii 500)))
    (let
        (
            (task-id (+ (var-get service-task-counter) u1))
            (turnaround (unwrap! (map-get? aircraft-turnarounds turnaround-id) err-not-found))
        )
        (asserts! (is-authorized-staff) err-unauthorized)
        (asserts! (<= service-type service-pushback) err-invalid-data)
        (asserts! (< scheduled-start scheduled-end) err-invalid-data)
        (map-set service-tasks task-id
            {
                turnaround-id: turnaround-id,
                service-type: service-type,
                assigned-to: assigned-to,
                scheduled-start: scheduled-start,
                scheduled-end: scheduled-end,
                actual-start: none,
                actual-end: none,
                status: status-scheduled,
                notes: notes
            }
        )
        (var-set service-task-counter task-id)
        (ok task-id)
    )
)

;; Start service task
(define-public (start-service-task (task-id uint))
    (let
        (
            (task (unwrap! (map-get? service-tasks task-id) err-not-found))
        )
        (asserts! (is-authorized-staff) err-unauthorized)
        (asserts! (is-eq (get status task) status-scheduled) err-invalid-data)
        (map-set service-tasks task-id
            (merge task {
                status: status-in-progress,
                actual-start: (some stacks-block-height)
            })
        )
        (ok true)
    )
)

;; Complete service task
(define-public (complete-service-task (task-id uint))
    (let
        (
            (task (unwrap! (map-get? service-tasks task-id) err-not-found))
        )
        (asserts! (is-authorized-staff) err-unauthorized)
        (asserts! (is-eq (get status task) status-in-progress) err-invalid-data)
        (map-set service-tasks task-id
            (merge task {
                status: status-completed,
                actual-end: (some stacks-block-height)
            })
        )
        (ok true)
    )
)

;; Create baggage operation
(define-public (create-baggage-operation (turnaround-id uint)
                                        (operation-type (string-ascii 20))
                                        (bag-count uint)
                                        (destination (string-ascii 50)))
    (let
        (
            (operation-id (+ (var-get baggage-operation-counter) u1))
            (turnaround (unwrap! (map-get? aircraft-turnarounds turnaround-id) err-not-found))
        )
        (asserts! (is-authorized-staff) err-unauthorized)
        (asserts! (> bag-count u0) err-invalid-data)
        (map-set baggage-operations operation-id
            {
                turnaround-id: turnaround-id,
                operation-type: operation-type,
                bag-count: bag-count,
                start-time: stacks-block-height,
                end-time: none,
                handler: tx-sender,
                status: status-in-progress,
                destination: destination
            }
        )
        (var-set baggage-operation-counter operation-id)
        (ok operation-id)
    )
)

;; Complete baggage operation
(define-public (complete-baggage-operation (operation-id uint))
    (let
        (
            (operation (unwrap! (map-get? baggage-operations operation-id) err-not-found))
        )
        (asserts! (is-authorized-staff) err-unauthorized)
        (map-set baggage-operations operation-id
            (merge operation {
                status: status-completed,
                end-time: (some stacks-block-height)
            })
        )
        (ok true)
    )
)

;; Start boarding operation
(define-public (start-boarding (turnaround-id uint)
                              (total-passengers uint)
                              (boarding-group uint))
    (let
        (
            (boarding-id (+ (var-get boarding-counter) u1))
            (turnaround (unwrap! (map-get? aircraft-turnarounds turnaround-id) err-not-found))
        )
        (asserts! (is-authorized-staff) err-unauthorized)
        (asserts! (> total-passengers u0) err-invalid-data)
        (map-set boarding-operations boarding-id
            {
                turnaround-id: turnaround-id,
                total-passengers: total-passengers,
                boarded-passengers: u0,
                boarding-start: stacks-block-height,
                boarding-complete: none,
                gate-agent: tx-sender,
                status: status-in-progress,
                boarding-group: boarding-group
            }
        )
        (var-set boarding-counter boarding-id)
        (ok boarding-id)
    )
)

;; Update boarding progress
(define-public (update-boarding-progress (boarding-id uint) (passengers-boarded uint))
    (let
        (
            (boarding (unwrap! (map-get? boarding-operations boarding-id) err-not-found))
        )
        (asserts! (is-authorized-staff) err-unauthorized)
        (asserts! (<= passengers-boarded (get total-passengers boarding)) err-invalid-data)
        (map-set boarding-operations boarding-id
            (merge boarding { boarded-passengers: passengers-boarded })
        )
        (ok true)
    )
)

;; Complete boarding
(define-public (complete-boarding (boarding-id uint))
    (let
        (
            (boarding (unwrap! (map-get? boarding-operations boarding-id) err-not-found))
        )
        (asserts! (is-authorized-staff) err-unauthorized)
        (asserts! (is-eq (get boarded-passengers boarding) (get total-passengers boarding)) err-invalid-data)
        (map-set boarding-operations boarding-id
            (merge boarding {
                status: status-completed,
                boarding-complete: (some stacks-block-height)
            })
        )
        (ok true)
    )
)

;; Assign ramp equipment
(define-public (assign-equipment (turnaround-id uint)
                                (equipment-id (string-ascii 50))
                                (equipment-type (string-ascii 50)))
    (let
        (
            (turnaround (unwrap! (map-get? aircraft-turnarounds turnaround-id) err-not-found))
        )
        (asserts! (is-authorized-staff) err-unauthorized)
        (map-set ramp-equipment { turnaround-id: turnaround-id, equipment-id: equipment-id }
            {
                equipment-type: equipment-type,
                assigned-time: stacks-block-height,
                released-time: none,
                operator: tx-sender,
                status: status-in-progress
            }
        )
        (ok true)
    )
)

;; Release ramp equipment
(define-public (release-equipment (turnaround-id uint) (equipment-id (string-ascii 50)))
    (let
        (
            (equipment (unwrap! (map-get? ramp-equipment { turnaround-id: turnaround-id, equipment-id: equipment-id }) err-not-found))
        )
        (asserts! (is-authorized-staff) err-unauthorized)
        (map-set ramp-equipment { turnaround-id: turnaround-id, equipment-id: equipment-id }
            (merge equipment {
                released-time: (some stacks-block-height),
                status: status-completed
            })
        )
        (ok true)
    )
)

;; Complete turnaround
(define-public (complete-turnaround (turnaround-id uint))
    (let
        (
            (turnaround (unwrap! (map-get? aircraft-turnarounds turnaround-id) err-not-found))
            (duration (- stacks-block-height (get arrival-time turnaround)))
        )
        (asserts! (is-authorized-staff) err-unauthorized)
        (map-set aircraft-turnarounds turnaround-id
            (merge turnaround {
                status: status-completed,
                actual-departure: (some stacks-block-height),
                turnaround-duration: (some duration)
            })
        )
        (ok true)
    )
)

;; Read-only Functions

(define-read-only (get-turnaround (turnaround-id uint))
    (ok (map-get? aircraft-turnarounds turnaround-id))
)

(define-read-only (get-service-task (task-id uint))
    (ok (map-get? service-tasks task-id))
)

(define-read-only (get-baggage-operation (operation-id uint))
    (ok (map-get? baggage-operations operation-id))
)

(define-read-only (get-boarding-operation (boarding-id uint))
    (ok (map-get? boarding-operations boarding-id))
)

(define-read-only (get-staff-info (staff-address principal))
    (ok (map-get? ground-staff staff-address))
)

(define-read-only (get-equipment-assignment (turnaround-id uint) (equipment-id (string-ascii 50)))
    (ok (map-get? ramp-equipment { turnaround-id: turnaround-id, equipment-id: equipment-id }))
)

(define-read-only (get-turnaround-counter)
    (ok (var-get turnaround-counter))
)

(define-read-only (get-service-task-counter)
    (ok (var-get service-task-counter))
)

(define-read-only (get-baggage-operation-counter)
    (ok (var-get baggage-operation-counter))
)

(define-read-only (get-boarding-counter)
    (ok (var-get boarding-counter))
)

(define-read-only (get-contract-owner)
    (ok contract-owner)
)
