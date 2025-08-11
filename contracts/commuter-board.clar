;; Basic Commuter Ride Board
;; Daily transportation sharing system with route matching, cost splitting, and reliability tracking

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-input (err u103))
(define-constant err-already-exists (err u104))

(define-data-var next-ride-id uint u1)

(define-map rides
    { ride-id: uint }
    {
        driver: principal,
        origin: (string-ascii 50),
        destination: (string-ascii 50),
        departure-time: uint,
        seats-available: uint,
        cost-per-seat: uint,
        active: bool,
        created-at: uint
    }
)

(define-map ride-passengers
    { ride-id: uint, passenger: principal }
    { joined-at: uint, paid: bool }
)

(define-map driver-ratings
    { driver: principal }
    { total-rating: uint, ride-count: uint }
)

(define-map passenger-ratings
    { passenger: principal }
    { total-rating: uint, ride-count: uint }
)

(define-public (create-ride (origin (string-ascii 50)) (destination (string-ascii 50)) (departure-time uint) (seats-available uint) (cost-per-seat uint))
    (let ((ride-id (var-get next-ride-id)))
        (asserts! (> seats-available u0) err-invalid-input)
        (asserts! (> departure-time stacks-block-height) err-invalid-input)
        (map-set rides
            { ride-id: ride-id }
            {
                driver: tx-sender,
                origin: origin,
                destination: destination,
                departure-time: departure-time,
                seats-available: seats-available,
                cost-per-seat: cost-per-seat,
                active: true,
                created-at: stacks-block-height
            }
        )
        (var-set next-ride-id (+ ride-id u1))
        (ok ride-id)
    )
)

(define-public (join-ride (ride-id uint))
    (let ((ride-data (unwrap! (map-get? rides { ride-id: ride-id }) err-not-found)))
        (asserts! (get active ride-data) err-invalid-input)
        (asserts! (> (get seats-available ride-data) u0) err-invalid-input)
        (asserts! (not (is-eq tx-sender (get driver ride-data))) err-unauthorized)
        (asserts! (is-none (map-get? ride-passengers { ride-id: ride-id, passenger: tx-sender })) err-already-exists)

        (map-set ride-passengers
            { ride-id: ride-id, passenger: tx-sender }
            { joined-at: stacks-block-height, paid: false }
        )

        (map-set rides
            { ride-id: ride-id }
            (merge ride-data { seats-available: (- (get seats-available ride-data) u1) })
        )

        (ok true)
    )
)

(define-public (cancel-ride (ride-id uint))
    (let ((ride-data (unwrap! (map-get? rides { ride-id: ride-id }) err-not-found)))
        (asserts! (is-eq tx-sender (get driver ride-data)) err-unauthorized)
        (asserts! (get active ride-data) err-invalid-input)

        (map-set rides
            { ride-id: ride-id }
            (merge ride-data { active: false })
        )

        (ok true)
    )
)

(define-public (rate-driver (driver principal) (rating uint))
    (begin
        (asserts! (<= rating u5) err-invalid-input)
        (asserts! (> rating u0) err-invalid-input)

        (let ((current-rating (default-to { total-rating: u0, ride-count: u0 }
                                         (map-get? driver-ratings { driver: driver }))))
            (map-set driver-ratings
                { driver: driver }
                {
                    total-rating: (+ (get total-rating current-rating) rating),
                    ride-count: (+ (get ride-count current-rating) u1)
                }
            )
        )

        (ok true)
    )
)

(define-public (rate-passenger (passenger principal) (rating uint))
    (begin
        (asserts! (<= rating u5) err-invalid-input)
        (asserts! (> rating u0) err-invalid-input)

        (let ((current-rating (default-to { total-rating: u0, ride-count: u0 }
                                         (map-get? passenger-ratings { passenger: passenger }))))
            (map-set passenger-ratings
                { passenger: passenger }
                {
                    total-rating: (+ (get total-rating current-rating) rating),
                    ride-count: (+ (get ride-count current-rating) u1)
                }
            )
        )

        (ok true)
    )
)

(define-read-only (get-ride (ride-id uint))
    (map-get? rides { ride-id: ride-id })
)

(define-read-only (get-driver-rating (driver principal))
    (let ((rating-data (map-get? driver-ratings { driver: driver })))
        (if (is-some rating-data)
            (let ((data (unwrap-panic rating-data)))
                (if (> (get ride-count data) u0)
                    (some (/ (get total-rating data) (get ride-count data)))
                    none
                )
            )
            none
        )
    )
)

(define-read-only (get-passenger-rating (passenger principal))
    (let ((rating-data (map-get? passenger-ratings { passenger: passenger })))
        (if (is-some rating-data)
            (let ((data (unwrap-panic rating-data)))
                (if (> (get ride-count data) u0)
                    (some (/ (get total-rating data) (get ride-count data)))
                    none
                )
            )
            none
        )
    )
)

(define-read-only (is-passenger (ride-id uint) (passenger principal))
    (is-some (map-get? ride-passengers { ride-id: ride-id, passenger: passenger }))
)
