;; title: car_rental_fleet_management
;; version: 1.0.0
;; summary: Smart contract for Car Rental Fleet Management

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-STATUS u400)
(define-constant ERR-ALREADY-RENTED u409)
(define-constant ERR-INSUFFICIENT-BALANCE u402)

(define-data-var contract-owner principal tx-sender)
(define-data-var fleet-count uint u0)

(define-map vehicles
  { vehicle-id: uint }
  { make: (string-ascii 32), model: (string-ascii 32), year: uint, status: (string-ascii 10), owner: principal, daily-rate: uint }
)

(define-map rentals
  { rental-id: uint }
  { vehicle-id: uint, renter: principal, start-block: uint, end-block: uint, total-cost: uint, status: (string-ascii 10) }
)

(define-map vehicle-maintenance
  { vehicle-id: uint }
  { last-service: uint, next-service: uint, maintenance-cost: uint }
)

(define-data-var rental-count uint u0)

(define-public (add-vehicle (make (string-ascii 32)) (model (string-ascii 32)) (year uint) (daily-rate uint))
  (let ((vehicle-id (var-get fleet-count)))
    (asserts! (is-eq tx-sender (var-get contract-owner)) (err ERR-UNAUTHORIZED))
    (map-set vehicles
      { vehicle-id: vehicle-id }
      { make: make, model: model, year: year, status: "available", owner: tx-sender, daily-rate: daily-rate }
    )
    (var-set fleet-count (+ vehicle-id u1))
    (ok vehicle-id)
  )
)

(define-public (rent-vehicle (vehicle-id uint) (days uint))
  (let ((vehicle (map-get? vehicles { vehicle-id: vehicle-id }))
        (rental-id (var-get rental-count))
        (total-cost u0))
    (asserts! (is-some vehicle) (err ERR-NOT-FOUND))
    (let ((v (unwrap! vehicle (err ERR-NOT-FOUND))))
      (asserts! (is-eq (get status v) "available") (err ERR-ALREADY-RENTED))
      (let ((cost (* (get daily-rate v) days)))
        (map-set rentals
          { rental-id: rental-id }
          { vehicle-id: vehicle-id, renter: tx-sender, start-block: burn-block-height, end-block: (+ burn-block-height (* days u144)), total-cost: cost, status: "active" }
        )
        (map-set vehicles
          { vehicle-id: vehicle-id }
          (merge v { status: "rented" })
        )
        (var-set rental-count (+ rental-id u1))
        (ok rental-id)
      )
    )
  )
)

(define-public (return-vehicle (rental-id uint))
  (let ((rental (map-get? rentals { rental-id: rental-id })))
    (asserts! (is-some rental) (err ERR-NOT-FOUND))
    (let ((r (unwrap! rental (err ERR-NOT-FOUND)))
          (vehicle (map-get? vehicles { vehicle-id: (get vehicle-id r) })))
      (asserts! (is-eq tx-sender (get renter r)) (err ERR-UNAUTHORIZED))
      (asserts! (is-some vehicle) (err ERR-NOT-FOUND))
      (let ((v (unwrap! vehicle (err ERR-NOT-FOUND))))
        (map-set rentals
          { rental-id: rental-id }
          (merge r { status: "completed" })
        )
        (map-set vehicles
          { vehicle-id: (get vehicle-id r) }
          (merge v { status: "available" })
        )
        (ok true)
      )
    )
  )
)

(define-public (schedule-maintenance (vehicle-id uint) (service-block uint) (cost uint))
  (let ((vehicle (map-get? vehicles { vehicle-id: vehicle-id })))
    (asserts! (is-eq tx-sender (var-get contract-owner)) (err ERR-UNAUTHORIZED))
    (asserts! (is-some vehicle) (err ERR-NOT-FOUND))
    (map-set vehicle-maintenance
      { vehicle-id: vehicle-id }
      { last-service: burn-block-height, next-service: service-block, maintenance-cost: cost }
    )
    (ok true)
  )
)

(define-read-only (get-vehicle-status (vehicle-id uint))
  (let ((vehicle (map-get? vehicles { vehicle-id: vehicle-id })))
    (if (is-some vehicle)
      (ok (get status (unwrap! vehicle (err ERR-NOT-FOUND))))
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-rental-details (rental-id uint))
  (let ((rental (map-get? rentals { rental-id: rental-id })))
    (if (is-some rental)
      (ok (unwrap! rental (err ERR-NOT-FOUND)))
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-fleet-size)
  (ok (var-get fleet-count))
)
