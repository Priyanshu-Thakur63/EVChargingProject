;; EVCharging Network Contract
;; Electric vehicle charging payment system with dynamic pricing and reservation management
;; Author: Smart Contract Developer
;; Version: 1.0

;; Define the payment token for charging services
(define-fungible-token ev-charge-token)

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-invalid-station (err u101))
(define-constant err-station-occupied (err u102))
(define-constant err-insufficient-payment (err u103))
(define-constant err-invalid-amount (err u104))
(define-constant err-reservation-not-found (err u105))
(define-constant err-unauthorized-access (err u106))
(define-constant err-invalid-time (err u107))

;; Data Variables
(define-data-var next-station-id uint u1)
(define-data-var base-price-per-kwh uint u50) ;; Base price: 50 microSTX per kWh
(define-data-var peak-hour-multiplier uint u150) ;; 1.5x multiplier during peak hours
(define-data-var total-revenue uint u0)

;; Charging Station Data Structure
(define-map charging-stations
  { station-id: uint }
  {
    location: (string-ascii 100),
    power-capacity: uint, ;; in kW
    current-price-per-kwh: uint,
    is-available: bool,
    owner: principal,
    total-energy-sold: uint
  }
)

;; Reservation Data Structure
(define-map reservations
  { reservation-id: uint }
  {
    station-id: uint,
    user: principal,
    start-time: uint,
    duration-hours: uint,
    estimated-cost: uint,
    status: (string-ascii 20), ;; "active", "completed", "cancelled"
    energy-consumed: uint
  }
)

;; User reservation tracking
(define-map user-reservations principal uint) ;; Maps user to their current reservation ID
(define-data-var next-reservation-id uint u1)

;; Revenue tracking per station
(define-map station-revenue uint uint)

;; Helper function to calculate dynamic pricing based on time and demand
(define-private (calculate-dynamic-price (base-price uint) (hour uint) (demand-factor uint))
  (let ((time-multiplier (if (or (and (>= hour u7) (<= hour u9)) ;; Morning peak
                                (and (>= hour u17) (<= hour u19))) ;; Evening peak
                           (var-get peak-hour-multiplier)
                           u100)))
    (/ (* (* base-price time-multiplier) (+ u100 demand-factor)) u10000)))

;; Function 1: Reserve Charging Slot with Dynamic Pricing
(define-public (reserve-charging-slot 
    (station-id uint) 
    (start-time uint) 
    (duration-hours uint) 
    (estimated-energy-kwh uint)
    (current-hour uint))
  (let (
    (station (unwrap! (map-get? charging-stations {station-id: station-id}) err-invalid-station))
    (reservation-id (var-get next-reservation-id))
    (base-price (var-get base-price-per-kwh))
    (demand-factor u20) ;; 20% demand surcharge (could be dynamic based on station usage)
    (dynamic-price (calculate-dynamic-price base-price current-hour demand-factor))
    (estimated-cost (* estimated-energy-kwh dynamic-price))
  )
    ;; Validate inputs
    (asserts! (get is-available station) err-station-occupied)
    (asserts! (> duration-hours u0) err-invalid-time)
    (asserts! (> estimated-energy-kwh u0) err-invalid-amount)
    (asserts! (<= estimated-energy-kwh (get power-capacity station)) err-invalid-amount)
    
    ;; Check if user already has an active reservation
    (asserts! (is-none (map-get? user-reservations tx-sender)) (err u108))
    
    ;; Update station availability
    (map-set charging-stations 
      {station-id: station-id}
      (merge station {is-available: false, current-price-per-kwh: dynamic-price}))
    
    ;; Create reservation
    (map-set reservations
      {reservation-id: reservation-id}
      {
        station-id: station-id,
        user: tx-sender,
        start-time: start-time,
        duration-hours: duration-hours,
        estimated-cost: estimated-cost,
        status: "active",
        energy-consumed: u0
      })
    
    ;; Track user's active reservation
    (map-set user-reservations tx-sender reservation-id)
    
    ;; Increment reservation counter
    (var-set next-reservation-id (+ reservation-id u1))
    
    ;; Return reservation details
    (ok {
      reservation-id: reservation-id,
      station-id: station-id,
      dynamic-price-per-kwh: dynamic-price,
      estimated-cost: estimated-cost,
      start-time: start-time,
      duration: duration-hours
    })))

;; Function 2: Complete Charging Session with Payment Processing
(define-public (complete-charging-session 
    (reservation-id uint) 
    (actual-energy-consumed uint) 
    (payment-amount uint))
  (let (
    (reservation (unwrap! (map-get? reservations {reservation-id: reservation-id}) err-reservation-not-found))
    (station-id (get station-id reservation))
    (station (unwrap! (map-get? charging-stations {station-id: station-id}) err-invalid-station))
    (actual-cost (* actual-energy-consumed (get current-price-per-kwh station)))
    (station-owner (get owner station))
    (owner-share (/ (* actual-cost u90) u100)) ;; 90% to station owner
    (platform-share (- actual-cost owner-share)) ;; 10% platform fee
  )
    ;; Validate authorization
    (asserts! (is-eq (get user reservation) tx-sender) err-unauthorized-access)
    (asserts! (is-eq (get status reservation) "active") (err u109))
    
    ;; Validate payment
    (asserts! (>= payment-amount actual-cost) err-insufficient-payment)
    (asserts! (> actual-energy-consumed u0) err-invalid-amount)
    
    ;; Process STX payment
    (try! (stx-transfer? actual-cost tx-sender (as-contract tx-sender)))
    
    ;; Distribute revenue - Transfer to station owner
    (try! (as-contract (stx-transfer? owner-share tx-sender station-owner)))
    
    ;; Update reservation status
    (map-set reservations
      {reservation-id: reservation-id}
      (merge reservation {
        status: "completed",
        energy-consumed: actual-energy-consumed
      }))
    
    ;; Update station data
    (map-set charging-stations
      {station-id: station-id}
      (merge station {
        is-available: true,
        total-energy-sold: (+ (get total-energy-sold station) actual-energy-consumed)
      }))
    
    ;; Update revenue tracking
    (map-set station-revenue 
      station-id 
      (+ (default-to u0 (map-get? station-revenue station-id)) owner-share))
    
    ;; Clear user's active reservation
    (map-delete user-reservations tx-sender)
    
    ;; Update total platform revenue
    (var-set total-revenue (+ (var-get total-revenue) platform-share))
    
    ;; Return refund if overpaid
    (if (> payment-amount actual-cost)
      (try! (as-contract (stx-transfer? (- payment-amount actual-cost) tx-sender tx-sender)))
      true)
    
    ;; Return session summary
    (ok {
      reservation-id: reservation-id,
      energy-consumed: actual-energy-consumed,
      actual-cost: actual-cost,
      station-owner-payment: owner-share,
      platform-fee: platform-share,
      refund: (if (> payment-amount actual-cost) (- payment-amount actual-cost) u0)
    })))

;; Read-only functions for data retrieval
(define-read-only (get-station-info (station-id uint))
  (map-get? charging-stations {station-id: station-id}))

(define-read-only (get-reservation-info (reservation-id uint))
  (map-get? reservations {reservation-id: reservation-id}))

(define-read-only (get-user-active-reservation (user principal))
  (match (map-get? user-reservations user)
    reservation-id (map-get? reservations {reservation-id: reservation-id})
    none))

(define-read-only (get-current-pricing (hour uint))
  (let ((base-price (var-get base-price-per-kwh))
        (demand-factor u20))
    (calculate-dynamic-price base-price hour demand-factor)))

(define-read-only (get-station-revenue (station-id uint))
  (default-to u0 (map-get? station-revenue station-id)))

(define-read-only (get-platform-stats)
  {
    total-revenue: (var-get total-revenue),
    total-stations: (- (var-get next-station-id) u1),
    base-price-per-kwh: (var-get base-price-per-kwh),
    peak-multiplier: (var-get peak-hour-multiplier)
  })

;; Admin functions (Owner only)
(define-public (register-charging-station 
    (location (string-ascii 100)) 
    (power-capacity uint) 
    (station-owner principal))
  (let ((station-id (var-get next-station-id)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> power-capacity u0) err-invalid-amount)
    
    (map-set charging-stations
      {station-id: station-id}
      {
        location: location,
        power-capacity: power-capacity,
        current-price-per-kwh: (var-get base-price-per-kwh),
        is-available: true,
        owner: station-owner,
        total-energy-sold: u0
      })
    
    (var-set next-station-id (+ station-id u1))
    (ok station-id)))

(define-public (update-base-pricing (new-base-price uint) (new-peak-multiplier uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> new-base-price u0) err-invalid-amount)
    (asserts! (>= new-peak-multiplier u100) err-invalid-amount)
    
    (var-set base-price-per-kwh new-base-price)
    (var-set peak-hour-multiplier new-peak-multiplier)
    (ok true)))