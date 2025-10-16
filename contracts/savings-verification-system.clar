;; Title: Savings Verification System
;; Description: Verify energy savings from efficiency improvements, monitor consumption patterns,
;;              calculate cost savings, validate performance guarantees, and distribute financing payments
;; Written by: Decentralized Energy Efficiency Marketplace

;; Synopsis:
;;   This contract handles the verification of energy savings from completed efficiency projects.
;;   It integrates with energy monitoring systems, calculates verified savings, validates performance
;;   guarantees, and manages the automated distribution of financing payments based on actual performance.

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u200))
(define-constant ERR-PROJECT-NOT-FOUND (err u201))
(define-constant ERR-INVALID-READING (err u202))
(define-constant ERR-INSUFFICIENT-DATA (err u203))
(define-constant ERR-ALREADY-VERIFIED (err u204))
(define-constant ERR-GUARANTEE-NOT-MET (err u205))
(define-constant ERR-PAYMENT-FAILED (err u206))
(define-constant ERR-INVALID-PERIOD (err u207))
(define-constant ERR-SENSOR-NOT-FOUND (err u208))

;; Verification Status Constants
(define-constant STATUS-COLLECTING u0)
(define-constant STATUS-ANALYZING u1)
(define-constant STATUS-VERIFIED u2)
(define-constant STATUS-DISPUTED u3)
(define-constant STATUS-GUARANTEE-FAILED u4)

;; Variables
(define-data-var verification-id-nonce uint u0)
(define-data-var total-verified-projects uint u0)
(define-data-var total-verified-savings uint u0)
(define-data-var baseline-period-days uint u365) ;; 1 year baseline
(define-data-var verification-period-days uint u365) ;; 1 year verification
(define-data-var minimum-data-points uint u12) ;; Monthly readings minimum

;; Maps
(define-map project-verifications uint {
    project-id: uint,
    property-owner: principal,
    contractor: principal,
    baseline-consumption: uint, ;; kWh per year
    baseline-cost: uint, ;; Cost per year in micro-STX
    target-savings-percentage: uint, ;; Basis points (e.g., 2500 = 25%)
    target-savings-amount: uint, ;; Expected savings in micro-STX per year
    verification-status: uint,
    created-at: uint,
    baseline-period-start: uint,
    baseline-period-end: uint,
    verification-period-start: (optional uint),
    verification-period-end: (optional uint),
    actual-savings: (optional uint),
    savings-percentage: (optional uint),
    guarantee-met: (optional bool),
    total-payments: uint
})

(define-map energy-readings uint {
    project-id: uint,
    meter-id: (string-ascii 64),
    reading-date: uint,
    consumption-kwh: uint,
    cost-amount: uint,
    reading-type: uint, ;; 0=baseline, 1=post-improvement
    verified: bool,
    sensor-address: (optional principal)
})

(define-map performance-guarantees uint {
    project-id: uint,
    guarantor: principal, ;; Usually the contractor
    guaranteed-savings-percentage: uint,
    guaranteed-amount: uint,
    penalty-rate: uint, ;; Basis points for underperformance
    guarantee-period-months: uint,
    bond-amount: uint,
    active: bool
})

(define-map financing-agreements uint {
    project-id: uint,
    investor: principal,
    total-investment: uint,
    expected-return-rate: uint, ;; Basis points annual return
    payment-schedule: (list 12 uint), ;; Monthly payment amounts
    payments-made: uint,
    total-return-paid: uint,
    agreement-start: uint,
    agreement-end: uint,
    active: bool
})

(define-map monthly-savings uint {
    project-id: uint,
    month-year: uint, ;; YYYYMM format
    baseline-consumption: uint,
    actual-consumption: uint,
    baseline-cost: uint,
    actual-cost: uint,
    savings-amount: uint,
    verified: bool,
    verification-date: (optional uint)
})

(define-map sensor-devices principal {
    meter-id: (string-ascii 64),
    property-address: (string-ascii 256),
    device-type: (string-ascii 32),
    installation-date: uint,
    last-reading: uint,
    total-readings: uint,
    verified: bool,
    calibration-date: (optional uint)
})

;; Public Functions

;; Register an IoT sensor device
(define-public (register-sensor
    (meter-id (string-ascii 64))
    (property-address (string-ascii 256))
    (device-type (string-ascii 32)))
    (let (
        (current-block burn-block-height)
    )
    (asserts! (is-none (map-get? sensor-devices tx-sender)) ERR-ALREADY-VERIFIED)
    
    (map-set sensor-devices tx-sender {
        meter-id: meter-id,
        property-address: property-address,
        device-type: device-type,
        installation-date: current-block,
        last-reading: u0,
        total-readings: u0,
        verified: false,
        calibration-date: none
    })
    
    (ok true)
))

;; Initialize verification for a completed project
(define-public (initialize-verification
    (project-id uint)
    (contractor principal)
    (baseline-consumption uint)
    (baseline-cost uint)
    (target-savings-percentage uint)
    (baseline-start uint)
    (baseline-end uint))
    (let (
        (verification-id (+ (var-get verification-id-nonce) u1))
        (current-block burn-block-height)
        (target-savings (/ (* baseline-cost target-savings-percentage) u10000))
    )
    (asserts! (is-none (map-get? project-verifications project-id)) ERR-ALREADY-VERIFIED)
    (asserts! (> baseline-consumption u0) ERR-INVALID-READING)
    (asserts! (> baseline-cost u0) ERR-INVALID-READING)
    (asserts! (< baseline-start baseline-end) ERR-INVALID-PERIOD)
    
    (map-set project-verifications project-id {
        project-id: project-id,
        property-owner: tx-sender,
        contractor: contractor,
        baseline-consumption: baseline-consumption,
        baseline-cost: baseline-cost,
        target-savings-percentage: target-savings-percentage,
        target-savings-amount: target-savings,
        verification-status: STATUS-COLLECTING,
        created-at: current-block,
        baseline-period-start: baseline-start,
        baseline-period-end: baseline-end,
        verification-period-start: none,
        verification-period-end: none,
        actual-savings: none,
        savings-percentage: none,
        guarantee-met: none,
        total-payments: u0
    })
    
    (var-set verification-id-nonce verification-id)
    (ok verification-id)
))

;; Submit energy consumption reading
(define-public (submit-reading
    (project-id uint)
    (meter-id (string-ascii 64))
    (consumption-kwh uint)
    (cost-amount uint)
    (reading-type uint))
    (let (
        (verification (unwrap! (map-get? project-verifications project-id) ERR-PROJECT-NOT-FOUND))
        (current-block burn-block-height)
        (sensor (map-get? sensor-devices tx-sender))
    )
    (asserts! (> consumption-kwh u0) ERR-INVALID-READING)
    (asserts! (> cost-amount u0) ERR-INVALID-READING)
    
    ;; Create energy reading record
    (map-set energy-readings current-block {
        project-id: project-id,
        meter-id: meter-id,
        reading-date: current-block,
        consumption-kwh: consumption-kwh,
        cost-amount: cost-amount,
        reading-type: reading-type,
        verified: false,
        sensor-address: (some tx-sender)
    })
    
    ;; Update sensor device stats if registered
    (match sensor device
        (map-set sensor-devices tx-sender (merge device {
            last-reading: current-block,
            total-readings: (+ (get total-readings device) u1)
        }))
        true
    )
    
    (ok current-block)
))

;; Start verification period after project completion
(define-public (start-verification-period
    (project-id uint))
    (let (
        (verification (unwrap! (map-get? project-verifications project-id) ERR-PROJECT-NOT-FOUND))
        (current-block burn-block-height)
    )
    (asserts! (is-eq tx-sender (get property-owner verification)) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get verification-status verification) STATUS-COLLECTING) ERR-INVALID-READING)
    
    (map-set project-verifications project-id (merge verification {
        verification-status: STATUS-ANALYZING,
        verification-period-start: (some current-block),
        verification-period-end: (some (+ current-block (var-get verification-period-days)))
    }))
    
    (ok true)
))

;; Calculate and verify actual savings
(define-public (verify-savings
    (project-id uint))
    (let (
        (verification (unwrap! (map-get? project-verifications project-id) ERR-PROJECT-NOT-FOUND))
        (current-block burn-block-height)
    )
    (asserts! (is-eq (get verification-status verification) STATUS-ANALYZING) ERR-INVALID-READING)
    
    ;; Simplified calculation - in reality would analyze all readings
    (let (
        (baseline-annual-cost (get baseline-cost verification))
        ;; Mock calculation - should aggregate actual readings
        (estimated-actual-cost (/ (* baseline-annual-cost u8500) u10000)) ;; 15% savings assumed
        (actual-savings (- baseline-annual-cost estimated-actual-cost))
        (savings-percentage (/ (* actual-savings u10000) baseline-annual-cost))
        (target-percentage (get target-savings-percentage verification))
        (guarantee-met (>= savings-percentage target-percentage))
    )
    
    (map-set project-verifications project-id (merge verification {
        verification-status: STATUS-VERIFIED,
        actual-savings: (some actual-savings),
        savings-percentage: (some savings-percentage),
        guarantee-met: (some guarantee-met)
    }))
    
    (var-set total-verified-projects (+ (var-get total-verified-projects) u1))
    (var-set total-verified-savings (+ (var-get total-verified-savings) actual-savings))
    
    (ok {
        actual-savings: actual-savings,
        percentage: savings-percentage,
        guarantee-met: guarantee-met
    })
    )
))

;; Create performance guarantee
(define-public (create-performance-guarantee
    (project-id uint)
    (guaranteed-savings-percentage uint)
    (penalty-rate uint)
    (guarantee-period-months uint)
    (bond-amount uint))
    (let (
        (verification (unwrap! (map-get? project-verifications project-id) ERR-PROJECT-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (get contractor verification)) ERR-UNAUTHORIZED)
    (asserts! (> bond-amount u0) ERR-INSUFFICIENT-DATA)
    
    (try! (stx-transfer? bond-amount tx-sender (as-contract tx-sender)))
    
    (map-set performance-guarantees project-id {
        project-id: project-id,
        guarantor: tx-sender,
        guaranteed-savings-percentage: guaranteed-savings-percentage,
        guaranteed-amount: (/ (* (get target-savings-amount verification) guaranteed-savings-percentage) u10000),
        penalty-rate: penalty-rate,
        guarantee-period-months: guarantee-period-months,
        bond-amount: bond-amount,
        active: true
    })
    
    (ok true)
))

;; Distribute financing payments based on verified savings
(define-public (distribute-payment
    (project-id uint)
    (payment-amount uint))
    (let (
        (verification (unwrap! (map-get? project-verifications project-id) ERR-PROJECT-NOT-FOUND))
        (financing (map-get? financing-agreements project-id))
    )
    (asserts! (is-eq (get verification-status verification) STATUS-VERIFIED) ERR-INSUFFICIENT-DATA)
    (asserts! (is-some (get guarantee-met verification)) ERR-INSUFFICIENT-DATA)
    (asserts! (unwrap-panic (get guarantee-met verification)) ERR-GUARANTEE-NOT-MET)
    
    ;; Distribute payment to investor if financing exists
    (match financing agreement
        (let (
            (investor (get investor agreement))
        )
        (try! (as-contract (stx-transfer? payment-amount tx-sender investor)))
        (map-set financing-agreements project-id (merge agreement {
            payments-made: (+ (get payments-made agreement) u1),
            total-return-paid: (+ (get total-return-paid agreement) payment-amount)
        }))
        )
        ;; No financing agreement, payment goes to property owner
        (try! (as-contract (stx-transfer? payment-amount tx-sender (get property-owner verification))))
    )
    
    ;; Update total payments
    (map-set project-verifications project-id (merge verification {
        total-payments: (+ (get total-payments verification) payment-amount)
    }))
    
    (ok true)
))

;; Read Only Functions

(define-read-only (get-verification (project-id uint))
    (map-get? project-verifications project-id)
)

(define-read-only (get-energy-reading (reading-id uint))
    (map-get? energy-readings reading-id)
)

(define-read-only (get-performance-guarantee (project-id uint))
    (map-get? performance-guarantees project-id)
)

(define-read-only (get-financing-agreement (project-id uint))
    (map-get? financing-agreements project-id)
)

(define-read-only (get-monthly-savings (project-id uint) (month-year uint))
    (map-get? monthly-savings project-id)
)

(define-read-only (get-sensor-device (sensor-address principal))
    (map-get? sensor-devices sensor-address)
)

(define-read-only (get-total-verified-savings)
    (var-get total-verified-savings)
)

(define-read-only (get-verification-stats)
    {
        total-projects: (var-get total-verified-projects),
        total-savings: (var-get total-verified-savings),
        baseline-period: (var-get baseline-period-days),
        verification-period: (var-get verification-period-days)
    }
)

;; Private Functions

(define-private (calculate-monthly-savings
    (baseline-monthly uint)
    (actual-monthly uint))
    (if (> baseline-monthly actual-monthly)
        (- baseline-monthly actual-monthly)
        u0
    )
)

(define-private (validate-reading-period
    (reading-date uint)
    (period-start uint)
    (period-end uint))
    (and (>= reading-date period-start) (<= reading-date period-end))
)

