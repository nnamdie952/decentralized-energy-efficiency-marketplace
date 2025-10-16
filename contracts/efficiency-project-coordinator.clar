;; Title: Efficiency Project Coordinator
;; Description: Coordinate energy efficiency improvement projects, match property owners with contractors, 
;;              manage project timelines, verify installation quality, and track energy savings
;; Written by: Decentralized Energy Efficiency Marketplace

;; Synopsis:
;;   This contract manages the entire lifecycle of energy efficiency projects from initial
;;   property owner requests through contractor matching, project execution, and completion verification.
;;   It provides a decentralized platform for coordinating energy efficiency improvements.

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-PROJECT-NOT-FOUND (err u101))
(define-constant ERR-CONTRACTOR-NOT-FOUND (err u102))
(define-constant ERR-INVALID-STATUS (err u103))
(define-constant ERR-ALREADY-EXISTS (err u104))
(define-constant ERR-INSUFFICIENT-FUNDS (err u105))
(define-constant ERR-PROJECT-COMPLETED (err u106))
(define-constant ERR-INVALID-MILESTONE (err u107))

;; Project Status Constants
(define-constant STATUS-PENDING u0)
(define-constant STATUS-MATCHED u1)
(define-constant STATUS-IN-PROGRESS u2)
(define-constant STATUS-COMPLETED u3)
(define-constant STATUS-DISPUTED u4)
(define-constant STATUS-CANCELLED u5)

;; Variables
(define-data-var project-id-nonce uint u0)
(define-data-var contractor-id-nonce uint u0)
(define-data-var total-projects uint u0)
(define-data-var total-contractors uint u0)
(define-data-var platform-fee-rate uint u250) ;; 2.5% in basis points

;; Maps
(define-map projects uint {
    owner: principal,
    contractor: (optional principal),
    property-address: (string-ascii 256),
    project-type: (string-ascii 64),
    estimated-cost: uint,
    estimated-savings: uint,
    timeline-days: uint,
    status: uint,
    created-at: uint,
    started-at: (optional uint),
    completed-at: (optional uint),
    escrow-amount: uint,
    quality-score: (optional uint),
    description: (string-ascii 500)
})

(define-map contractors principal {
    id: uint,
    name: (string-ascii 128),
    specialties: (list 5 (string-ascii 32)),
    certifications: (list 3 (string-ascii 64)),
    rating: uint, ;; Out of 1000 (10.00 max)
    total-projects: uint,
    active-projects: uint,
    joined-at: uint,
    verified: bool,
    bond-amount: uint
})

(define-map project-milestones uint (list 10 {
    description: (string-ascii 256),
    target-date: uint,
    completed: bool,
    verified: bool,
    payment-percentage: uint
}))

(define-map project-disputes uint {
    raised-by: principal,
    reason: (string-ascii 256),
    created-at: uint,
    resolved: bool,
    resolution: (optional (string-ascii 256))
})

(define-map contractor-bids uint (list 5 {
    contractor: principal,
    bid-amount: uint,
    timeline: uint,
    proposal: (string-ascii 256),
    submitted-at: uint
}))

;; Errors (additional)
(define-constant ERR-MILESTONE-NOT-FOUND (err u108))
(define-constant ERR-BID-PERIOD-CLOSED (err u109))
(define-constant ERR-INVALID-BID (err u110))

;; Public Functions

;; Register as a contractor
(define-public (register-contractor 
    (name (string-ascii 128))
    (specialties (list 5 (string-ascii 32)))
    (certifications (list 3 (string-ascii 64)))
    (bond-amount uint))
    (let (
        (contractor-id (+ (var-get contractor-id-nonce) u1))
        (current-block burn-block-height)
    )
    (asserts! (is-none (map-get? contractors tx-sender)) ERR-ALREADY-EXISTS)
    (asserts! (> bond-amount u0) ERR-INSUFFICIENT-FUNDS)
    
    (try! (stx-transfer? bond-amount tx-sender (as-contract tx-sender)))
    
    (map-set contractors tx-sender {
        id: contractor-id,
        name: name,
        specialties: specialties,
        certifications: certifications,
        rating: u750, ;; Start with 7.5/10 rating
        total-projects: u0,
        active-projects: u0,
        joined-at: current-block,
        verified: false,
        bond-amount: bond-amount
    })
    
    (var-set contractor-id-nonce contractor-id)
    (var-set total-contractors (+ (var-get total-contractors) u1))
    (ok contractor-id)
))

;; Create a new efficiency project
(define-public (create-project
    (property-address (string-ascii 256))
    (project-type (string-ascii 64))
    (estimated-cost uint)
    (estimated-savings uint)
    (timeline-days uint)
    (description (string-ascii 500))
    (escrow-amount uint))
    (let (
        (project-id (+ (var-get project-id-nonce) u1))
        (current-block burn-block-height)
    )
    (asserts! (> escrow-amount u0) ERR-INSUFFICIENT-FUNDS)
    (asserts! (>= escrow-amount (/ (* estimated-cost u20) u100)) ERR-INSUFFICIENT-FUNDS) ;; Min 20% escrow
    
    (try! (stx-transfer? escrow-amount tx-sender (as-contract tx-sender)))
    
    (map-set projects project-id {
        owner: tx-sender,
        contractor: none,
        property-address: property-address,
        project-type: project-type,
        estimated-cost: estimated-cost,
        estimated-savings: estimated-savings,
        timeline-days: timeline-days,
        status: STATUS-PENDING,
        created-at: current-block,
        started-at: none,
        completed-at: none,
        escrow-amount: escrow-amount,
        quality-score: none,
        description: description
    })
    
    (var-set project-id-nonce project-id)
    (var-set total-projects (+ (var-get total-projects) u1))
    (ok project-id)
))

;; Submit a bid for a project
(define-public (submit-bid
    (project-id uint)
    (bid-amount uint)
    (timeline uint)
    (proposal (string-ascii 256)))
    (let (
        (project (unwrap! (map-get? projects project-id) ERR-PROJECT-NOT-FOUND))
        (contractor (unwrap! (map-get? contractors tx-sender) ERR-CONTRACTOR-NOT-FOUND))
        (current-block burn-block-height)
        (existing-bids (default-to (list) (map-get? contractor-bids project-id)))
    )
    (asserts! (is-eq (get status project) STATUS-PENDING) ERR-INVALID-STATUS)
    (asserts! (get verified contractor) ERR-UNAUTHORIZED)
    (asserts! (> bid-amount u0) ERR-INVALID-BID)
    
    (let (
        (new-bid {
            contractor: tx-sender,
            bid-amount: bid-amount,
            timeline: timeline,
            proposal: proposal,
            submitted-at: current-block
        })
        (updated-bids (unwrap! (as-max-len? (append existing-bids new-bid) u5) ERR-INVALID-BID))
    )
    (map-set contractor-bids project-id updated-bids)
    (ok true)
    )
))

;; Accept a bid and start project
(define-public (accept-bid
    (project-id uint)
    (contractor-principal principal))
    (let (
        (project (unwrap! (map-get? projects project-id) ERR-PROJECT-NOT-FOUND))
        (contractor (unwrap! (map-get? contractors contractor-principal) ERR-CONTRACTOR-NOT-FOUND))
        (current-block burn-block-height)
    )
    (asserts! (is-eq tx-sender (get owner project)) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status project) STATUS-PENDING) ERR-INVALID-STATUS)
    
    ;; Update project status
    (map-set projects project-id (merge project {
        contractor: (some contractor-principal),
        status: STATUS-IN-PROGRESS,
        started-at: (some current-block)
    }))
    
    ;; Update contractor active projects
    (map-set contractors contractor-principal (merge contractor {
        active-projects: (+ (get active-projects contractor) u1)
    }))
    
    (ok true)
))

;; Mark project milestone as completed
(define-public (complete-milestone
    (project-id uint)
    (milestone-index uint))
    (let (
        (project (unwrap! (map-get? projects project-id) ERR-PROJECT-NOT-FOUND))
        (contractor-principal (unwrap! (get contractor project) ERR-CONTRACTOR-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender contractor-principal) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status project) STATUS-IN-PROGRESS) ERR-INVALID-STATUS)
    
    ;; Implementation would update milestone status
    ;; For brevity, simplified implementation
    (ok true)
))

;; Verify project completion and quality
(define-public (verify-completion
    (project-id uint)
    (quality-score uint))
    (let (
        (project (unwrap! (map-get? projects project-id) ERR-PROJECT-NOT-FOUND))
        (contractor-principal (unwrap! (get contractor project) ERR-CONTRACTOR-NOT-FOUND))
        (contractor (unwrap! (map-get? contractors contractor-principal) ERR-CONTRACTOR-NOT-FOUND))
        (current-block burn-block-height)
    )
    (asserts! (is-eq tx-sender (get owner project)) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status project) STATUS-IN-PROGRESS) ERR-INVALID-STATUS)
    (asserts! (<= quality-score u1000) ERR-INVALID-MILESTONE) ;; Max score 10.00
    
    ;; Update project status
    (map-set projects project-id (merge project {
        status: STATUS-COMPLETED,
        completed-at: (some current-block),
        quality-score: (some quality-score)
    }))
    
    ;; Release escrow payment to contractor (minus platform fee)
    (let (
        (platform-fee (/ (* (get escrow-amount project) (var-get platform-fee-rate)) u10000))
        (contractor-payment (- (get escrow-amount project) platform-fee))
    )
    (try! (as-contract (stx-transfer? contractor-payment tx-sender contractor-principal)))
    
    ;; Update contractor stats
    (let (
        (new-rating (/ (+ (* (get rating contractor) (get total-projects contractor)) quality-score) 
                      (+ (get total-projects contractor) u1)))
    )
    (map-set contractors contractor-principal (merge contractor {
        rating: new-rating,
        total-projects: (+ (get total-projects contractor) u1),
        active-projects: (- (get active-projects contractor) u1)
    }))
    )
    )
    
    (ok true)
))

;; Raise a dispute
(define-public (raise-dispute
    (project-id uint)
    (reason (string-ascii 256)))
    (let (
        (project (unwrap! (map-get? projects project-id) ERR-PROJECT-NOT-FOUND))
        (current-block burn-block-height)
    )
    (asserts! (or (is-eq tx-sender (get owner project)) 
                  (is-eq (some tx-sender) (get contractor project))) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status project) STATUS-IN-PROGRESS) ERR-INVALID-STATUS)
    
    (map-set projects project-id (merge project { status: STATUS-DISPUTED }))
    
    (map-set project-disputes project-id {
        raised-by: tx-sender,
        reason: reason,
        created-at: current-block,
        resolved: false,
        resolution: none
    })
    
    (ok true)
))

;; Read Only Functions

(define-read-only (get-project (project-id uint))
    (map-get? projects project-id)
)

(define-read-only (get-contractor (contractor-principal principal))
    (map-get? contractors contractor-principal)
)

(define-read-only (get-project-bids (project-id uint))
    (map-get? contractor-bids project-id)
)

(define-read-only (get-total-projects)
    (var-get total-projects)
)

(define-read-only (get-total-contractors)
    (var-get total-contractors)
)

(define-read-only (get-platform-fee-rate)
    (var-get platform-fee-rate)
)

;; Private Functions

(define-private (calculate-contractor-rating 
    (current-rating uint)
    (contractor-projects uint)
    (new-quality-score uint))
    (if (is-eq contractor-projects u0)
        new-quality-score
        (/ (+ (* current-rating contractor-projects) new-quality-score) (+ contractor-projects u1))
    )
)

