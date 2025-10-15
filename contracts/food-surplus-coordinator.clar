;; Food Surplus Coordinator Smart Contract
;; Coordinate surplus food redistribution from restaurants and stores, manage pickup logistics,
;; verify food safety standards, track donation amounts, and optimize distribution efficiency

;; ===================================
;; CONSTANTS AND ERROR CODES
;; ===================================

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u3000))
(define-constant ERR-INVALID-AMOUNT (err u3001))
(define-constant ERR-ALREADY-EXISTS (err u3002))
(define-constant ERR-NOT-FOUND (err u3003))
(define-constant ERR-EXPIRED-FOOD (err u3004))
(define-constant ERR-UNSAFE-FOOD (err u3005))
(define-constant ERR-INVALID-LOCATION (err u3006))
(define-constant ERR-PICKUP-CONFLICT (err u3007))
(define-constant ERR-INSUFFICIENT-CAPACITY (err u3008))
(define-constant ERR-INVALID-TEMPERATURE (err u3009))

;; Food safety status constants
(define-constant FOOD-STATUS-SAFE u1)
(define-constant FOOD-STATUS-CAUTION u2)
(define-constant FOOD-STATUS-UNSAFE u3)
(define-constant FOOD-STATUS-EXPIRED u4)

;; Provider type constants
(define-constant PROVIDER-RESTAURANT u1)
(define-constant PROVIDER-GROCERY u2)
(define-constant PROVIDER-INSTITUTIONAL u3)
(define-constant PROVIDER-INDIVIDUAL u4)

;; ===================================
;; DATA VARIABLES
;; ===================================

(define-data-var next-surplus-id uint u1)
(define-data-var next-pickup-id uint u1)
(define-data-var next-provider-id uint u1)
(define-data-var total-food-rescued uint u0)
(define-data-var total-providers uint u0)
(define-data-var platform-fee-percentage uint u250) ;; 2.5%

;; ===================================
;; DATA MAPS
;; ===================================

;; Food Provider Registry
(define-map food-providers uint {
    provider-id: uint,
    owner: principal,
    provider-type: uint,
    business-name: (string-ascii 100),
    location-address: (string-ascii 200),
    contact-info: (string-ascii 100),
    safety-certification: (string-ascii 50),
    registration-date: uint,
    total-donations: uint,
    total-weight-donated: uint,
    safety-rating: uint,
    is-verified: bool,
    is-active: bool,
    last-donation: (optional uint)
})

;; Surplus Food Listings
(define-map food-surplus uint {
    surplus-id: uint,
    provider-id: uint,
    food-type: (string-ascii 50),
    food-category: (string-ascii 30), ;; "prepared", "packaged", "fresh-produce", "dairy", "meat"
    quantity: uint, ;; in pounds or units
    unit-type: (string-ascii 20), ;; "pounds", "servings", "items"
    expiration-date: uint,
    preparation-date: (optional uint),
    current-temperature: uint, ;; in Fahrenheit
    required-temperature-range: { min: uint, max: uint },
    safety-status: uint,
    pickup-location: (string-ascii 200),
    pickup-instructions: (string-ascii 300),
    available-from: uint,
    available-until: uint,
    estimated-value: uint,
    nutritional-info: (optional (string-ascii 500)),
    allergen-warnings: (list 10 (string-ascii 30)),
    packaging-type: (string-ascii 50),
    created-at: uint,
    status: (string-ascii 20) ;; "available", "reserved", "picked-up", "expired", "cancelled"
})

;; Pickup Coordination
(define-map pickup-requests uint {
    pickup-id: uint,
    surplus-id: uint,
    requester: principal,
    volunteer-organization: (string-ascii 100),
    pickup-date: uint,
    pickup-time-window: { start: uint, end: uint },
    transportation-type: (string-ascii 30),
    estimated-capacity: uint,
    special-requirements: (string-ascii 200),
    contact-info: (string-ascii 100),
    pickup-status: (string-ascii 20), ;; "requested", "approved", "in-transit", "completed", "cancelled"
    confirmation-code: (string-ascii 20),
    actual-pickup-time: (optional uint),
    actual-quantity: (optional uint),
    temperature-log: (list 5 uint),
    quality-assessment: (optional (string-ascii 200))
})

;; Food Safety Monitoring
(define-map safety-inspections { surplus-id: uint, inspector: principal } {
    inspection-date: uint,
    temperature-reading: uint,
    visual-assessment: (string-ascii 200),
    safety-score: uint,
    certifications-verified: bool,
    recommendations: (string-ascii 300),
    approved-for-distribution: bool,
    inspector-credentials: (string-ascii 100)
})

;; Logistics Optimization
(define-map delivery-routes uint {
    route-id: uint,
    pickup-ids: (list 20 uint),
    coordinator: principal,
    planned-route: (string-ascii 500),
    estimated-duration: uint,
    estimated-fuel-cost: uint,
    vehicle-type: (string-ascii 30),
    max-capacity: uint,
    temperature-controlled: bool,
    route-status: (string-ascii 20),
    actual-duration: (optional uint),
    fuel-efficiency: (optional uint)
})

;; Distribution Analytics
(define-map waste-reduction-stats { provider-id: uint, period: uint } {
    total-surplus-offered: uint,
    total-surplus-rescued: uint,
    total-weight-rescued: uint,
    rescue-rate: uint,
    average-safety-score: uint,
    carbon-footprint-reduced: uint,
    cost-savings: uint,
    meals-equivalent: uint
})

;; Quality Verification System
(define-map food-quality-reports { surplus-id: uint } {
    initial-quality-score: uint,
    pickup-quality-score: (optional uint),
    delivery-quality-score: (optional uint),
    temperature-maintained: bool,
    packaging-integrity: bool,
    contamination-risk: uint,
    shelf-life-remaining: uint,
    recipient-feedback: (optional (string-ascii 200))
})

;; Volunteer Coordination
(define-map volunteer-drivers principal {
    driver-name: (string-ascii 100),
    vehicle-info: (string-ascii 100),
    capacity: uint,
    temperature-controlled: bool,
    availability-schedule: (string-ascii 200),
    certification-level: (string-ascii 30),
    safety-rating: uint,
    completed-pickups: uint,
    total-food-rescued: uint,
    last-pickup: (optional uint),
    is-verified: bool
})

;; ===================================
;; AUTHORIZATION FUNCTIONS
;; ===================================

(define-private (is-contract-owner (user principal))
    (is-eq user CONTRACT-OWNER))

(define-private (is-provider-owner (user principal) (provider-id uint))
    (match (map-get? food-providers provider-id)
        provider (is-eq user (get owner provider))
        false))

(define-private (is-verified-provider (provider-id uint))
    (match (map-get? food-providers provider-id)
        provider (get is-verified provider)
        false))

(define-private (is-verified-volunteer (user principal))
    (match (map-get? volunteer-drivers user)
        volunteer (get is-verified volunteer)
        false))

;; ===================================
;; PROVIDER MANAGEMENT FUNCTIONS
;; ===================================

(define-public (register-food-provider
    (provider-type uint)
    (business-name (string-ascii 100))
    (location-address (string-ascii 200))
    (contact-info (string-ascii 100))
    (safety-certification (string-ascii 50)))
    (let ((provider-id (var-get next-provider-id)))
        (asserts! (<= provider-type PROVIDER-INDIVIDUAL) ERR-INVALID-AMOUNT)
        (asserts! (>= provider-type PROVIDER-RESTAURANT) ERR-INVALID-AMOUNT)
        
        ;; Register provider
        (map-set food-providers provider-id {
            provider-id: provider-id,
            owner: tx-sender,
            provider-type: provider-type,
            business-name: business-name,
            location-address: location-address,
            contact-info: contact-info,
            safety-certification: safety-certification,
            registration-date: stacks-block-height,
            total-donations: u0,
            total-weight-donated: u0,
            safety-rating: u100,
            is-verified: false,
            is-active: true,
            last-donation: none
        })
        
        (var-set next-provider-id (+ provider-id u1))
        (var-set total-providers (+ (var-get total-providers) u1))
        (ok provider-id)))

(define-public (verify-provider (provider-id uint))
    (let ((provider (unwrap! (map-get? food-providers provider-id) ERR-NOT-FOUND)))
        (asserts! (is-contract-owner tx-sender) ERR-NOT-AUTHORIZED)
        
        (map-set food-providers provider-id
            (merge provider { is-verified: true }))
        (ok true)))

;; ===================================
;; SURPLUS FOOD MANAGEMENT
;; ===================================

(define-public (list-surplus-food
    (provider-id uint)
    (food-type (string-ascii 50))
    (food-category (string-ascii 30))
    (quantity uint)
    (unit-type (string-ascii 20))
    (expiration-date uint)
    (current-temperature uint)
    (temp-range { min: uint, max: uint })
    (pickup-location (string-ascii 200))
    (pickup-instructions (string-ascii 300))
    (available-hours uint)
    (estimated-value uint)
    (allergen-warnings (list 10 (string-ascii 30)))
    (packaging-type (string-ascii 50)))
    (let (
        (surplus-id (var-get next-surplus-id))
        (available-until (+ stacks-block-height available-hours))
        (safety-status (assess-food-safety current-temperature expiration-date))
    )
        (asserts! (is-provider-owner tx-sender provider-id) ERR-NOT-AUTHORIZED)
        (asserts! (is-verified-provider provider-id) ERR-NOT-AUTHORIZED)
        (asserts! (> quantity u0) ERR-INVALID-AMOUNT)
        (asserts! (> expiration-date stacks-block-height) ERR-EXPIRED-FOOD)
        (asserts! (>= safety-status FOOD-STATUS-SAFE) ERR-UNSAFE-FOOD)
        
        ;; Create surplus listing
        (map-set food-surplus surplus-id {
            surplus-id: surplus-id,
            provider-id: provider-id,
            food-type: food-type,
            food-category: food-category,
            quantity: quantity,
            unit-type: unit-type,
            expiration-date: expiration-date,
            preparation-date: (some stacks-block-height),
            current-temperature: current-temperature,
            required-temperature-range: temp-range,
            safety-status: safety-status,
            pickup-location: pickup-location,
            pickup-instructions: pickup-instructions,
            available-from: stacks-block-height,
            available-until: available-until,
            estimated-value: estimated-value,
            nutritional-info: none,
            allergen-warnings: allergen-warnings,
            packaging-type: packaging-type,
            created-at: stacks-block-height,
            status: "available"
        })
        
        ;; Initialize quality report
        (map-set food-quality-reports { surplus-id: surplus-id } {
            initial-quality-score: (if (< safety-status u100) safety-status u100),
            pickup-quality-score: none,
            delivery-quality-score: none,
            temperature-maintained: true,
            packaging-integrity: true,
            contamination-risk: u0,
            shelf-life-remaining: (- expiration-date stacks-block-height),
            recipient-feedback: none
        })
        
        (var-set next-surplus-id (+ surplus-id u1))
        (ok surplus-id)))

(define-public (update-surplus-status (surplus-id uint) (new-status (string-ascii 20)))
    (let ((surplus (unwrap! (map-get? food-surplus surplus-id) ERR-NOT-FOUND)))
        (asserts! (is-provider-owner tx-sender (get provider-id surplus)) ERR-NOT-AUTHORIZED)
        
        (map-set food-surplus surplus-id
            (merge surplus { status: new-status }))
        (ok true)))

;; ===================================
;; PICKUP COORDINATION FUNCTIONS
;; ===================================

(define-public (request-pickup
    (surplus-id uint)
    (volunteer-organization (string-ascii 100))
    (pickup-date uint)
    (pickup-time-window { start: uint, end: uint })
    (transportation-type (string-ascii 30))
    (estimated-capacity uint)
    (special-requirements (string-ascii 200))
    (contact-info (string-ascii 100)))
    (let (
        (pickup-id (var-get next-pickup-id))
        (surplus (unwrap! (map-get? food-surplus surplus-id) ERR-NOT-FOUND))
        (confirmation-code "confirmed") ;; Simplified confirmation
    )
        (asserts! (is-verified-volunteer tx-sender) ERR-NOT-AUTHORIZED)
        (asserts! (is-eq (get status surplus) "available") ERR-NOT-FOUND)
        (asserts! (>= estimated-capacity (get quantity surplus)) ERR-INSUFFICIENT-CAPACITY)
        (asserts! (<= pickup-date (get available-until surplus)) ERR-EXPIRED-FOOD)
        
        ;; Create pickup request
        (map-set pickup-requests pickup-id {
            pickup-id: pickup-id,
            surplus-id: surplus-id,
            requester: tx-sender,
            volunteer-organization: volunteer-organization,
            pickup-date: pickup-date,
            pickup-time-window: pickup-time-window,
            transportation-type: transportation-type,
            estimated-capacity: estimated-capacity,
            special-requirements: special-requirements,
            contact-info: contact-info,
            pickup-status: "requested",
            confirmation-code: confirmation-code,
            actual-pickup-time: none,
            actual-quantity: none,
            temperature-log: (list),
            quality-assessment: none
        })
        
        ;; Reserve the surplus food
        (map-set food-surplus surplus-id
            (merge surplus { status: "reserved" }))
        
        (var-set next-pickup-id (+ pickup-id u1))
        (ok pickup-id)))

(define-public (approve-pickup (pickup-id uint))
    (let ((pickup (unwrap! (map-get? pickup-requests pickup-id) ERR-NOT-FOUND))
          (surplus (unwrap! (map-get? food-surplus (get surplus-id pickup)) ERR-NOT-FOUND)))
        (asserts! (is-provider-owner tx-sender (get provider-id surplus)) ERR-NOT-AUTHORIZED)
        
        (map-set pickup-requests pickup-id
            (merge pickup { pickup-status: "approved" }))
        (ok true)))

(define-public (complete-pickup
    (pickup-id uint)
    (actual-quantity uint)
    (temperature-log (list 5 uint))
    (quality-assessment (string-ascii 200)))
    (let ((pickup (unwrap! (map-get? pickup-requests pickup-id) ERR-NOT-FOUND))
          (surplus (unwrap! (map-get? food-surplus (get surplus-id pickup)) ERR-NOT-FOUND)))
        (asserts! (is-eq tx-sender (get requester pickup)) ERR-NOT-AUTHORIZED)
        (asserts! (is-eq (get pickup-status pickup) "approved") ERR-NOT-AUTHORIZED)
        
        ;; Update pickup record
        (map-set pickup-requests pickup-id
            (merge pickup {
                pickup-status: "completed",
                actual-pickup-time: (some stacks-block-height),
                actual-quantity: (some actual-quantity),
                temperature-log: temperature-log,
                quality-assessment: (some quality-assessment)
            }))
        
        ;; Update surplus status
        (map-set food-surplus (get surplus-id pickup)
            (merge surplus { status: "picked-up" }))
        
        ;; Update provider stats
        (try! (update-provider-stats (get provider-id surplus) actual-quantity))
        
        ;; Update volunteer stats
        (try! (update-volunteer-stats tx-sender actual-quantity))
        
        ;; Update total food rescued
        (var-set total-food-rescued (+ (var-get total-food-rescued) actual-quantity))
        
        (ok true)))

;; ===================================
;; VOLUNTEER MANAGEMENT
;; ===================================

(define-public (register-volunteer-driver
    (driver-name (string-ascii 100))
    (vehicle-info (string-ascii 100))
    (capacity uint)
    (temperature-controlled bool)
    (availability-schedule (string-ascii 200))
    (certification-level (string-ascii 30)))
    (begin
        (asserts! (> capacity u0) ERR-INVALID-AMOUNT)
        (asserts! (is-none (map-get? volunteer-drivers tx-sender)) ERR-ALREADY-EXISTS)
        
        (map-set volunteer-drivers tx-sender {
            driver-name: driver-name,
            vehicle-info: vehicle-info,
            capacity: capacity,
            temperature-controlled: temperature-controlled,
            availability-schedule: availability-schedule,
            certification-level: certification-level,
            safety-rating: u100,
            completed-pickups: u0,
            total-food-rescued: u0,
            last-pickup: none,
            is-verified: false
        })
        (ok true)))

(define-public (verify-volunteer (volunteer principal))
    (let ((volunteer-data (unwrap! (map-get? volunteer-drivers volunteer) ERR-NOT-FOUND)))
        (asserts! (is-contract-owner tx-sender) ERR-NOT-AUTHORIZED)
        
        (map-set volunteer-drivers volunteer
            (merge volunteer-data { is-verified: true }))
        (ok true)))

;; ===================================
;; SAFETY AND QUALITY FUNCTIONS
;; ===================================

(define-public (conduct-safety-inspection
    (surplus-id uint)
    (temperature-reading uint)
    (visual-assessment (string-ascii 200))
    (safety-score uint)
    (recommendations (string-ascii 300)))
    (let ((surplus (unwrap! (map-get? food-surplus surplus-id) ERR-NOT-FOUND)))
        (asserts! (or (is-contract-owner tx-sender)
                      (is-verified-volunteer tx-sender)) ERR-NOT-AUTHORIZED)
        (asserts! (<= safety-score u100) ERR-INVALID-AMOUNT)
        
        (map-set safety-inspections { surplus-id: surplus-id, inspector: tx-sender } {
            inspection-date: stacks-block-height,
            temperature-reading: temperature-reading,
            visual-assessment: visual-assessment,
            safety-score: safety-score,
            certifications-verified: (> safety-score u80),
            recommendations: recommendations,
            approved-for-distribution: (> safety-score u70),
            inspector-credentials: "verified"
        })
        
        ;; Update surplus safety status based on inspection
        (let ((new-safety-status (if (> safety-score u80) FOOD-STATUS-SAFE 
                                    (if (> safety-score u60) FOOD-STATUS-CAUTION FOOD-STATUS-UNSAFE))))
            (map-set food-surplus surplus-id
                (merge surplus { safety-status: new-safety-status })))
        
        (ok true)))

;; ===================================
;; ANALYTICS AND REPORTING
;; ===================================

(define-public (generate-waste-reduction-report
    (provider-id uint)
    (period uint))
    (let ((provider (unwrap! (map-get? food-providers provider-id) ERR-NOT-FOUND)))
        (asserts! (or (is-provider-owner tx-sender provider-id)
                      (is-contract-owner tx-sender)) ERR-NOT-AUTHORIZED)
        
        ;; This would typically aggregate data from multiple sources
        ;; Simplified implementation for demonstration
        (map-set waste-reduction-stats { provider-id: provider-id, period: period } {
            total-surplus-offered: (get total-donations provider),
            total-surplus-rescued: (get total-donations provider),
            total-weight-rescued: (get total-weight-donated provider),
            rescue-rate: u95, ;; Simplified calculation
            average-safety-score: (get safety-rating provider),
            carbon-footprint-reduced: (* (get total-weight-donated provider) u2), ;; Simplified
            cost-savings: (* (get total-weight-donated provider) u5), ;; Simplified
            meals-equivalent: (* (get total-weight-donated provider) u3) ;; Simplified
        })
        
        (ok true)))

;; ===================================
;; HELPER FUNCTIONS
;; ===================================

(define-private (assess-food-safety (temperature uint) (expiration uint))
    (let (
        (time-until-expiry (- expiration stacks-block-height))
        (temp-safe (and (>= temperature u32) (<= temperature u40))) ;; 32-40 F range
    )
        (if (and temp-safe (> time-until-expiry u144)) ;; More than 1 day
            FOOD-STATUS-SAFE
            (if (and temp-safe (> time-until-expiry u0))
                FOOD-STATUS-CAUTION
                (if (> time-until-expiry u0)
                    FOOD-STATUS-UNSAFE
                    FOOD-STATUS-EXPIRED)))))

(define-private (update-provider-stats (provider-id uint) (quantity uint))
    (let ((provider (unwrap! (map-get? food-providers provider-id) ERR-NOT-FOUND)))
        (map-set food-providers provider-id
            (merge provider {
                total-donations: (+ (get total-donations provider) u1),
                total-weight-donated: (+ (get total-weight-donated provider) quantity),
                last-donation: (some stacks-block-height)
            }))
        (ok true)))

(define-private (update-volunteer-stats (volunteer principal) (quantity uint))
    (let ((volunteer-data (unwrap! (map-get? volunteer-drivers volunteer) ERR-NOT-FOUND)))
        (map-set volunteer-drivers volunteer
            (merge volunteer-data {
                completed-pickups: (+ (get completed-pickups volunteer-data) u1),
                total-food-rescued: (+ (get total-food-rescued volunteer-data) quantity),
                last-pickup: (some stacks-block-height)
            }))
        (ok true)))

;; ===================================
;; READ-ONLY FUNCTIONS
;; ===================================

(define-read-only (get-food-provider (provider-id uint))
    (map-get? food-providers provider-id))

(define-read-only (get-food-surplus (surplus-id uint))
    (map-get? food-surplus surplus-id))

(define-read-only (get-pickup-request (pickup-id uint))
    (map-get? pickup-requests pickup-id))

(define-read-only (get-volunteer-driver (volunteer principal))
    (map-get? volunteer-drivers volunteer))

(define-read-only (get-safety-inspection (surplus-id uint) (inspector principal))
    (map-get? safety-inspections { surplus-id: surplus-id, inspector: inspector }))

(define-read-only (get-waste-reduction-stats (provider-id uint) (period uint))
    (map-get? waste-reduction-stats { provider-id: provider-id, period: period }))

(define-read-only (get-total-food-rescued)
    (var-get total-food-rescued))

(define-read-only (get-total-providers)
    (var-get total-providers))

;; ===================================
;; ADMINISTRATIVE FUNCTIONS
;; ===================================

(define-public (update-platform-fee (new-fee-percentage uint))
    (begin
        (asserts! (is-contract-owner tx-sender) ERR-NOT-AUTHORIZED)
        (asserts! (<= new-fee-percentage u1000) ERR-INVALID-AMOUNT) ;; Max 10%
        (var-set platform-fee-percentage new-fee-percentage)
        (ok true)))
