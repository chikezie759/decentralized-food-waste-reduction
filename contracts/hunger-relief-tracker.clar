;; Hunger Relief Tracker Smart Contract
;; Track hunger relief impact and food distribution, match donations with community needs,
;; calculate nutritional value provided, manage volunteer coordination, and measure waste reduction

;; ===================================
;; CONSTANTS AND ERROR CODES
;; ===================================

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u4000))
(define-constant ERR-INVALID-AMOUNT (err u4001))
(define-constant ERR-ALREADY-EXISTS (err u4002))
(define-constant ERR-NOT-FOUND (err u4003))
(define-constant ERR-INSUFFICIENT-CAPACITY (err u4004))
(define-constant ERR-INVALID-NUTRITION (err u4005))
(define-constant ERR-DISTRIBUTION-COMPLETE (err u4006))
(define-constant ERR-INVALID-STATUS (err u4007))
(define-constant ERR-CAPACITY-EXCEEDED (err u4008))

;; Organization type constants
(define-constant ORG-TYPE-FOOD-BANK u1)
(define-constant ORG-TYPE-SHELTER u2)
(define-constant ORG-TYPE-COMMUNITY-KITCHEN u3)
(define-constant ORG-TYPE-SCHOOL u4)
(define-constant ORG-TYPE-SENIOR-CENTER u5)

;; Nutritional category constants
(define-constant NUTRITION-PROTEIN u1)
(define-constant NUTRITION-GRAINS u2)
(define-constant NUTRITION-VEGETABLES u3)
(define-constant NUTRITION-FRUITS u4)
(define-constant NUTRITION-DAIRY u5)

;; ===================================
;; DATA VARIABLES
;; ===================================

(define-data-var next-distribution-id uint u1)
(define-data-var next-organization-id uint u1)
(define-data-var next-volunteer-id uint u1)
(define-data-var total-meals-provided uint u0)
(define-data-var total-people-served uint u0)
(define-data-var total-organizations uint u0)
(define-data-var total-volunteers uint u0)

;; ===================================
;; DATA MAPS
;; ===================================

;; Relief Organizations Registry
(define-map relief-organizations uint {
    organization-id: uint,
    manager: principal,
    organization-type: uint,
    organization-name: (string-ascii 100),
    location: (string-ascii 200),
    contact-info: (string-ascii 100),
    capacity: uint,
    current-occupancy: uint,
    dietary-restrictions: (list 10 (string-ascii 30)),
    priority-populations: (list 5 (string-ascii 50)),
    operating-hours: (string-ascii 100),
    certification-level: (string-ascii 30),
    registration-date: uint,
    is-verified: bool,
    is-active: bool,
    total-food-received: uint,
    total-people-served: uint,
    last-distribution: (optional uint)
})

;; Food Distribution Records
(define-map food-distributions uint {
    distribution-id: uint,
    organization-id: uint,
    food-source-id: uint, ;; References surplus food from coordinator contract
    food-type: (string-ascii 50),
    quantity-received: uint,
    quantity-distributed: uint,
    meals-equivalent: uint,
    people-served: uint,
    distribution-date: uint,
    nutritional-categories: (list 5 uint),
    dietary-accommodations: (list 10 (string-ascii 30)),
    volunteer-hours: uint,
    distribution-method: (string-ascii 50), ;; "direct", "prepared-meals", "food-boxes"
    quality-rating: uint,
    beneficiary-feedback: (optional (string-ascii 300)),
    distribution-status: (string-ascii 20) ;; "planned", "in-progress", "completed", "cancelled"
})

;; Community Needs Assessment
(define-map community-needs { organization-id: uint, period: uint } {
    population-served: uint,
    avg-daily-capacity: uint,
    nutritional-gaps: (list 5 uint),
    dietary-requirements: (list 10 (string-ascii 30)),
    priority-food-types: (list 10 (string-ascii 50)),
    seasonal-demand-multiplier: uint,
    food-security-level: uint, ;; 1-5 scale
    volunteer-availability: uint,
    storage-capacity: uint,
    transportation-needs: (string-ascii 200)
})

;; Volunteer Coordination
(define-map relief-volunteers principal {
    volunteer-name: (string-ascii 100),
    contact-info: (string-ascii 100),
    availability: (string-ascii 200),
    skills: (list 10 (string-ascii 30)),
    preferred-organizations: (list 5 uint),
    hours-contributed: uint,
    food-handled: uint,
    people-helped: uint,
    reliability-score: uint,
    certifications: (list 5 (string-ascii 30)),
    registration-date: uint,
    is-verified: bool,
    last-activity: (optional uint)
})

;; Impact Measurement
(define-map impact-metrics { organization-id: uint, period: uint } {
    total-meals-provided: uint,
    total-people-served: uint,
    total-food-weight: uint,
    nutritional-value-score: uint,
    waste-reduction-impact: uint,
    carbon-footprint-avoided: uint,
    volunteer-hours-utilized: uint,
    community-satisfaction: uint,
    food-security-improvement: uint,
    cost-savings-generated: uint
})

;; Nutritional Analysis
(define-map nutritional-tracking { distribution-id: uint } {
    calories-per-serving: uint,
    protein-grams: uint,
    carbs-grams: uint,
    fat-grams: uint,
    sodium-mg: uint,
    fiber-grams: uint,
    vitamin-content: (list 5 uint),
    allergen-info: (list 10 (string-ascii 20)),
    dietary-flags: (list 5 (string-ascii 20)), ;; "vegetarian", "vegan", "gluten-free", etc.
    nutritional-completeness: uint
})

;; Beneficiary Feedback System
(define-map beneficiary-feedback { distribution-id: uint, beneficiary: principal } {
    quality-rating: uint,
    quantity-satisfaction: uint,
    nutritional-satisfaction: uint,
    accessibility-rating: uint,
    volunteer-service-rating: uint,
    suggestions: (optional (string-ascii 300)),
    dietary-needs-met: bool,
    would-recommend: bool,
    feedback-date: uint
})

;; Community Health Outcomes
(define-map health-outcomes { organization-id: uint, period: uint } {
    malnutrition-cases-reduced: uint,
    food-insecurity-improvement: uint,
    child-nutrition-score: uint,
    senior-nutrition-score: uint,
    chronic-disease-prevention: uint,
    mental-health-improvement: uint,
    community-cohesion-index: uint,
    educational-performance: uint
})

;; Distribution Logistics
(define-map distribution-logistics uint {
    logistics-id: uint,
    distribution-id: uint,
    coordinator: principal,
    pickup-location: (string-ascii 200),
    delivery-location: (string-ascii 200),
    pickup-time: uint,
    delivery-time: (optional uint),
    volunteers-assigned: (list 10 principal),
    transportation-method: (string-ascii 50),
    special-handling: (string-ascii 200),
    logistics-status: (string-ascii 20),
    cost-estimate: uint,
    actual-cost: (optional uint)
})

;; ===================================
;; AUTHORIZATION FUNCTIONS
;; ===================================

(define-private (is-contract-owner (user principal))
    (is-eq user CONTRACT-OWNER))

(define-private (is-organization-manager (user principal) (organization-id uint))
    (match (map-get? relief-organizations organization-id)
        org (is-eq user (get manager org))
        false))

(define-private (is-verified-organization (organization-id uint))
    (match (map-get? relief-organizations organization-id)
        org (get is-verified org)
        false))

(define-private (is-verified-volunteer (user principal))
    (match (map-get? relief-volunteers user)
        volunteer (get is-verified volunteer)
        false))

;; ===================================
;; ORGANIZATION MANAGEMENT
;; ===================================

(define-public (register-relief-organization
    (organization-type uint)
    (organization-name (string-ascii 100))
    (location (string-ascii 200))
    (contact-info (string-ascii 100))
    (capacity uint)
    (dietary-restrictions (list 10 (string-ascii 30)))
    (priority-populations (list 5 (string-ascii 50)))
    (operating-hours (string-ascii 100)))
    (let ((organization-id (var-get next-organization-id)))
        (asserts! (<= organization-type ORG-TYPE-SENIOR-CENTER) ERR-INVALID-AMOUNT)
        (asserts! (>= organization-type ORG-TYPE-FOOD-BANK) ERR-INVALID-AMOUNT)
        (asserts! (> capacity u0) ERR-INVALID-AMOUNT)
        
        ;; Register organization
        (map-set relief-organizations organization-id {
            organization-id: organization-id,
            manager: tx-sender,
            organization-type: organization-type,
            organization-name: organization-name,
            location: location,
            contact-info: contact-info,
            capacity: capacity,
            current-occupancy: u0,
            dietary-restrictions: dietary-restrictions,
            priority-populations: priority-populations,
            operating-hours: operating-hours,
            certification-level: "basic",
            registration-date: stacks-block-height,
            is-verified: false,
            is-active: true,
            total-food-received: u0,
            total-people-served: u0,
            last-distribution: none
        })
        
        (var-set next-organization-id (+ organization-id u1))
        (var-set total-organizations (+ (var-get total-organizations) u1))
        (ok organization-id)))

(define-public (verify-organization (organization-id uint))
    (let ((org (unwrap! (map-get? relief-organizations organization-id) ERR-NOT-FOUND)))
        (asserts! (is-contract-owner tx-sender) ERR-NOT-AUTHORIZED)
        
        (map-set relief-organizations organization-id
            (merge org { is-verified: true }))
        (ok true)))

;; ===================================
;; FOOD DISTRIBUTION TRACKING
;; ===================================

(define-public (record-food-distribution
    (organization-id uint)
    (food-source-id uint)
    (food-type (string-ascii 50))
    (quantity-received uint)
    (meals-equivalent uint)
    (people-served uint)
    (nutritional-categories (list 5 uint))
    (dietary-accommodations (list 10 (string-ascii 30)))
    (distribution-method (string-ascii 50))
    (volunteer-hours uint))
    (let ((distribution-id (var-get next-distribution-id)))
        (asserts! (is-organization-manager tx-sender organization-id) ERR-NOT-AUTHORIZED)
        (asserts! (is-verified-organization organization-id) ERR-NOT-AUTHORIZED)
        (asserts! (> quantity-received u0) ERR-INVALID-AMOUNT)
        (asserts! (> meals-equivalent u0) ERR-INVALID-AMOUNT)
        
        ;; Record distribution
        (map-set food-distributions distribution-id {
            distribution-id: distribution-id,
            organization-id: organization-id,
            food-source-id: food-source-id,
            food-type: food-type,
            quantity-received: quantity-received,
            quantity-distributed: u0, ;; Will be updated as distribution progresses
            meals-equivalent: meals-equivalent,
            people-served: people-served,
            distribution-date: stacks-block-height,
            nutritional-categories: nutritional-categories,
            dietary-accommodations: dietary-accommodations,
            volunteer-hours: volunteer-hours,
            distribution-method: distribution-method,
            quality-rating: u0,
            beneficiary-feedback: none,
            distribution-status: "planned"
        })
        
        ;; Update organization stats
        (try! (update-organization-stats organization-id quantity-received people-served))
        
        ;; Update global totals
        (var-set total-meals-provided (+ (var-get total-meals-provided) meals-equivalent))
        (var-set total-people-served (+ (var-get total-people-served) people-served))
        
        (var-set next-distribution-id (+ distribution-id u1))
        (ok distribution-id)))

(define-public (update-distribution-status
    (distribution-id uint)
    (new-status (string-ascii 20))
    (quantity-distributed uint)
    (quality-rating uint))
    (let ((distribution (unwrap! (map-get? food-distributions distribution-id) ERR-NOT-FOUND)))
        (asserts! (is-organization-manager tx-sender (get organization-id distribution)) ERR-NOT-AUTHORIZED)
        (asserts! (<= quality-rating u100) ERR-INVALID-AMOUNT)
        
        (map-set food-distributions distribution-id
            (merge distribution {
                distribution-status: new-status,
                quantity-distributed: quantity-distributed,
                quality-rating: quality-rating
            }))
        (ok true)))

;; ===================================
;; VOLUNTEER COORDINATION
;; ===================================

(define-public (register-volunteer
    (volunteer-name (string-ascii 100))
    (contact-info (string-ascii 100))
    (availability (string-ascii 200))
    (skills (list 10 (string-ascii 30)))
    (preferred-organizations (list 5 uint)))
    (begin
        (asserts! (is-none (map-get? relief-volunteers tx-sender)) ERR-ALREADY-EXISTS)
        
        (map-set relief-volunteers tx-sender {
            volunteer-name: volunteer-name,
            contact-info: contact-info,
            availability: availability,
            skills: skills,
            preferred-organizations: preferred-organizations,
            hours-contributed: u0,
            food-handled: u0,
            people-helped: u0,
            reliability-score: u100,
            certifications: (list),
            registration-date: stacks-block-height,
            is-verified: false,
            last-activity: none
        })
        
        (var-set total-volunteers (+ (var-get total-volunteers) u1))
        (ok true)))

(define-public (verify-volunteer (volunteer principal))
    (let ((volunteer-data (unwrap! (map-get? relief-volunteers volunteer) ERR-NOT-FOUND)))
        (asserts! (is-contract-owner tx-sender) ERR-NOT-AUTHORIZED)
        
        (map-set relief-volunteers volunteer
            (merge volunteer-data { is-verified: true }))
        (ok true)))

(define-public (record-volunteer-activity
    (volunteer principal)
    (hours-worked uint)
    (food-handled uint)
    (people-helped uint))
    (let ((volunteer-data (unwrap! (map-get? relief-volunteers volunteer) ERR-NOT-FOUND)))
        (asserts! (or (is-eq tx-sender volunteer) (is-contract-owner tx-sender)) ERR-NOT-AUTHORIZED)
        
        (map-set relief-volunteers volunteer
            (merge volunteer-data {
                hours-contributed: (+ (get hours-contributed volunteer-data) hours-worked),
                food-handled: (+ (get food-handled volunteer-data) food-handled),
                people-helped: (+ (get people-helped volunteer-data) people-helped),
                last-activity: (some stacks-block-height)
            }))
        (ok true)))

;; ===================================
;; IMPACT MEASUREMENT FUNCTIONS
;; ===================================

(define-public (assess-community-needs
    (organization-id uint)
    (period uint)
    (population-served uint)
    (nutritional-gaps (list 5 uint))
    (dietary-requirements (list 10 (string-ascii 30)))
    (food-security-level uint))
    (begin
        (asserts! (is-organization-manager tx-sender organization-id) ERR-NOT-AUTHORIZED)
        (asserts! (<= food-security-level u5) ERR-INVALID-AMOUNT)
        
        (map-set community-needs { organization-id: organization-id, period: period } {
            population-served: population-served,
            avg-daily-capacity: (/ population-served u30), ;; Simplified daily average
            nutritional-gaps: nutritional-gaps,
            dietary-requirements: dietary-requirements,
            priority-food-types: (list), ;; Would be populated based on gaps
            seasonal-demand-multiplier: u100,
            food-security-level: food-security-level,
            volunteer-availability: u100,
            storage-capacity: u1000, ;; Simplified
            transportation-needs: "standard"
        })
        (ok true)))

(define-public (generate-impact-report
    (organization-id uint)
    (period uint))
    (let ((org (unwrap! (map-get? relief-organizations organization-id) ERR-NOT-FOUND)))
        (asserts! (or (is-organization-manager tx-sender organization-id)
                      (is-contract-owner tx-sender)) ERR-NOT-AUTHORIZED)
        
        ;; Calculate impact metrics (simplified)
        (map-set impact-metrics { organization-id: organization-id, period: period } {
            total-meals-provided: (get total-food-received org),
            total-people-served: (get total-people-served org),
            total-food-weight: (* (get total-food-received org) u2), ;; Simplified
            nutritional-value-score: u85, ;; Would be calculated from nutritional data
            waste-reduction-impact: (* (get total-food-received org) u3),
            carbon-footprint-avoided: (* (get total-food-received org) u1),
            volunteer-hours-utilized: u100, ;; Would aggregate volunteer hours
            community-satisfaction: u90,
            food-security-improvement: u75,
            cost-savings-generated: (* (get total-food-received org) u5)
        })
        (ok true)))

;; ===================================
;; NUTRITIONAL ANALYSIS
;; ===================================

(define-public (record-nutritional-data
    (distribution-id uint)
    (calories-per-serving uint)
    (protein-grams uint)
    (carbs-grams uint)
    (fat-grams uint)
    (vitamin-content (list 5 uint))
    (allergen-info (list 10 (string-ascii 20)))
    (dietary-flags (list 5 (string-ascii 20))))
    (let ((distribution (unwrap! (map-get? food-distributions distribution-id) ERR-NOT-FOUND)))
        (asserts! (or (is-organization-manager tx-sender (get organization-id distribution))
                      (is-verified-volunteer tx-sender)) ERR-NOT-AUTHORIZED)
        
        (map-set nutritional-tracking { distribution-id: distribution-id } {
            calories-per-serving: calories-per-serving,
            protein-grams: protein-grams,
            carbs-grams: carbs-grams,
            fat-grams: fat-grams,
            sodium-mg: u0, ;; Would be provided
            fiber-grams: u0, ;; Would be provided
            vitamin-content: vitamin-content,
            allergen-info: allergen-info,
            dietary-flags: dietary-flags,
            nutritional-completeness: (calculate-nutritional-completeness protein-grams carbs-grams fat-grams)
        })
        (ok true)))

;; ===================================
;; BENEFICIARY FEEDBACK
;; ===================================

(define-public (submit-beneficiary-feedback
    (distribution-id uint)
    (quality-rating uint)
    (quantity-satisfaction uint)
    (nutritional-satisfaction uint)
    (dietary-needs-met bool)
    (suggestions (optional (string-ascii 300))))
    (begin
        (asserts! (<= quality-rating u100) ERR-INVALID-AMOUNT)
        (asserts! (<= quantity-satisfaction u100) ERR-INVALID-AMOUNT)
        (asserts! (<= nutritional-satisfaction u100) ERR-INVALID-AMOUNT)
        
        (map-set beneficiary-feedback { distribution-id: distribution-id, beneficiary: tx-sender } {
            quality-rating: quality-rating,
            quantity-satisfaction: quantity-satisfaction,
            nutritional-satisfaction: nutritional-satisfaction,
            accessibility-rating: u100, ;; Would be provided
            volunteer-service-rating: u100, ;; Would be provided
            suggestions: suggestions,
            dietary-needs-met: dietary-needs-met,
            would-recommend: (> quality-rating u70),
            feedback-date: stacks-block-height
        })
        (ok true)))

;; ===================================
;; HELPER FUNCTIONS
;; ===================================

(define-private (update-organization-stats (organization-id uint) (food-quantity uint) (people-served uint))
    (let ((org (unwrap! (map-get? relief-organizations organization-id) ERR-NOT-FOUND)))
        (map-set relief-organizations organization-id
            (merge org {
                total-food-received: (+ (get total-food-received org) food-quantity),
                total-people-served: (+ (get total-people-served org) people-served),
                last-distribution: (some stacks-block-height)
            }))
        (ok true)))

(define-private (calculate-nutritional-completeness (protein uint) (carbs uint) (fat uint))
    ;; Simplified nutritional completeness calculation
    (let (
        (total-macros (+ protein (+ carbs fat)))
        (balance-score (if (and (> protein u10) (> carbs u20) (> fat u5)) u100 u50))
    )
        (if (< balance-score u100) balance-score u100)))

;; ===================================
;; READ-ONLY FUNCTIONS
;; ===================================

(define-read-only (get-relief-organization (organization-id uint))
    (map-get? relief-organizations organization-id))

(define-read-only (get-food-distribution (distribution-id uint))
    (map-get? food-distributions distribution-id))

(define-read-only (get-volunteer (volunteer principal))
    (map-get? relief-volunteers volunteer))

(define-read-only (get-community-needs (organization-id uint) (period uint))
    (map-get? community-needs { organization-id: organization-id, period: period }))

(define-read-only (get-impact-metrics (organization-id uint) (period uint))
    (map-get? impact-metrics { organization-id: organization-id, period: period }))

(define-read-only (get-nutritional-data (distribution-id uint))
    (map-get? nutritional-tracking { distribution-id: distribution-id }))

(define-read-only (get-beneficiary-feedback (distribution-id uint) (beneficiary principal))
    (map-get? beneficiary-feedback { distribution-id: distribution-id, beneficiary: beneficiary }))

(define-read-only (get-total-meals-provided)
    (var-get total-meals-provided))

(define-read-only (get-total-people-served)
    (var-get total-people-served))

(define-read-only (get-total-organizations)
    (var-get total-organizations))

(define-read-only (get-total-volunteers)
    (var-get total-volunteers))

;; ===================================
;; ADMINISTRATIVE FUNCTIONS
;; ===================================

(define-public (update-organization-capacity (organization-id uint) (new-capacity uint))
    (let ((org (unwrap! (map-get? relief-organizations organization-id) ERR-NOT-FOUND)))
        (asserts! (is-organization-manager tx-sender organization-id) ERR-NOT-AUTHORIZED)
        (asserts! (> new-capacity u0) ERR-INVALID-AMOUNT)
        
        (map-set relief-organizations organization-id
            (merge org { capacity: new-capacity }))
        (ok true)))
