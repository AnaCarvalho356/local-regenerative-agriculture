;; Regenerative Agriculture Hub Smart Contract
;; Manages farming education, practice tracking, and community networking

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u103))

;; Data Variables
(define-data-var farmer-id-nonce uint u0)
(define-data-var practice-id-nonce uint u0)
(define-data-var program-id-nonce uint u0)

;; Data Maps

;; Farmer registry
(define-map farmers
    { farmer-id: uint }
    {
        farmer-address: principal,
        farm-name: (string-ascii 200),
        location: (string-ascii 200),
        farm-size-hectares: uint,
        certification: (string-ascii 100),
        practices-implemented: uint,
        joined-at: uint
    }
)

;; Farmer lookup
(define-map farmer-address-to-id
    { farmer-address: principal }
    { farmer-id: uint }
)

;; Regenerative practices
(define-map farming-practices
    { practice-id: uint }
    {
        practice-name: (string-ascii 200),
        category: (string-ascii 100),
        description: (string-ascii 500),
        farmer-id: uint,
        implementation-date: uint,
        soil-health-score: uint,
        verified: bool
    }
)

;; Training programs
(define-map training-programs
    { program-id: uint }
    {
        program-name: (string-ascii 200),
        focus-area: (string-ascii 100),
        instructor: principal,
        capacity: uint,
        enrolled: uint,
        active: bool
    }
)

;; Program enrollments
(define-map program-enrollments
    { program-id: uint, farmer-id: uint }
    { enrolled-at: uint, completed: bool }
)

;; Farmer networks
(define-map farmer-networks
    { network-id: uint }
    {
        network-name: (string-ascii 200),
        coordinator: principal,
        member-count: uint,
        active: bool
    }
)

;; Network memberships
(define-map network-memberships
    { network-id: uint, farmer-id: uint }
    { joined-at: uint }
)

;; Soil health records
(define-map soil-health-records
    { farmer-id: uint, period: uint }
    {
        organic-matter: uint,
        ph-level: uint,
        biodiversity-score: uint,
        recorded-at: uint
    }
)

;; Read-only functions

(define-read-only (get-farmer (farmer-id uint))
    (map-get? farmers { farmer-id: farmer-id })
)

(define-read-only (get-farmer-by-address (farmer-address principal))
    (match (map-get? farmer-address-to-id { farmer-address: farmer-address })
        entry (map-get? farmers { farmer-id: (get farmer-id entry) })
        none
    )
)

(define-read-only (get-practice (practice-id uint))
    (map-get? farming-practices { practice-id: practice-id })
)

(define-read-only (get-program (program-id uint))
    (map-get? training-programs { program-id: program-id })
)

(define-read-only (get-soil-health (farmer-id uint) (period uint))
    (map-get? soil-health-records { farmer-id: farmer-id, period: period })
)

;; Public functions

;; Register as farmer
(define-public (register-farmer
    (farm-name (string-ascii 200))
    (location (string-ascii 200))
    (farm-size-hectares uint))
    (let
        (
            (new-farmer-id (+ (var-get farmer-id-nonce) u1))
        )
        (map-set farmers
            { farmer-id: new-farmer-id }
            {
                farmer-address: tx-sender,
                farm-name: farm-name,
                location: location,
                farm-size-hectares: farm-size-hectares,
                certification: "none",
                practices-implemented: u0,
                joined-at: stacks-block-height
            }
        )
        
        (map-set farmer-address-to-id
            { farmer-address: tx-sender }
            { farmer-id: new-farmer-id }
        )
        
        (var-set farmer-id-nonce new-farmer-id)
        (ok new-farmer-id)
    )
)

;; Record regenerative practice
(define-public (record-practice
    (practice-name (string-ascii 200))
    (category (string-ascii 100))
    (description (string-ascii 500))
    (soil-health-score uint))
    (let
        (
            (new-practice-id (+ (var-get practice-id-nonce) u1))
            (farmer-entry (unwrap! (map-get? farmer-address-to-id { farmer-address: tx-sender }) err-not-found))
        )
        (map-set farming-practices
            { practice-id: new-practice-id }
            {
                practice-name: practice-name,
                category: category,
                description: description,
                farmer-id: (get farmer-id farmer-entry),
                implementation-date: stacks-block-height,
                soil-health-score: soil-health-score,
                verified: false
            }
        )
        
        (var-set practice-id-nonce new-practice-id)
        (ok new-practice-id)
    )
)

;; Create training program
(define-public (create-training-program
    (program-name (string-ascii 200))
    (focus-area (string-ascii 100))
    (capacity uint))
    (let
        (
            (new-program-id (+ (var-get program-id-nonce) u1))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        (map-set training-programs
            { program-id: new-program-id }
            {
                program-name: program-name,
                focus-area: focus-area,
                instructor: tx-sender,
                capacity: capacity,
                enrolled: u0,
                active: true
            }
        )
        
        (var-set program-id-nonce new-program-id)
        (ok new-program-id)
    )
)

;; Enroll in training
(define-public (enroll-in-training (program-id uint))
    (let
        (
            (program (unwrap! (map-get? training-programs { program-id: program-id }) err-not-found))
            (farmer-entry (unwrap! (map-get? farmer-address-to-id { farmer-address: tx-sender }) err-not-found))
        )
        (map-set program-enrollments
            { program-id: program-id, farmer-id: (get farmer-id farmer-entry) }
            { enrolled-at: stacks-block-height, completed: false }
        )
        
        (map-set training-programs
            { program-id: program-id }
            (merge program { enrolled: (+ (get enrolled program) u1) })
        )
        (ok true)
    )
)

;; Record soil health
(define-public (record-soil-health
    (period uint)
    (organic-matter uint)
    (ph-level uint)
    (biodiversity-score uint))
    (let
        (
            (farmer-entry (unwrap! (map-get? farmer-address-to-id { farmer-address: tx-sender }) err-not-found))
        )
        (map-set soil-health-records
            { farmer-id: (get farmer-id farmer-entry), period: period }
            {
                organic-matter: organic-matter,
                ph-level: ph-level,
                biodiversity-score: biodiversity-score,
                recorded-at: stacks-block-height
            }
        )
        (ok true)
    )
)

;; Verify practice
(define-public (verify-practice (practice-id uint))
    (let
        (
            (practice (unwrap! (map-get? farming-practices { practice-id: practice-id }) err-not-found))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        (map-set farming-practices
            { practice-id: practice-id }
            (merge practice { verified: true })
        )
        (ok true)
    )
)
