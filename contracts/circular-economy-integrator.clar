;; Circular Economy Integrator Smart Contract
;; Integrate packaging into circular economy systems, coordinate recycling programs,
;; track material recovery, manage take-back programs, and promote sustainable packaging practices

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u200))
(define-constant err-not-found (err u201))
(define-constant err-invalid-input (err u202))
(define-constant err-unauthorized (err u203))
(define-constant err-insufficient-funds (err u204))
(define-constant err-program-inactive (err u205))
(define-constant max-programs u500)
(define-constant max-facilities u1000)
(define-constant participation-fee u500000) ;; 0.5 STX in microSTX
(define-constant min-recovery-rate u10) ;; Minimum 10% recovery rate

;; Data Variables
(define-data-var program-counter uint u0)
(define-data-var facility-counter uint u0)
(define-data-var total-material-recovered uint u0)
(define-data-var total-programs-active uint u0)
(define-data-var total-participants uint u0)

;; Data Maps
(define-map recycling-programs uint {
    program-name: (string-ascii 100),
    coordinator: principal,
    target-materials: (list 10 (string-ascii 50)),
    participating-companies: (list 20 principal),
    recovery-rate: uint,
    incentive-rate: uint,
    total-collected: uint,
    total-processed: uint,
    status: (string-ascii 20),
    created-at: uint,
    updated-at: uint
})

(define-map recycling-facilities uint {
    facility-name: (string-ascii 100),
    operator: principal,
    location: (string-ascii 100),
    capacity: uint,
    current-load: uint,
    supported-materials: (list 15 (string-ascii 50)),
    processing-rate: uint,
    quality-score: uint,
    certification: (string-ascii 50),
    active: bool,
    registered-at: uint,
    updated-at: uint
})

(define-map take-back-programs uint {
    program-id: uint,
    company: principal,
    product-category: (string-ascii 50),
    collection-points: uint,
    return-incentive: uint,
    processing-facility: uint,
    items-collected: uint,
    items-processed: uint,
    recovery-percentage: uint,
    program-active: bool,
    launch-date: uint
})

(define-map material-tracking uint {
    material-batch-id: (string-ascii 50),
    source-company: principal,
    material-type: (string-ascii 50),
    quantity: uint,
    collection-date: uint,
    processing-facility: uint,
    processing-date: uint,
    recovery-output: uint,
    quality-grade: (string-ascii 20),
    destination: (string-ascii 100),
    lifecycle-stage: (string-ascii 30),
    carbon-credits: uint
})

(define-map company-participation principal {
    company-name: (string-ascii 100),
    programs-joined: (list 10 uint),
    materials-contributed: uint,
    incentives-earned: uint,
    sustainability-score: uint,
    last-activity: uint,
    total-recovery: uint
})

(define-map program-coordinators principal bool)
(define-map facility-operators principal bool)

;; Private Functions
(define-private (calculate-recovery-rate (collected uint) (processed uint))
    (if (> collected u0)
        (/ (* processed u100) collected)
        u0
    )
)

(define-private (calculate-incentive (quantity uint) (rate uint) (quality-multiplier uint))
    (/ (* (* quantity rate) quality-multiplier) u100)
)

(define-private (update-facility-load (facility-id uint) (additional-load uint))
    (match (map-get? recycling-facilities facility-id)
        facility
        (let ((new-load (+ (get current-load facility) additional-load)))
            (map-set recycling-facilities facility-id
                (merge facility {current-load: new-load, updated-at: block-height})
            )
        )
        false
    )
)

(define-private (is-program-coordinator (user principal))
    (or (is-eq user contract-owner)
        (default-to false (map-get? program-coordinators user))
    )
)

(define-private (is-facility-operator (user principal))
    (or (is-eq user contract-owner)
        (default-to false (map-get? facility-operators user))
    )
)

(define-private (validate-material-list (materials (list 10 (string-ascii 50))))
    (> (len materials) u0)
)

;; Public Functions
(define-public (create-recycling-program 
    (program-name (string-ascii 100))
    (target-materials (list 10 (string-ascii 50)))
    (incentive-rate uint)
)
    (let ((program-id (+ (var-get program-counter) u1)))
        (asserts! (is-program-coordinator tx-sender) err-unauthorized)
        (asserts! (> (len program-name) u0) err-invalid-input)
        (asserts! (validate-material-list target-materials) err-invalid-input)
        (asserts! (<= incentive-rate u100) err-invalid-input)
        (asserts! (< program-id max-programs) err-invalid-input)
        
        (map-set recycling-programs program-id {
            program-name: program-name,
            coordinator: tx-sender,
            target-materials: target-materials,
            participating-companies: (list),
            recovery-rate: u0,
            incentive-rate: incentive-rate,
            total-collected: u0,
            total-processed: u0,
            status: "active",
            created-at: block-height,
            updated-at: block-height
        })
        
        (var-set program-counter program-id)
        (var-set total-programs-active (+ (var-get total-programs-active) u1))
        (ok program-id)
    )
)

(define-public (register-recycling-facility 
    (facility-name (string-ascii 100))
    (location (string-ascii 100))
    (capacity uint)
    (supported-materials (list 15 (string-ascii 50)))
    (certification (string-ascii 50))
)
    (let ((facility-id (+ (var-get facility-counter) u1)))
        (asserts! (is-facility-operator tx-sender) err-unauthorized)
        (asserts! (> (len facility-name) u0) err-invalid-input)
        (asserts! (> capacity u0) err-invalid-input)
        (asserts! (> (len supported-materials) u0) err-invalid-input)
        (asserts! (< facility-id max-facilities) err-invalid-input)
        
        (map-set recycling-facilities facility-id {
            facility-name: facility-name,
            operator: tx-sender,
            location: location,
            capacity: capacity,
            current-load: u0,
            supported-materials: supported-materials,
            processing-rate: u80, ;; Default 80% processing rate
            quality-score: u75, ;; Default quality score
            certification: certification,
            active: true,
            registered-at: block-height,
            updated-at: block-height
        })
        
        (var-set facility-counter facility-id)
        (ok facility-id)
    )
)

(define-public (join-recycling-program (program-id uint))
    (let ((program-opt (map-get? recycling-programs program-id)))
        (match program-opt
            program
            (let ((current-participants (get participating-companies program)))
                (asserts! (is-eq (get status program) "active") err-program-inactive)
                (asserts! (< (len current-participants) u20) err-invalid-input)
                (asserts! (>= (stx-get-balance tx-sender) participation-fee) err-insufficient-funds)
                
                ;; Transfer participation fee
                (try! (stx-transfer? participation-fee tx-sender (get coordinator program)))
                
                ;; Add company to program
                (map-set recycling-programs program-id
                    (merge program {
                        participating-companies: (unwrap! (as-max-len? (append current-participants tx-sender) u20) err-invalid-input),
                        updated-at: block-height
                    })
                )
                
                ;; Update company participation
                (update-company-participation tx-sender program-id)
                (var-set total-participants (+ (var-get total-participants) u1))
                (ok true)
            )
            err-not-found
        )
    )
)

(define-public (create-take-back-program 
    (product-category (string-ascii 50))
    (collection-points uint)
    (return-incentive uint)
    (processing-facility uint)
)
    (let ((program-id (+ (var-get program-counter) u1)))
        (asserts! (> (len product-category) u0) err-invalid-input)
        (asserts! (> collection-points u0) err-invalid-input)
        (asserts! (is-some (map-get? recycling-facilities processing-facility)) err-not-found)
        
        (map-set take-back-programs program-id {
            program-id: program-id,
            company: tx-sender,
            product-category: product-category,
            collection-points: collection-points,
            return-incentive: return-incentive,
            processing-facility: processing-facility,
            items-collected: u0,
            items-processed: u0,
            recovery-percentage: u0,
            program-active: true,
            launch-date: block-height
        })
        
        (ok program-id)
    )
)

(define-public (submit-material-for-processing 
    (program-id uint)
    (material-batch-id (string-ascii 50))
    (material-type (string-ascii 50))
    (quantity uint)
    (processing-facility uint)
)
    (let ((program-opt (map-get? recycling-programs program-id))
          (facility-opt (map-get? recycling-facilities processing-facility))
          (tracking-id (+ (var-get total-material-recovered) u1))
    )
        (match program-opt
            program
            (match facility-opt
                facility
                (begin
                    (asserts! (> quantity u0) err-invalid-input)
                    (asserts! (< (+ (get current-load facility) quantity) (get capacity facility)) err-invalid-input)
                    (asserts! (get active facility) err-program-inactive)
                    
                    ;; Track the material
                    (map-set material-tracking tracking-id {
                        material-batch-id: material-batch-id,
                        source-company: tx-sender,
                        material-type: material-type,
                        quantity: quantity,
                        collection-date: block-height,
                        processing-facility: processing-facility,
                        processing-date: u0,
                        recovery-output: u0,
                        quality-grade: "pending",
                        destination: "",
                        lifecycle-stage: "collected",
                        carbon-credits: u0
                    })
                    
                    ;; Update facility load
                    (update-facility-load processing-facility quantity)
                    
                    ;; Update program statistics
                    (map-set recycling-programs program-id
                        (merge program {
                            total-collected: (+ (get total-collected program) quantity),
                            updated-at: block-height
                        })
                    )
                    
                    (var-set total-material-recovered tracking-id)
                    (ok tracking-id)
                )
                err-not-found
            )
            err-not-found
        )
    )
)

(define-public (process-material (tracking-id uint) (recovery-output uint) (quality-grade (string-ascii 20)))
    (let ((tracking-opt (map-get? material-tracking tracking-id)))
        (match tracking-opt
            tracking
            (let ((facility-opt (map-get? recycling-facilities (get processing-facility tracking))))
                (match facility-opt
                    facility
                    (begin
                        (asserts! (is-eq tx-sender (get operator facility)) err-unauthorized)
                        (asserts! (is-eq (get lifecycle-stage tracking) "collected") err-invalid-input)
                        (asserts! (<= recovery-output (get quantity tracking)) err-invalid-input)
                        
                        ;; Calculate carbon credits based on recovery
                        (let ((carbon-credits (/ recovery-output u10))) ;; 1 credit per 10 units recovered
                            (map-set material-tracking tracking-id
                                (merge tracking {
                                    processing-date: block-height,
                                    recovery-output: recovery-output,
                                    quality-grade: quality-grade,
                                    lifecycle-stage: "processed",
                                    carbon-credits: carbon-credits
                                })
                            )
                        )
                        
                        ;; Update facility load (remove processed amount)
                        (update-facility-load (get processing-facility tracking) (- u0 (get quantity tracking)))
                        
                        (ok true)
                    )
                    err-not-found
                )
            )
            err-not-found
        )
    )
)

(define-public (authorize-program-coordinator (coordinator principal))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set program-coordinators coordinator true)
        (ok true)
    )
)

(define-public (authorize-facility-operator (operator principal))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set facility-operators operator true)
        (ok true)
    )
)

;; Read-only Functions
(define-read-only (get-recycling-program (program-id uint))
    (map-get? recycling-programs program-id)
)

(define-read-only (get-recycling-facility (facility-id uint))
    (map-get? recycling-facilities facility-id)
)

(define-read-only (get-take-back-program (program-id uint))
    (map-get? take-back-programs program-id)
)

(define-read-only (get-material-tracking (tracking-id uint))
    (map-get? material-tracking tracking-id)
)

(define-read-only (get-company-participation (company principal))
    (map-get? company-participation company)
)

(define-read-only (get-platform-statistics)
    {
        total-programs: (var-get program-counter),
        total-facilities: (var-get facility-counter),
        total-material-recovered: (var-get total-material-recovered),
        active-programs: (var-get total-programs-active),
        total-participants: (var-get total-participants)
    }
)

(define-read-only (is-coordinator-authorized (coordinator principal))
    (is-program-coordinator coordinator)
)

(define-read-only (is-operator-authorized (operator principal))
    (is-facility-operator operator)
)

;; Private Helper Functions
(define-private (update-company-participation (company principal) (program-id uint))
    (let ((participation-opt (map-get? company-participation company)))
        (match participation-opt
            participation
            (let ((current-programs (get programs-joined participation))
                  (new-programs (as-max-len? (append current-programs program-id) u10)))
                (match new-programs
                    programs
                    (begin
                        (map-set company-participation company
                            (merge participation {
                                programs-joined: programs,
                                last-activity: block-height,
                                sustainability-score: (+ (get sustainability-score participation) u5)
                            })
                        )
                        true
                    )
                    true ;; If append fails, still return true but don't update
                )
            )
            (begin
                (map-set company-participation company {
                    company-name: "",
                    programs-joined: (list program-id),
                    materials-contributed: u0,
                    incentives-earned: u0,
                    sustainability-score: u5,
                    last-activity: block-height,
                    total-recovery: u0
                })
                true
            )
        )
    )
)

;; Initialize contract
(begin
    (map-set program-coordinators contract-owner true)
    (map-set facility-operators contract-owner true)
)

