;; Resource Inventory Contract
;; Real-time inventory of emergency supplies and available resources

;; Error codes
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-RESOURCE-NOT-FOUND (err u402))
(define-constant ERR-INSUFFICIENT-SUPPLY (err u403))
(define-constant ERR-INVALID-AMOUNT (err u404))
(define-constant ERR-CENTER-NOT-FOUND (err u405))

;; Constants
(define-constant CRITICAL-THRESHOLD u10) ;; 10 units = critical shortage
(define-constant MAX-RESOURCE-AMOUNT u1000000)

;; Data variables
(define-data-var resource-counter uint u0)
(define-data-var center-counter uint u0)
(define-data-var total-centers uint u0)

;; Data maps
(define-map relief-centers
    uint ;; center-id
    {
        name: (string-ascii 100),
        location: (string-ascii 100),
        coordinator: principal,
        capacity: uint,
        current-occupancy: uint,
        is-active: bool,
        established-at: uint
    }
)

(define-map resource-inventory
    { center-id: uint, resource-type: (string-ascii 50) }
    {
        current-stock: uint,
        reserved-stock: uint,
        minimum-threshold: uint,
        last-updated: uint,
        unit-type: (string-ascii 20) ;; "boxes", "units", "liters", etc.
    }
)

(define-map resource-requests
    uint ;; request-id
    {
        requesting-center: uint,
        resource-type: (string-ascii 50),
        quantity-requested: uint,
        priority: uint, ;; 1-5 scale
        status: (string-ascii 20), ;; "pending", "approved", "fulfilled", "rejected"
        requested-at: uint,
        requested-by: principal
    }
)

(define-map supply-donations
    uint ;; donation-id
    {
        donor: principal,
        center-id: uint,
        resource-type: (string-ascii 50),
        quantity: uint,
        donated-at: uint,
        verified: bool
    }
)

;; Private functions
(define-private (get-next-resource-id)
    (let ((current-id (var-get resource-counter)))
        (var-set resource-counter (+ current-id u1))
        (+ current-id u1)
    )
)

(define-private (get-next-center-id)
    (let ((current-id (var-get center-counter)))
        (var-set center-counter (+ current-id u1))
        (+ current-id u1)
    )
)

(define-private (is-critical-shortage (current-stock uint) (threshold uint))
    (<= current-stock threshold)
)

;; Read-only functions
(define-read-only (get-relief-center (center-id uint))
    (map-get? relief-centers center-id)
)

(define-read-only (get-resource-stock (center-id uint) (resource-type (string-ascii 50)))
    (map-get? resource-inventory { center-id: center-id, resource-type: resource-type })
)

(define-read-only (get-resource-request (request-id uint))
    (map-get? resource-requests request-id)
)

(define-read-only (check-critical-shortages (center-id uint) (resource-type (string-ascii 50)))
    (match (map-get? resource-inventory { center-id: center-id, resource-type: resource-type })
        inventory
            (is-critical-shortage (get current-stock inventory) (get minimum-threshold inventory))
        false
    )
)

(define-read-only (get-total-centers)
    (var-get total-centers)
)

;; Public functions
(define-public (register-relief-center (name (string-ascii 100)) (location (string-ascii 100)) (capacity uint))
    (let ((center-id (get-next-center-id)))
        (map-set relief-centers center-id
            {
                name: name,
                location: location,
                coordinator: tx-sender,
                capacity: capacity,
                current-occupancy: u0,
                is-active: true,
                established-at: block-height
            }
        )
        
        (var-set total-centers (+ (var-get total-centers) u1))
        (ok center-id)
    )
)

(define-public (add-resource-stock (center-id uint) (resource-type (string-ascii 50)) (quantity uint) (unit-type (string-ascii 20)))
    (let 
        (
            (center-info (unwrap! (map-get? relief-centers center-id) ERR-CENTER-NOT-FOUND))
            (existing-stock (map-get? resource-inventory { center-id: center-id, resource-type: resource-type }))
        )
        (asserts! (is-eq tx-sender (get coordinator center-info)) ERR-UNAUTHORIZED)
        (asserts! (> quantity u0) ERR-INVALID-AMOUNT)
        (asserts! (<= quantity MAX-RESOURCE-AMOUNT) ERR-INVALID-AMOUNT)
        
        (match existing-stock
            current-inventory
                ;; Update existing stock
                (map-set resource-inventory { center-id: center-id, resource-type: resource-type }
                    (merge current-inventory {
                        current-stock: (+ (get current-stock current-inventory) quantity),
                        last-updated: block-height
                    })
                )
            ;; Create new resource entry
            (map-set resource-inventory { center-id: center-id, resource-type: resource-type }
                {
                    current-stock: quantity,
                    reserved-stock: u0,
                    minimum-threshold: CRITICAL-THRESHOLD,
                    last-updated: block-height,
                    unit-type: unit-type
                }
            )
        )
        
        (ok true)
    )
)

(define-public (request-resources (requesting-center uint) (resource-type (string-ascii 50)) (quantity uint) (priority uint))
    (let 
        (
            (request-id (get-next-resource-id))
            (center-info (unwrap! (map-get? relief-centers requesting-center) ERR-CENTER-NOT-FOUND))
        )
        (asserts! (is-eq tx-sender (get coordinator center-info)) ERR-UNAUTHORIZED)
        (asserts! (and (>= priority u1) (<= priority u5)) ERR-INVALID-AMOUNT)
        
        (map-set resource-requests request-id
            {
                requesting-center: requesting-center,
                resource-type: resource-type,
                quantity-requested: quantity,
                priority: priority,
                status: "pending",
                requested-at: block-height,
                requested-by: tx-sender
            }
        )
        
        (ok request-id)
    )
)

(define-public (allocate-resources (request-id uint) (source-center uint))
    (let 
        (
            (request-info (unwrap! (map-get? resource-requests request-id) ERR-RESOURCE-NOT-FOUND))
            (source-inventory (unwrap! (map-get? resource-inventory 
                { center-id: source-center, resource-type: (get resource-type request-info) }) ERR-RESOURCE-NOT-FOUND))
            (quantity-needed (get quantity-requested request-info))
        )
        (asserts! (>= (get current-stock source-inventory) quantity-needed) ERR-INSUFFICIENT-SUPPLY)
        
        ;; Deduct from source center
        (map-set resource-inventory 
            { center-id: source-center, resource-type: (get resource-type request-info) }
            (merge source-inventory {
                current-stock: (- (get current-stock source-inventory) quantity-needed),
                last-updated: block-height
            })
        )
        
        ;; Add to requesting center
        (try! (add-resource-stock 
            (get requesting-center request-info)
            (get resource-type request-info)
            quantity-needed
            (get unit-type source-inventory)
        ))
        
        ;; Update request status
        (map-set resource-requests request-id
            (merge request-info {
                status: "fulfilled"
            })
        )
        
        (ok true)
    )
)

(define-public (record-donation (donor principal) (center-id uint) (resource-type (string-ascii 50)) (quantity uint))
    (let ((donation-id (get-next-resource-id)))
        (asserts! (is-some (map-get? relief-centers center-id)) ERR-CENTER-NOT-FOUND)
        
        (map-set supply-donations donation-id
            {
                donor: donor,
                center-id: center-id,
                resource-type: resource-type,
                quantity: quantity,
                donated-at: block-height,
                verified: false
            }
        )
        
        (ok donation-id)
    )
)

(define-public (verify-donation (donation-id uint))
    (let 
        (
            (donation-info (unwrap! (map-get? supply-donations donation-id) ERR-RESOURCE-NOT-FOUND))
            (center-info (unwrap! (map-get? relief-centers (get center-id donation-info)) ERR-CENTER-NOT-FOUND))
        )
        (asserts! (is-eq tx-sender (get coordinator center-info)) ERR-UNAUTHORIZED)
        
        ;; Mark as verified and add to inventory
        (map-set supply-donations donation-id
            (merge donation-info { verified: true })
        )
        
        ;; Add to center inventory
        (try! (add-resource-stock 
            (get center-id donation-info)
            (get resource-type donation-info)
            (get quantity donation-info)
            "units"
        ))
        
        (ok true)
    )
)


;; title: resource-inventory
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

