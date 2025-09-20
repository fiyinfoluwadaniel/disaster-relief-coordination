;; Needs Assessment Contract
;; Assess and prioritize emergency needs across affected areas

;; Error codes
(define-constant ERR-UNAUTHORIZED (err u501))
(define-constant ERR-ASSESSMENT-NOT-FOUND (err u502))
(define-constant ERR-INVALID-PRIORITY (err u503))
(define-constant ERR-ALREADY-VERIFIED (err u504))
(define-constant ERR-INVALID-STATUS (err u505))

;; Constants
(define-constant MAX-PRIORITY u5)
(define-constant MIN-PRIORITY u1)
(define-constant VERIFICATION-THRESHOLD u3) ;; Need 3 verifications

;; Data variables
(define-data-var assessment-counter uint u0)
(define-data-var area-counter uint u0)

;; Data maps
(define-map affected-areas
    uint ;; area-id
    {
        name: (string-ascii 100),
        coordinates: (string-ascii 50), ;; lat,lng format
        population: uint,
        disaster-type: (string-ascii 50),
        severity-level: uint, ;; 1-5 scale
        reported-at: uint,
        last-updated: uint,
        reporter: principal
    }
)

(define-map needs-assessments
    uint ;; assessment-id
    {
        area-id: uint,
        need-type: (string-ascii 50), ;; "medical", "food", "shelter", "water", etc.
        urgency: uint, ;; 1-5 scale
        affected-people: uint,
        description: (string-ascii 500),
        status: (string-ascii 20), ;; "reported", "verified", "in-progress", "resolved"
        reported-by: principal,
        verified-by: (list 5 principal),
        verification-count: uint,
        reported-at: uint,
        priority-score: uint
    }
)

(define-map area-statistics
    uint ;; area-id
    {
        total-assessments: uint,
        resolved-assessments: uint,
        high-priority-needs: uint,
        resources-deployed: uint,
        last-activity: uint
    }
)

(define-map responder-profiles
    principal
    {
        name: (string-ascii 100),
        organization: (string-ascii 100),
        role: (string-ascii 50), ;; "coordinator", "field-worker", "volunteer"
        is-verified: bool,
        assessments-made: uint,
        join-date: uint
    }
)

;; Private functions
(define-private (get-next-assessment-id)
    (let ((current-id (var-get assessment-counter)))
        (var-set assessment-counter (+ current-id u1))
        (+ current-id u1)
    )
)

(define-private (get-next-area-id)
    (let ((current-id (var-get area-counter)))
        (var-set area-counter (+ current-id u1))
        (+ current-id u1)
    )
)

(define-private (calculate-priority-score (urgency uint) (affected-people uint) (verification-count uint))
    (+ (* urgency u20) (* (if (< affected-people u100) affected-people u100) u1) (* verification-count u10))
)

(define-private (is-valid-priority (priority uint))
    (and (>= priority MIN-PRIORITY) (<= priority MAX-PRIORITY))
)

;; Read-only functions
(define-read-only (get-affected-area (area-id uint))
    (map-get? affected-areas area-id)
)

(define-read-only (get-needs-assessment (assessment-id uint))
    (map-get? needs-assessments assessment-id)
)

(define-read-only (get-area-stats (area-id uint))
    (map-get? area-statistics area-id)
)

(define-read-only (get-responder-profile (responder principal))
    (map-get? responder-profiles responder)
)

(define-read-only (is-assessment-verified (assessment-id uint))
    (match (map-get? needs-assessments assessment-id)
        assessment
            (>= (get verification-count assessment) VERIFICATION-THRESHOLD)
        false
    )
)

;; Public functions
(define-public (register-responder (name (string-ascii 100)) (organization (string-ascii 100)) (role (string-ascii 50)))
    (begin
        (map-set responder-profiles tx-sender
            {
                name: name,
                organization: organization,
                role: role,
                is-verified: false, ;; Needs verification by admin
                assessments-made: u0,
                join-date: block-height
            }
        )
        (ok true)
    )
)

(define-public (report-affected-area (name (string-ascii 100)) (coordinates (string-ascii 50)) (population uint) (disaster-type (string-ascii 50)) (severity uint))
    (let 
        (
            (area-id (get-next-area-id))
            (responder (map-get? responder-profiles tx-sender))
        )
        (asserts! (is-some responder) ERR-UNAUTHORIZED)
        (asserts! (is-valid-priority severity) ERR-INVALID-PRIORITY)
        
        (map-set affected-areas area-id
            {
                name: name,
                coordinates: coordinates,
                population: population,
                disaster-type: disaster-type,
                severity-level: severity,
                reported-at: block-height,
                last-updated: block-height,
                reporter: tx-sender
            }
        )
        
        ;; Initialize area statistics
        (map-set area-statistics area-id
            {
                total-assessments: u0,
                resolved-assessments: u0,
                high-priority-needs: u0,
                resources-deployed: u0,
                last-activity: block-height
            }
        )
        
        (ok area-id)
    )
)

(define-public (submit-needs-assessment (area-id uint) (need-type (string-ascii 50)) (urgency uint) (affected-people uint) (description (string-ascii 500)))
    (let 
        (
            (assessment-id (get-next-assessment-id))
            (responder (unwrap! (map-get? responder-profiles tx-sender) ERR-UNAUTHORIZED))
            (area-info (unwrap! (map-get? affected-areas area-id) ERR-ASSESSMENT-NOT-FOUND))
        )
        (asserts! (get is-verified responder) ERR-UNAUTHORIZED)
        (asserts! (is-valid-priority urgency) ERR-INVALID-PRIORITY)
        
        (let ((priority-score (calculate-priority-score urgency affected-people u1)))
            (map-set needs-assessments assessment-id
                {
                    area-id: area-id,
                    need-type: need-type,
                    urgency: urgency,
                    affected-people: affected-people,
                    description: description,
                    status: "reported",
                    reported-by: tx-sender,
                    verified-by: (list tx-sender),
                    verification-count: u1,
                    reported-at: block-height,
                    priority-score: priority-score
                }
            )
        )
        
        ;; Update responder stats
        (map-set responder-profiles tx-sender
            (merge responder {
                assessments-made: (+ (get assessments-made responder) u1)
            })
        )
        
        ;; Update area stats
        (match (map-get? area-statistics area-id)
            stats
                (map-set area-statistics area-id
                    (merge stats {
                        total-assessments: (+ (get total-assessments stats) u1),
                        high-priority-needs: (if (>= urgency u4) 
                            (+ (get high-priority-needs stats) u1)
                            (get high-priority-needs stats)
                        ),
                        last-activity: block-height
                    })
                )
            true
        )
        
        (ok assessment-id)
    )
)

(define-public (verify-assessment (assessment-id uint))
    (let 
        (
            (assessment (unwrap! (map-get? needs-assessments assessment-id) ERR-ASSESSMENT-NOT-FOUND))
            (responder (unwrap! (map-get? responder-profiles tx-sender) ERR-UNAUTHORIZED))
            (current-verifiers (get verified-by assessment))
        )
        (asserts! (get is-verified responder) ERR-UNAUTHORIZED)
        (asserts! (is-none (index-of current-verifiers tx-sender)) ERR-ALREADY-VERIFIED)
        
        (let 
            (
                (new-verifiers (unwrap-panic (as-max-len? (append current-verifiers tx-sender) u5)))
                (new-count (+ (get verification-count assessment) u1))
                (new-status (if (>= new-count VERIFICATION-THRESHOLD) "verified" "reported"))
            )
            (map-set needs-assessments assessment-id
                (merge assessment {
                    verified-by: new-verifiers,
                    verification-count: new-count,
                    status: new-status,
                    priority-score: (calculate-priority-score 
                        (get urgency assessment)
                        (get affected-people assessment)
                        new-count
                    )
                })
            )
        )
        
        (ok true)
    )
)

(define-public (update-assessment-status (assessment-id uint) (new-status (string-ascii 20)))
    (let 
        (
            (assessment (unwrap! (map-get? needs-assessments assessment-id) ERR-ASSESSMENT-NOT-FOUND))
            (responder (unwrap! (map-get? responder-profiles tx-sender) ERR-UNAUTHORIZED))
        )
        (asserts! (get is-verified responder) ERR-UNAUTHORIZED)
        
        (map-set needs-assessments assessment-id
            (merge assessment {
                status: new-status
            })
        )
        
        ;; Update area stats if resolved
        (if (is-eq new-status "resolved")
            (match (map-get? area-statistics (get area-id assessment))
                stats
                    (map-set area-statistics (get area-id assessment)
                        (merge stats {
                            resolved-assessments: (+ (get resolved-assessments stats) u1),
                            last-activity: block-height
                        })
                    )
                true
            )
            true
        )
        
        (ok true)
    )
)


;; title: needs-assessment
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

