;; Volunteer Deployment Contract
;; Coordinate volunteer deployment based on skills and location

;; Error codes
(define-constant ERR-UNAUTHORIZED (err u601))
(define-constant ERR-VOLUNTEER-NOT-FOUND (err u602))
(define-constant ERR-ASSIGNMENT-NOT-FOUND (err u603))
(define-constant ERR-INVALID-STATUS (err u604))
(define-constant ERR-SKILL-MISMATCH (err u605))

;; Constants
(define-constant MAX-SKILLS u10)
(define-constant SAFETY-CHECK-INTERVAL u144) ;; 24 hours in blocks

;; Data variables
(define-data-var volunteer-counter uint u0)
(define-data-var assignment-counter uint u0)
(define-data-var active-volunteers uint u0)

;; Data maps
(define-map volunteers
    principal
    {
        name: (string-ascii 100),
        skills: (list 10 (string-ascii 50)),
        location: (string-ascii 100),
        experience-level: uint, ;; 1-5 scale
        availability-status: (string-ascii 20), ;; "available", "deployed", "unavailable"
        background-verified: bool,
        emergency-contact: (string-ascii 100),
        join-date: uint,
        deployments-completed: uint,
        safety-rating: uint ;; 1-100 scale
    }
)

(define-map volunteer-assignments
    uint ;; assignment-id
    {
        volunteer: principal,
        task-type: (string-ascii 50),
        location: (string-ascii 100),
        priority: uint,
        required-skills: (list 5 (string-ascii 50)),
        assigned-at: uint,
        expected-duration: uint, ;; in blocks
        status: (string-ascii 20), ;; "assigned", "in-progress", "completed", "cancelled"
        assigned-by: principal,
        last-check-in: (optional uint)
    }
)

(define-map safety-check-ins
    { volunteer: principal, timestamp: uint }
    {
        location: (string-ascii 100),
        status: (string-ascii 50), ;; "safe", "need-assistance", "emergency"
        notes: (optional (string-ascii 200))
    }
)

(define-map volunteer-performance
    principal
    {
        tasks-completed: uint,
        average-rating: uint,
        total-hours: uint,
        reliability-score: uint,
        safety-incidents: uint,
        commendations: uint
    }
)

;; Private functions
(define-private (get-next-volunteer-id)
    (let ((current-id (var-get volunteer-counter)))
        (var-set volunteer-counter (+ current-id u1))
        (+ current-id u1)
    )
)

(define-private (get-next-assignment-id)
    (let ((current-id (var-get assignment-counter)))
        (var-set assignment-counter (+ current-id u1))
        (+ current-id u1)
    )
)

(define-private (has-required-skills (volunteer-skills (list 10 (string-ascii 50))) (required-skills (list 5 (string-ascii 50))))
    ;; Simplified skill matching - in production would be more sophisticated
    (> (len volunteer-skills) u0)
)

(define-private (calculate-match-score (volunteer principal) (required-skills (list 5 (string-ascii 50))) (location (string-ascii 100)))
    ;; Simplified matching algorithm
    (match (map-get? volunteers volunteer)
        vol-data
            (+ 
                (* (get experience-level vol-data) u20)
                (* (get safety-rating vol-data) u1)
                (if (has-required-skills (get skills vol-data) required-skills) u100 u0)
            )
        u0
    )
)

;; Read-only functions
(define-read-only (get-volunteer (volunteer principal))
    (map-get? volunteers volunteer)
)

(define-read-only (get-assignment (assignment-id uint))
    (map-get? volunteer-assignments assignment-id)
)

(define-read-only (get-volunteer-performance (volunteer principal))
    (map-get? volunteer-performance volunteer)
)

(define-read-only (get-safety-check (volunteer principal) (timestamp uint))
    (map-get? safety-check-ins { volunteer: volunteer, timestamp: timestamp })
)

(define-read-only (get-active-volunteers)
    (var-get active-volunteers)
)

(define-read-only (is-volunteer-available (volunteer principal))
    (match (map-get? volunteers volunteer)
        vol-data
            (and 
                (is-eq (get availability-status vol-data) "available")
                (get background-verified vol-data)
            )
        false
    )
)

;; Public functions
(define-public (register-volunteer (name (string-ascii 100)) (skills (list 10 (string-ascii 50))) (location (string-ascii 100)) (emergency-contact (string-ascii 100)))
    (begin
        (map-set volunteers tx-sender
            {
                name: name,
                skills: skills,
                location: location,
                experience-level: u1, ;; Start with basic level
                availability-status: "available",
                background-verified: false, ;; Needs verification
                emergency-contact: emergency-contact,
                join-date: block-height,
                deployments-completed: u0,
                safety-rating: u85 ;; Start with good rating
            }
        )
        
        ;; Initialize performance tracking
        (map-set volunteer-performance tx-sender
            {
                tasks-completed: u0,
                average-rating: u0,
                total-hours: u0,
                reliability-score: u100,
                safety-incidents: u0,
                commendations: u0
            }
        )
        
        (var-set active-volunteers (+ (var-get active-volunteers) u1))
        (ok true)
    )
)

(define-public (create-assignment (task-type (string-ascii 50)) (location (string-ascii 100)) (priority uint) (required-skills (list 5 (string-ascii 50))) (expected-duration uint))
    (let 
        (
            (assignment-id (get-next-assignment-id))
        )
        ;; For simplicity, allow any verified user to create assignments
        (map-set volunteer-assignments assignment-id
            {
                volunteer: tx-sender, ;; Will be updated when volunteer is assigned
                task-type: task-type,
                location: location,
                priority: priority,
                required-skills: required-skills,
                assigned-at: block-height,
                expected-duration: expected-duration,
                status: "assigned",
                assigned-by: tx-sender,
                last-check-in: none
            }
        )
        
        (ok assignment-id)
    )
)

(define-public (assign-volunteer (assignment-id uint) (volunteer principal))
    (let 
        (
            (assignment (unwrap! (map-get? volunteer-assignments assignment-id) ERR-ASSIGNMENT-NOT-FOUND))
            (vol-data (unwrap! (map-get? volunteers volunteer) ERR-VOLUNTEER-NOT-FOUND))
        )
        (asserts! (is-volunteer-available volunteer) ERR-UNAUTHORIZED)
        (asserts! (has-required-skills (get skills vol-data) (get required-skills assignment)) ERR-SKILL-MISMATCH)
        
        ;; Update assignment with volunteer
        (map-set volunteer-assignments assignment-id
            (merge assignment {
                volunteer: volunteer,
                status: "in-progress"
            })
        )
        
        ;; Update volunteer status
        (map-set volunteers volunteer
            (merge vol-data {
                availability-status: "deployed"
            })
        )
        
        (ok true)
    )
)

(define-public (check-in-safety (location (string-ascii 100)) (status (string-ascii 50)) (notes (optional (string-ascii 200))))
    (let 
        (
            (volunteer-info (unwrap! (map-get? volunteers tx-sender) ERR-VOLUNTEER-NOT-FOUND))
        )
        (asserts! (is-eq (get availability-status volunteer-info) "deployed") ERR-INVALID-STATUS)
        
        (map-set safety-check-ins { volunteer: tx-sender, timestamp: block-height }
            {
                location: location,
                status: status,
                notes: notes
            }
        )
        
        ;; Update safety rating based on check-in frequency
        (let ((current-rating (get safety-rating volunteer-info)))
            (map-set volunteers tx-sender
                (merge volunteer-info {
                    safety-rating: (if (< (+ current-rating u1) u100) (+ current-rating u1) u100)
                })
            )
        )
        
        (ok true)
    )
)

(define-public (complete-assignment (assignment-id uint) (hours-worked uint) (completion-rating uint))
    (let 
        (
            (assignment (unwrap! (map-get? volunteer-assignments assignment-id) ERR-ASSIGNMENT-NOT-FOUND))
            (volunteer-info (unwrap! (map-get? volunteers tx-sender) ERR-VOLUNTEER-NOT-FOUND))
            (performance (unwrap! (map-get? volunteer-performance tx-sender) ERR-VOLUNTEER-NOT-FOUND))
        )
        (asserts! (is-eq (get volunteer assignment) tx-sender) ERR-UNAUTHORIZED)
        (asserts! (is-eq (get status assignment) "in-progress") ERR-INVALID-STATUS)
        
        ;; Update assignment status
        (map-set volunteer-assignments assignment-id
            (merge assignment {
                status: "completed"
            })
        )
        
        ;; Update volunteer status and stats
        (map-set volunteers tx-sender
            (merge volunteer-info {
                availability-status: "available",
                deployments-completed: (+ (get deployments-completed volunteer-info) u1)
            })
        )
        
        ;; Update performance metrics
        (map-set volunteer-performance tx-sender
            (merge performance {
                tasks-completed: (+ (get tasks-completed performance) u1),
                total-hours: (+ (get total-hours performance) hours-worked),
                average-rating: (/ (+ (* (get average-rating performance) (get tasks-completed performance)) completion-rating)
                                  (+ (get tasks-completed performance) u1))
            })
        )
        
        (ok true)
    )
)

(define-public (update-availability (new-status (string-ascii 20)))
    (let 
        (
            (volunteer-info (unwrap! (map-get? volunteers tx-sender) ERR-VOLUNTEER-NOT-FOUND))
        )
        (map-set volunteers tx-sender
            (merge volunteer-info {
                availability-status: new-status
            })
        )
        
        (ok true)
    )
)


;; title: volunteer-deployment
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

