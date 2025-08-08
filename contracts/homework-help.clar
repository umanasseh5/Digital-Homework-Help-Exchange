;; Digital Homework Help Exchange
;; A comprehensive student tutoring coordination system with subject matching,
;; rating systems, and session scheduling

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_NOT_FOUND (err u101))
(define-constant ERR_ALREADY_EXISTS (err u102))
(define-constant ERR_INVALID_SESSION (err u103))
(define-constant ERR_SESSION_NOT_ACTIVE (err u104))
(define-constant ERR_INSUFFICIENT_PAYMENT (err u105))
(define-constant ERR_INVALID_RATING (err u106))
(define-constant ERR_SELF_HELP_REQUEST (err u107))
(define-constant ERR_SESSION_ALREADY_COMPLETED (err u108))

;; Data Variables
(define-data-var next-request-id uint u1)
(define-data-var next-session-id uint u1)
(define-data-var platform-fee-percentage uint u5) ;; 5% platform fee

;; Subject Categories (using uint for efficient storage)
(define-constant SUBJECT_MATH u1)
(define-constant SUBJECT_SCIENCE u2)
(define-constant SUBJECT_ENGLISH u3)
(define-constant SUBJECT_HISTORY u4)
(define-constant SUBJECT_COMPUTER_SCIENCE u5)
(define-constant SUBJECT_LANGUAGES u6)
(define-constant SUBJECT_OTHER u99)

;; Session Status
(define-constant STATUS_PENDING u1)
(define-constant STATUS_ACTIVE u2)
(define-constant STATUS_COMPLETED u3)
(define-constant STATUS_CANCELLED u4)

;; Data Maps

;; Help Requests
(define-map help-requests uint {
    student: principal,
    subject: uint,
    topic: (string-ascii 100),
    description: (string-ascii 500),
    difficulty-level: uint, ;; 1-5 scale
    offered-payment: uint,
    deadline: uint, ;; block height
    status: uint,
    created-at: uint
})

;; Tutor Profiles
(define-map tutor-profiles principal {
    subjects: (list 10 uint),
    hourly-rate: uint,
    total-sessions: uint,
    total-rating-points: uint,
    rating-count: uint,
    is-active: bool,
    bio: (string-ascii 300)
})

;; Tutoring Sessions
(define-map tutoring-sessions uint {
    request-id: uint,
    student: principal,
    tutor: principal,
    subject: uint,
    scheduled-start: uint, ;; block height
    scheduled-duration: uint, ;; in blocks (~10 min per block)
    payment-amount: uint,
    status: uint,
    created-at: uint,
    completed-at: (optional uint)
})

;; Session Ratings (separate map for ratings)
(define-map session-ratings uint {
    session-id: uint,
    student-rating: (optional uint), ;; 1-5 stars
    tutor-rating: (optional uint), ;; 1-5 stars
    student-feedback: (optional (string-ascii 200)),
    tutor-feedback: (optional (string-ascii 200))
})

;; Subject Expertise Tracking
(define-map subject-tutors uint (list 50 principal))

;; Payment Escrow
(define-map session-escrow uint uint)

;; Public Functions

;; Create a help request
(define-public (create-help-request
    (subject uint)
    (topic (string-ascii 100))
    (description (string-ascii 500))
    (difficulty-level uint)
    (offered-payment uint)
    (deadline uint))
    (let ((request-id (var-get next-request-id)))
        (asserts! (and (>= difficulty-level u1) (<= difficulty-level u5)) (err u400))
        (asserts! (> offered-payment u0) (err u401))
        (asserts! (> deadline stacks-block-height) (err u402))
        (asserts! (is-valid-subject subject) (err u403))

        (map-set help-requests request-id {
            student: tx-sender,
            subject: subject,
            topic: topic,
            description: description,
            difficulty-level: difficulty-level,
            offered-payment: offered-payment,
            deadline: deadline,
            status: STATUS_PENDING,
            created-at: stacks-block-height
        })

        (var-set next-request-id (+ request-id u1))
        (ok request-id)))

;; Register as a tutor
(define-public (register-tutor
    (subjects (list 10 uint))
    (hourly-rate uint)
    (bio (string-ascii 300)))
    (begin
        (asserts! (> hourly-rate u0) (err u500))
        (asserts! (> (len subjects) u0) (err u501))
        (asserts! (all-valid-subjects subjects) (err u502))

        (map-set tutor-profiles tx-sender {
            subjects: subjects,
            hourly-rate: hourly-rate,
            total-sessions: u0,
            total-rating-points: u0,
            rating-count: u0,
            is-active: true,
            bio: bio
        })

        ;; Add tutor to subject-specific lists
        (map add-tutor-to-subject subjects)
        (ok true)))

;; Accept a help request and create a session
(define-public (accept-help-request
    (request-id uint)
    (scheduled-start uint)
    (duration uint))
    (let ((request-opt (map-get? help-requests request-id))
          (session-id (var-get next-session-id)))
        (asserts! (is-some request-opt) ERR_NOT_FOUND)
        (let ((request (unwrap-panic request-opt)))
            (asserts! (not (is-eq (get student request) tx-sender)) ERR_SELF_HELP_REQUEST)
            (asserts! (is-eq (get status request) STATUS_PENDING) ERR_INVALID_SESSION)
            (asserts! (> scheduled-start stacks-block-height) (err u600))
            (asserts! (and (>= duration u1) (<= duration u20)) (err u601)) ;; 10min to 3.3hrs
            (asserts! (is-tutor-qualified tx-sender (get subject request)) (err u602))

            ;; Create session
            (map-set tutoring-sessions session-id {
                request-id: request-id,
                student: (get student request),
                tutor: tx-sender,
                subject: (get subject request),
                scheduled-start: scheduled-start,
                scheduled-duration: duration,
                payment-amount: (get offered-payment request),
                status: STATUS_ACTIVE,
                created-at: stacks-block-height,
                completed-at: none
            })

            ;; Update request status
            (map-set help-requests request-id
                (merge request {status: STATUS_ACTIVE}))

            ;; Set up payment escrow
            (map-set session-escrow session-id (get offered-payment request))

            (var-set next-session-id (+ session-id u1))
            (ok session-id))))

;; Complete a session (can be called by either student or tutor)
(define-public (complete-session (session-id uint))
    (let ((session-opt (map-get? tutoring-sessions session-id)))
        (asserts! (is-some session-opt) ERR_NOT_FOUND)
        (let ((session (unwrap-panic session-opt)))
            (asserts! (or (is-eq tx-sender (get student session))
                         (is-eq tx-sender (get tutor session))) ERR_UNAUTHORIZED)
            (asserts! (is-eq (get status session) STATUS_ACTIVE) ERR_SESSION_NOT_ACTIVE)
            (asserts! (is-none (get completed-at session)) ERR_SESSION_ALREADY_COMPLETED)

            ;; Update session
            (map-set tutoring-sessions session-id
                (merge session {
                    status: STATUS_COMPLETED,
                    completed-at: (some stacks-block-height)
                }))

            ;; Process payment
            (process-session-payment session-id (get payment-amount session) (get tutor session))

            ;; Update tutor stats
            (update-tutor-session-count (get tutor session))

            (ok true))))

;; Rate a completed session
(define-public (rate-session
    (session-id uint)
    (rating uint)
    (feedback (string-ascii 200)))
    (let ((session-opt (map-get? tutoring-sessions session-id)))
        (asserts! (is-some session-opt) ERR_NOT_FOUND)
        (let ((session (unwrap-panic session-opt))
              (existing-rating-opt (map-get? session-ratings session-id)))
            (asserts! (is-eq (get status session) STATUS_COMPLETED) (err u700))
            (asserts! (and (>= rating u1) (<= rating u5)) ERR_INVALID_RATING)
            (asserts! (or (is-eq tx-sender (get student session))
                         (is-eq tx-sender (get tutor session))) ERR_UNAUTHORIZED)

            (let ((is-student (is-eq tx-sender (get student session)))
                  (current-rating (default-to {
                      session-id: session-id,
                      student-rating: none,
                      tutor-rating: none,
                      student-feedback: none,
                      tutor-feedback: none
                  } existing-rating-opt)))

                (if is-student
                    ;; Student rating tutor
                    (begin
                        (map-set session-ratings session-id
                            (merge current-rating {
                                student-rating: (some rating),
                                student-feedback: (some feedback)
                            }))
                        (update-tutor-rating (get tutor session) rating))
                    ;; Tutor rating student (for completion tracking)
                    (map-set session-ratings session-id
                        (merge current-rating {
                            tutor-rating: (some rating),
                            tutor-feedback: (some feedback)
                        })))

                (ok true)))))

;; Update tutor availability
(define-public (update-tutor-status (is-active bool))
    (let ((profile-opt (map-get? tutor-profiles tx-sender)))
        (asserts! (is-some profile-opt) ERR_NOT_FOUND)
        (let ((profile (unwrap-panic profile-opt)))
            (map-set tutor-profiles tx-sender
                (merge profile {is-active: is-active}))
            (ok true))))

;; Cancel a session (before it starts)
(define-public (cancel-session (session-id uint))
    (let ((session-opt (map-get? tutoring-sessions session-id)))
        (asserts! (is-some session-opt) ERR_NOT_FOUND)
        (let ((session (unwrap-panic session-opt)))
            (asserts! (or (is-eq tx-sender (get student session))
                         (is-eq tx-sender (get tutor session))) ERR_UNAUTHORIZED)
            (asserts! (is-eq (get status session) STATUS_ACTIVE) ERR_SESSION_NOT_ACTIVE)
            (asserts! (> (get scheduled-start session) stacks-block-height) (err u800))

            ;; Update session status
            (map-set tutoring-sessions session-id
                (merge session {status: STATUS_CANCELLED}))

            ;; Return escrowed payment to student
            (map-delete session-escrow session-id)

            (ok true))))

;; Read-only Functions

;; Get help request details
(define-read-only (get-help-request (request-id uint))
    (map-get? help-requests request-id))

;; Get tutor profile
(define-read-only (get-tutor-profile (tutor principal))
    (map-get? tutor-profiles tutor))

;; Get session details
(define-read-only (get-session (session-id uint))
    (map-get? tutoring-sessions session-id))

;; Get session rating
(define-read-only (get-session-rating (session-id uint))
    (map-get? session-ratings session-id))

;; Get tutor average rating
(define-read-only (get-tutor-rating (tutor principal))
    (match (map-get? tutor-profiles tutor)
        profile (if (> (get rating-count profile) u0)
                   (some (/ (get total-rating-points profile) (get rating-count profile)))
                   none)
        none))

;; Find tutors by subject
(define-read-only (get-tutors-by-subject (subject uint))
    (default-to (list) (map-get? subject-tutors subject)))

;; Check if a subject is valid
(define-read-only (is-valid-subject (subject uint))
    (or (is-eq subject SUBJECT_MATH)
        (is-eq subject SUBJECT_SCIENCE)
        (is-eq subject SUBJECT_ENGLISH)
        (is-eq subject SUBJECT_HISTORY)
        (is-eq subject SUBJECT_COMPUTER_SCIENCE)
        (is-eq subject SUBJECT_LANGUAGES)
        (is-eq subject SUBJECT_OTHER)))

;; Private Functions

;; Check if tutor is qualified for a subject
(define-private (is-tutor-qualified (tutor principal) (subject uint))
    (match (map-get? tutor-profiles tutor)
        profile (and (get is-active profile)
                    (is-some (index-of (get subjects profile) subject)))
        false))

;; Validate all subjects in a list
(define-private (all-valid-subjects (subjects (list 10 uint)))
    (is-eq (len subjects)
           (len (filter is-valid-subject subjects))))

;; Update subject-tutor mapping
(define-private (add-tutor-to-subject (subject uint))
    (let ((current-tutors (default-to (list) (map-get? subject-tutors subject))))
        (if (is-none (index-of current-tutors tx-sender))
            (map-set subject-tutors subject (unwrap-panic (as-max-len? (append current-tutors tx-sender) u50)))
            true)))

;; Process payment for completed session
(define-private (process-session-payment (session-id uint) (amount uint) (tutor principal))
    (let ((platform-fee (/ (* amount (var-get platform-fee-percentage)) u100))
          (tutor-payment (- amount platform-fee)))
        ;; In a real implementation, this would transfer STX tokens
        ;; For now, we just remove from escrow
        (map-delete session-escrow session-id)
        true))

;; Update tutor session count
(define-private (update-tutor-session-count (tutor principal))
    (match (map-get? tutor-profiles tutor)
        profile (map-set tutor-profiles tutor
                    (merge profile {total-sessions: (+ (get total-sessions profile) u1)}))
        false))

;; Update tutor rating
(define-private (update-tutor-rating (tutor principal) (rating uint))
    (match (map-get? tutor-profiles tutor)
        profile (map-set tutor-profiles tutor
                    (merge profile {
                        total-rating-points: (+ (get total-rating-points profile) rating),
                        rating-count: (+ (get rating-count profile) u1)
                    }))
        false))

;; Admin Functions (only contract owner)

;; Update platform fee
(define-public (set-platform-fee (new-fee uint))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (<= new-fee u20) (err u900)) ;; Max 20%
        (var-set platform-fee-percentage new-fee)
        (ok true)))

;; Emergency pause (in a real system, this would disable core functions)
(define-public (emergency-pause)
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        ;; Implementation would set a paused state
        (ok true)))

;; Initialize contract (called once)
(define-public (initialize)
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        ;; Contract initialization logic
        (ok true)))
