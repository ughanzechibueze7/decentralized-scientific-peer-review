;; Peer Review Coordinator Contract
;; Match papers with qualified peer reviewers, manage review timelines, track review quality,
;; ensure reviewer anonymity, and maintain scientific publication standards

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u300))
(define-constant ERR_NOT_FOUND (err u301))
(define-constant ERR_ALREADY_EXISTS (err u302))
(define-constant ERR_INVALID_STATUS (err u303))
(define-constant ERR_INSUFFICIENT_REVIEWERS (err u304))
(define-constant ERR_REVIEW_DEADLINE_PASSED (err u305))
(define-constant ERR_INVALID_SCORE (err u306))
(define-constant ERR_CONFLICT_OF_INTEREST (err u307))

;; Review status types
(define-constant STATUS_SUBMITTED u1)
(define-constant STATUS_UNDER_REVIEW u2)
(define-constant STATUS_REVIEWED u3)
(define-constant STATUS_ACCEPTED u4)
(define-constant STATUS_REJECTED u5)
(define-constant STATUS_REVISION_REQUIRED u6)

;; Review types
(define-constant REVIEW_TYPE_SINGLE_BLIND u1)
(define-constant REVIEW_TYPE_DOUBLE_BLIND u2)
(define-constant REVIEW_TYPE_OPEN u3)

;; Quality thresholds
(define-constant MIN_REVIEW_SCORE u1)
(define-constant MAX_REVIEW_SCORE u10)
(define-constant ACCEPTANCE_THRESHOLD u7)
(define-constant MIN_REVIEWERS u2)
(define-constant MAX_REVIEWERS u5)

;; Data Variables
(define-data-var manuscript-counter uint u0)
(define-data-var reviewer-counter uint u0)
(define-data-var review-counter uint u0)
(define-data-var journal-counter uint u0)

;; Manuscript submissions storage
(define-map manuscripts
    uint
    {
        author: principal,
        title: (string-ascii 200),
        abstract: (string-ascii 1000),
        keywords: (list 10 (string-ascii 50)),
        field-of-study: (string-ascii 100),
        manuscript-hash: (string-ascii 64),
        submission-date: uint,
        review-deadline: uint,
        status: uint,
        review-type: uint,
        required-reviewers: uint,
        assigned-reviewers: uint,
        journal-id: uint,
        revision-count: uint,
        final-score: uint,
        decision-date: uint,
        editor-notes: (string-ascii 500)
    }
)

;; Reviewer profiles and expertise
(define-map reviewers
    principal
    {
        name: (string-ascii 100),
        affiliation: (string-ascii 150),
        orcid: (string-ascii 50),
        expertise-areas: (list 15 (string-ascii 50)),
        h-index: uint,
        total-reviews: uint,
        completed-reviews: uint,
        average-review-time: uint,
        quality-score: uint,
        availability: bool,
        last-active: uint,
        preferred-anonymity: uint,
        conflict-institutions: (list 10 (string-ascii 100)),
        languages: (list 5 (string-ascii 20))
    }
)

;; Review assignments and tracking
(define-map review-assignments
    { manuscript-id: uint, reviewer: principal }
    {
        assigned-date: uint,
        due-date: uint,
        status: uint,
        reminder-count: uint,
        accepted-assignment: bool,
        review-submitted: bool,
        review-quality: uint,
        time-to-complete: uint,
        anonymity-level: uint,
        conflict-declared: bool
    }
)

;; Individual reviews with detailed feedback
(define-map reviews
    uint
    {
        manuscript-id: uint,
        reviewer: principal,
        review-date: uint,
        overall-score: uint,
        originality-score: uint,
        methodology-score: uint,
        clarity-score: uint,
        significance-score: uint,
        recommendation: uint,
        public-comments: (string-ascii 2000),
        private-comments: (string-ascii 1000),
        reviewer-confidence: uint,
        estimated-review-time: uint,
        suggested-reviewers: (list 3 (string-ascii 100)),
        flagged-issues: (list 5 (string-ascii 100))
    }
)

;; Journal and publication venue management
(define-map journals
    uint
    {
        name: (string-ascii 100),
        editor: principal,
        impact-factor: uint,
        review-standards: (string-ascii 300),
        fields-of-interest: (list 10 (string-ascii 50)),
        review-timeline: uint,
        acceptance-rate: uint,
        open-access: bool,
        peer-review-model: uint,
        submission-guidelines: (string-ascii 500),
        active: bool
    }
)

;; Conflict of interest tracking
(define-map conflicts-of-interest
    { manuscript-id: uint, reviewer: principal }
    {
        conflict-type: uint,
        description: (string-ascii 200),
        severity: uint,
        reported-by: principal,
        reported-date: uint,
        resolved: bool,
        resolution-notes: (string-ascii 300)
    }
)

;; Editorial decisions and workflow
(define-map editorial-decisions
    uint
    {
        manuscript-id: uint,
        editor: principal,
        decision: uint,
        decision-date: uint,
        rationale: (string-ascii 1000),
        reviewer-scores: (list 5 uint),
        revision-requirements: (string-ascii 800),
        appeal-allowed: bool,
        publication-priority: uint
    }
)

;; Reviewer expertise matching
(define-map expertise-matching
    { field: (string-ascii 50), reviewer: principal }
    {
        proficiency-level: uint,
        years-experience: uint,
        publications-count: uint,
        recent-activity: uint,
        peer-endorsements: uint,
        self-assessment: uint
    }
)

;; Public Functions

;; Submit manuscript for peer review
(define-public (submit-manuscript
    (title (string-ascii 200))
    (abstract (string-ascii 1000))
    (keywords (list 10 (string-ascii 50)))
    (field-of-study (string-ascii 100))
    (manuscript-hash (string-ascii 64))
    (journal-id uint)
    (review-type uint)
    (required-reviewers uint)
)
    (let
        (
            (manuscript-id (+ (var-get manuscript-counter) u1))
            (journal-data (unwrap! (map-get? journals journal-id) ERR_NOT_FOUND))
            (deadline (+ stacks-block-height (get review-timeline journal-data)))
        )
        (asserts! (and (>= review-type REVIEW_TYPE_SINGLE_BLIND) (<= review-type REVIEW_TYPE_OPEN)) ERR_INVALID_STATUS)
        (asserts! (and (>= required-reviewers MIN_REVIEWERS) (<= required-reviewers MAX_REVIEWERS)) ERR_INSUFFICIENT_REVIEWERS)
        
        (map-set manuscripts manuscript-id
            {
                author: tx-sender,
                title: title,
                abstract: abstract,
                keywords: keywords,
                field-of-study: field-of-study,
                manuscript-hash: manuscript-hash,
                submission-date: stacks-block-height,
                review-deadline: deadline,
                status: STATUS_SUBMITTED,
                review-type: review-type,
                required-reviewers: required-reviewers,
                assigned-reviewers: u0,
                journal-id: journal-id,
                revision-count: u0,
                final-score: u0,
                decision-date: u0,
                editor-notes: ""
            }
        )
        
        (var-set manuscript-counter manuscript-id)
        (ok manuscript-id)
    )
)

;; Register as peer reviewer
(define-public (register-reviewer
    (name (string-ascii 100))
    (affiliation (string-ascii 150))
    (orcid (string-ascii 50))
    (expertise-areas (list 15 (string-ascii 50)))
    (h-index uint)
    (preferred-anonymity uint)
    (conflict-institutions (list 10 (string-ascii 100)))
    (languages (list 5 (string-ascii 20)))
)
    (begin
        (map-set reviewers tx-sender
            {
                name: name,
                affiliation: affiliation,
                orcid: orcid,
                expertise-areas: expertise-areas,
                h-index: h-index,
                total-reviews: u0,
                completed-reviews: u0,
                average-review-time: u0,
                quality-score: u5,
                availability: true,
                last-active: stacks-block-height,
                preferred-anonymity: preferred-anonymity,
                conflict-institutions: conflict-institutions,
                languages: languages
            }
        )
        
        (var-set reviewer-counter (+ (var-get reviewer-counter) u1))
        (ok true)
    )
)

;; Assign reviewer to manuscript
(define-public (assign-reviewer (manuscript-id uint) (reviewer principal))
    (let
        (
            (manuscript-data (unwrap! (map-get? manuscripts manuscript-id) ERR_NOT_FOUND))
            (reviewer-data (unwrap! (map-get? reviewers reviewer) ERR_NOT_FOUND))
        )
        (asserts! (is-eq (get status manuscript-data) STATUS_SUBMITTED) ERR_INVALID_STATUS)
        (asserts! (get availability reviewer-data) ERR_UNAUTHORIZED)
        (asserts! (< (get assigned-reviewers manuscript-data) (get required-reviewers manuscript-data)) ERR_INSUFFICIENT_REVIEWERS)
        
        ;; Check for conflicts of interest
        (asserts! (not (has-conflict-of-interest manuscript-id reviewer)) ERR_CONFLICT_OF_INTEREST)
        
        ;; Create review assignment
        (map-set review-assignments { manuscript-id: manuscript-id, reviewer: reviewer }
            {
                assigned-date: stacks-block-height,
                due-date: (get review-deadline manuscript-data),
                status: STATUS_UNDER_REVIEW,
                reminder-count: u0,
                accepted-assignment: false,
                review-submitted: false,
                review-quality: u0,
                time-to-complete: u0,
                anonymity-level: (get review-type manuscript-data),
                conflict-declared: false
            }
        )
        
        ;; Update manuscript assigned reviewers count
        (map-set manuscripts manuscript-id
            (merge manuscript-data {
                assigned-reviewers: (+ (get assigned-reviewers manuscript-data) u1),
                status: (if (>= (+ (get assigned-reviewers manuscript-data) u1) (get required-reviewers manuscript-data))
                           STATUS_UNDER_REVIEW
                           STATUS_SUBMITTED)
            })
        )
        
        (ok true)
    )
)

;; Submit peer review
(define-public (submit-review
    (manuscript-id uint)
    (overall-score uint)
    (originality-score uint)
    (methodology-score uint)
    (clarity-score uint)
    (significance-score uint)
    (recommendation uint)
    (public-comments (string-ascii 2000))
    (private-comments (string-ascii 1000))
    (reviewer-confidence uint)
)
    (let
        (
            (review-id (+ (var-get review-counter) u1))
            (assignment (unwrap! (map-get? review-assignments { manuscript-id: manuscript-id, reviewer: tx-sender }) ERR_NOT_FOUND))
            (manuscript-data (unwrap! (map-get? manuscripts manuscript-id) ERR_NOT_FOUND))
        )
        (asserts! (and (>= overall-score MIN_REVIEW_SCORE) (<= overall-score MAX_REVIEW_SCORE)) ERR_INVALID_SCORE)
        (asserts! (not (get review-submitted assignment)) ERR_ALREADY_EXISTS)
        (asserts! (<= stacks-block-height (get due-date assignment)) ERR_REVIEW_DEADLINE_PASSED)
        
        ;; Create review record
        (map-set reviews review-id
            {
                manuscript-id: manuscript-id,
                reviewer: tx-sender,
                review-date: stacks-block-height,
                overall-score: overall-score,
                originality-score: originality-score,
                methodology-score: methodology-score,
                clarity-score: clarity-score,
                significance-score: significance-score,
                recommendation: recommendation,
                public-comments: public-comments,
                private-comments: private-comments,
                reviewer-confidence: reviewer-confidence,
                estimated-review-time: (- stacks-block-height (get assigned-date assignment)),
                suggested-reviewers: (list),
                flagged-issues: (list)
            }
        )
        
        ;; Update assignment status
        (map-set review-assignments { manuscript-id: manuscript-id, reviewer: tx-sender }
            (merge assignment {
                review-submitted: true,
                time-to-complete: (- stacks-block-height (get assigned-date assignment))
            })
        )
        
        ;; Update reviewer statistics
        (try! (update-reviewer-stats tx-sender))
        
        (var-set review-counter review-id)
        (ok review-id)
    )
)

;; Create journal/publication venue
(define-public (create-journal
    (name (string-ascii 100))
    (impact-factor uint)
    (review-standards (string-ascii 300))
    (fields-of-interest (list 10 (string-ascii 50)))
    (review-timeline uint)
    (peer-review-model uint)
    (submission-guidelines (string-ascii 500))
)
    (let
        (
            (journal-id (+ (var-get journal-counter) u1))
        )
        (map-set journals journal-id
            {
                name: name,
                editor: tx-sender,
                impact-factor: impact-factor,
                review-standards: review-standards,
                fields-of-interest: fields-of-interest,
                review-timeline: review-timeline,
                acceptance-rate: u0,
                open-access: true,
                peer-review-model: peer-review-model,
                submission-guidelines: submission-guidelines,
                active: true
            }
        )
        
        (var-set journal-counter journal-id)
        (ok journal-id)
    )
)

;; Make editorial decision
(define-public (make-editorial-decision
    (manuscript-id uint)
    (decision uint)
    (rationale (string-ascii 1000))
    (revision-requirements (string-ascii 800))
)
    (let
        (
            (manuscript-data (unwrap! (map-get? manuscripts manuscript-id) ERR_NOT_FOUND))
            (journal-data (unwrap! (map-get? journals (get journal-id manuscript-data)) ERR_NOT_FOUND))
        )
        (asserts! (is-eq tx-sender (get editor journal-data)) ERR_UNAUTHORIZED)
        (asserts! (is-eq (get status manuscript-data) STATUS_REVIEWED) ERR_INVALID_STATUS)
        
        ;; Record editorial decision
        (map-set editorial-decisions manuscript-id
            {
                manuscript-id: manuscript-id,
                editor: tx-sender,
                decision: decision,
                decision-date: stacks-block-height,
                rationale: rationale,
                reviewer-scores: (list),
                revision-requirements: revision-requirements,
                appeal-allowed: true,
                publication-priority: u5
            }
        )
        
        ;; Update manuscript status
        (map-set manuscripts manuscript-id
            (merge manuscript-data {
                status: decision,
                decision-date: stacks-block-height
            })
        )
        
        (ok true)
    )
)

;; Report conflict of interest
(define-public (report-conflict
    (manuscript-id uint)
    (reviewer principal)
    (conflict-type uint)
    (description (string-ascii 200))
    (severity uint)
)
    (begin
        (map-set conflicts-of-interest { manuscript-id: manuscript-id, reviewer: reviewer }
            {
                conflict-type: conflict-type,
                description: description,
                severity: severity,
                reported-by: tx-sender,
                reported-date: stacks-block-height,
                resolved: false,
                resolution-notes: ""
            }
        )
        
        (ok true)
    )
)

;; Update reviewer availability
(define-public (update-availability (available bool))
    (let
        (
            (reviewer-data (unwrap! (map-get? reviewers tx-sender) ERR_NOT_FOUND))
        )
        (map-set reviewers tx-sender
            (merge reviewer-data {
                availability: available,
                last-active: stacks-block-height
            })
        )
        (ok true)
    )
)

;; Read-only Functions

;; Get manuscript details
(define-read-only (get-manuscript (manuscript-id uint))
    (map-get? manuscripts manuscript-id)
)

;; Get reviewer profile
(define-read-only (get-reviewer (reviewer-address principal))
    (map-get? reviewers reviewer-address)
)

;; Get review assignment
(define-read-only (get-assignment (manuscript-id uint) (reviewer principal))
    (map-get? review-assignments { manuscript-id: manuscript-id, reviewer: reviewer })
)

;; Get review details
(define-read-only (get-review (review-id uint))
    (map-get? reviews review-id)
)

;; Get journal information
(define-read-only (get-journal (journal-id uint))
    (map-get? journals journal-id)
)

;; Get editorial decision
(define-read-only (get-editorial-decision (manuscript-id uint))
    (map-get? editorial-decisions manuscript-id)
)

;; Get conflict of interest report
(define-read-only (get-conflict (manuscript-id uint) (reviewer principal))
    (map-get? conflicts-of-interest { manuscript-id: manuscript-id, reviewer: reviewer })
)

;; Get manuscript counter
(define-read-only (get-manuscript-count)
    (var-get manuscript-counter)
)

;; Get reviewer counter
(define-read-only (get-reviewer-count)
    (var-get reviewer-counter)
)

;; Check if reviewer is available
(define-read-only (is-reviewer-available (reviewer-address principal))
    (match (map-get? reviewers reviewer-address)
        reviewer-data (get availability reviewer-data)
        false
    )
)

;; Private Functions

;; Check for conflicts of interest
(define-private (has-conflict-of-interest (manuscript-id uint) (reviewer principal))
    ;; Simplified conflict checking - in real implementation would check institutions, collaborations, etc.
    (is-some (map-get? conflicts-of-interest { manuscript-id: manuscript-id, reviewer: reviewer }))
)

;; Update reviewer statistics
(define-private (update-reviewer-stats (reviewer principal))
    (let
        (
            (reviewer-data (unwrap! (map-get? reviewers reviewer) ERR_NOT_FOUND))
            (new-completed (+ (get completed-reviews reviewer-data) u1))
        )
        (map-set reviewers reviewer
            (merge reviewer-data {
                completed-reviews: new-completed,
                total-reviews: (+ (get total-reviews reviewer-data) u1),
                last-active: stacks-block-height
            })
        )
        (ok true)
    )
)

;; title: peer-review-coordinator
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

