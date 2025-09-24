;; title: practical-assessment-system
;; Decentralized testing platform with real-world project submissions and peer review mechanisms

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u200))
(define-constant err-unauthorized (err u201))
(define-constant err-not-found (err u202))
(define-constant err-invalid-input (err u203))
(define-constant err-assessment-closed (err u204))
(define-constant err-already-submitted (err u205))
(define-constant err-invalid-score (err u206))
(define-constant err-insufficient-reviewers (err u207))

;; Assessment status constants
(define-constant status-draft u0)
(define-constant status-active u1)
(define-constant status-closed u2)
(define-constant status-completed u3)

;; Data structures
(define-map assessments
  { assessment-id: uint }
  {
    title: (string-ascii 100),
    description: (string-ascii 500),
    skill-category: (string-ascii 50),
    creator: principal,
    difficulty-level: uint,
    max-score: uint,
    duration-hours: uint,
    status: uint,
    created-at: uint,
    deadline: uint,
    min-reviewers: uint,
    total-submissions: uint,
    reward-amount: uint
  }
)

(define-map submissions
  { submission-id: uint }
  {
    assessment-id: uint,
    candidate: principal,
    submission-data: (string-ascii 1000),
    project-url: (string-ascii 200),
    submitted-at: uint,
    total-score: uint,
    review-count: uint,
    status: uint,
    final-grade: (string-ascii 10)
  }
)

(define-map reviews
  { review-id: uint }
  {
    submission-id: uint,
    reviewer: principal,
    technical-score: uint,
    creativity-score: uint,
    completion-score: uint,
    overall-score: uint,
    feedback: (string-ascii 500),
    reviewed-at: uint,
    verified: bool
  }
)

(define-map candidate-submissions
  { candidate: principal, assessment-id: uint }
  { submission-id: uint }
)

(define-map reviewer-assignments
  { reviewer: principal, submission-id: uint }
  { assigned: bool, completed: bool }
)

;; Variables
(define-data-var next-assessment-id uint u1)
(define-data-var next-submission-id uint u1)
(define-data-var next-review-id uint u1)
(define-data-var total-assessments uint u0)
(define-data-var contract-active bool true)

;; Public functions

;; Create new assessment
(define-public (create-assessment 
    (title (string-ascii 100)) 
    (description (string-ascii 500))
    (skill-category (string-ascii 50))
    (difficulty-level uint)
    (max-score uint)
    (duration-hours uint)
    (deadline uint)
    (min-reviewers uint)
    (reward-amount uint))
  (let (
    (assessment-id (var-get next-assessment-id))
    (current-block u1000)
  )
    (asserts! (var-get contract-active) err-unauthorized)
    (asserts! (> (len title) u0) err-invalid-input)
    (asserts! (> (len description) u0) err-invalid-input)
    (asserts! (<= difficulty-level u5) err-invalid-input)
    (asserts! (> max-score u0) err-invalid-input)
    (asserts! (> duration-hours u0) err-invalid-input)
    (asserts! (> deadline current-block) err-invalid-input)
    (asserts! (>= min-reviewers u3) err-invalid-input)
    
    (map-set assessments
      { assessment-id: assessment-id }
      {
        title: title,
        description: description,
        skill-category: skill-category,
        creator: tx-sender,
        difficulty-level: difficulty-level,
        max-score: max-score,
        duration-hours: duration-hours,
        status: status-draft,
        created-at: current-block,
        deadline: deadline,
        min-reviewers: min-reviewers,
        total-submissions: u0,
        reward-amount: reward-amount
      }
    )
    
    (var-set next-assessment-id (+ assessment-id u1))
    (var-set total-assessments (+ (var-get total-assessments) u1))
    
    (ok assessment-id)
  )
)

;; Activate assessment
(define-public (activate-assessment (assessment-id uint))
  (let (
    (assessment-data (unwrap! (map-get? assessments { assessment-id: assessment-id }) err-not-found))
  )
    (asserts! (var-get contract-active) err-unauthorized)
    (asserts! (is-eq tx-sender (get creator assessment-data)) err-unauthorized)
    (asserts! (is-eq (get status assessment-data) status-draft) err-invalid-input)
    
    (map-set assessments
      { assessment-id: assessment-id }
      (merge assessment-data { status: status-active })
    )
    
    (ok true)
  )
)

;; Submit assessment solution
(define-public (submit-solution 
    (assessment-id uint) 
    (submission-data (string-ascii 1000))
    (project-url (string-ascii 200)))
  (let (
    (assessment-data (unwrap! (map-get? assessments { assessment-id: assessment-id }) err-not-found))
    (submission-id (var-get next-submission-id))
    (current-block u1000)
  )
    (asserts! (var-get contract-active) err-unauthorized)
    (asserts! (is-eq (get status assessment-data) status-active) err-assessment-closed)
    (asserts! (< current-block (get deadline assessment-data)) err-assessment-closed)
    (asserts! (is-none (map-get? candidate-submissions { candidate: tx-sender, assessment-id: assessment-id })) err-already-submitted)
    (asserts! (> (len submission-data) u0) err-invalid-input)
    
    ;; Create submission
    (map-set submissions
      { submission-id: submission-id }
      {
        assessment-id: assessment-id,
        candidate: tx-sender,
        submission-data: submission-data,
        project-url: project-url,
        submitted-at: current-block,
        total-score: u0,
        review-count: u0,
        status: status-active,
        final-grade: ""
      }
    )
    
    ;; Track candidate submission
    (map-set candidate-submissions
      { candidate: tx-sender, assessment-id: assessment-id }
      { submission-id: submission-id }
    )
    
    ;; Update assessment submission count
    (map-set assessments
      { assessment-id: assessment-id }
      (merge assessment-data { total-submissions: (+ (get total-submissions assessment-data) u1) })
    )
    
    (var-set next-submission-id (+ submission-id u1))
    
    (ok submission-id)
  )
)

;; Submit review for a submission
(define-public (submit-review 
    (submission-id uint)
    (technical-score uint)
    (creativity-score uint)
    (completion-score uint)
    (feedback (string-ascii 500)))
  (let (
    (submission-data (unwrap! (map-get? submissions { submission-id: submission-id }) err-not-found))
    (review-id (var-get next-review-id))
    (current-block u1000)
    (overall-score (/ (+ technical-score creativity-score completion-score) u3))
  )
    (asserts! (var-get contract-active) err-unauthorized)
    (asserts! (is-eq (get status submission-data) status-active) err-assessment-closed)
    (asserts! (not (is-eq tx-sender (get candidate submission-data))) err-unauthorized)
    (asserts! (<= technical-score u100) err-invalid-score)
    (asserts! (<= creativity-score u100) err-invalid-score)
    (asserts! (<= completion-score u100) err-invalid-score)
    
    ;; Create review
    (map-set reviews
      { review-id: review-id }
      {
        submission-id: submission-id,
        reviewer: tx-sender,
        technical-score: technical-score,
        creativity-score: creativity-score,
        completion-score: completion-score,
        overall-score: overall-score,
        feedback: feedback,
        reviewed-at: current-block,
        verified: false
      }
    )
    
    ;; Update submission with new review
    (let (
      (new-review-count (+ (get review-count submission-data) u1))
      (new-total-score (+ (get total-score submission-data) overall-score))
    )
      (map-set submissions
        { submission-id: submission-id }
        (merge submission-data {
          review-count: new-review-count,
          total-score: new-total-score
        })
      )
      
      ;; Check if enough reviews are collected
      (if (>= new-review-count u3) ;; Minimum 3 reviews
        (unwrap-panic (finalize-submission submission-id))
        true
      )
    )
    
    (var-set next-review-id (+ review-id u1))
    
    (ok review-id)
  )
)

;; Close assessment
(define-public (close-assessment (assessment-id uint))
  (let (
    (assessment-data (unwrap! (map-get? assessments { assessment-id: assessment-id }) err-not-found))
  )
    (asserts! (var-get contract-active) err-unauthorized)
    (asserts! (is-eq tx-sender (get creator assessment-data)) err-unauthorized)
    (asserts! (is-eq (get status assessment-data) status-active) err-invalid-input)
    
    (map-set assessments
      { assessment-id: assessment-id }
      (merge assessment-data { status: status-closed })
    )
    
    (ok true)
  )
)

;; Read-only functions

;; Get assessment details
(define-read-only (get-assessment (assessment-id uint))
  (map-get? assessments { assessment-id: assessment-id })
)

;; Get submission details
(define-read-only (get-submission (submission-id uint))
  (map-get? submissions { submission-id: submission-id })
)

;; Get review details
(define-read-only (get-review (review-id uint))
  (map-get? reviews { review-id: review-id })
)

;; Get candidate submission for assessment
(define-read-only (get-candidate-submission (candidate principal) (assessment-id uint))
  (map-get? candidate-submissions { candidate: candidate, assessment-id: assessment-id })
)

;; Calculate average score for submission
(define-read-only (get-average-score (submission-id uint))
  (match (map-get? submissions { submission-id: submission-id })
    submission-data
      (if (> (get review-count submission-data) u0)
        (ok (/ (get total-score submission-data) (get review-count submission-data)))
        (ok u0))
    err-not-found
  )
)

;; Get contract statistics
(define-read-only (get-contract-stats)
  {
    total-assessments: (var-get total-assessments),
    next-assessment-id: (var-get next-assessment-id),
    next-submission-id: (var-get next-submission-id),
    next-review-id: (var-get next-review-id),
    contract-active: (var-get contract-active)
  }
)

;; Private functions

;; Finalize submission when enough reviews are collected
(define-private (finalize-submission (submission-id uint))
  (let (
    (submission-data (unwrap! (map-get? submissions { submission-id: submission-id }) err-not-found))
    (average-score (/ (get total-score submission-data) (get review-count submission-data)))
    (grade (calculate-grade average-score))
  )
    (map-set submissions
      { submission-id: submission-id }
      (merge submission-data {
        status: status-completed,
        final-grade: grade
      })
    )
    
    (ok true)
  )
)

;; Calculate letter grade based on score
(define-private (calculate-grade (score uint))
  (if (>= score u90) "A+"
    (if (>= score u85) "A"
      (if (>= score u80) "A-"
        (if (>= score u75) "B+"
          (if (>= score u70) "B"
            (if (>= score u65) "B-"
              (if (>= score u60) "C+"
                (if (>= score u55) "C"
                  (if (>= score u50) "C-"
                    "F")))))))))
)

;; Toggle contract status (owner only)
(define-public (toggle-contract-status)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set contract-active (not (var-get contract-active)))
    (ok (var-get contract-active))
  )
)
