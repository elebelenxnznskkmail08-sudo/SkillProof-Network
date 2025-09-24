;; title: expert-validator-registry
;; Smart contract managing certified industry experts authorized to validate specific skills and competencies

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-unauthorized (err u101))
(define-constant err-already-registered (err u102))
(define-constant err-not-found (err u103))
(define-constant err-invalid-skill (err u104))
(define-constant err-insufficient-reputation (err u105))

;; Data structures
(define-map experts
  { expert-id: principal }
  {
    name: (string-ascii 100),
    email: (string-ascii 100),
    skills: (list 10 (string-ascii 50)),
    reputation-score: uint,
    certifications: (list 20 (string-ascii 100)),
    active: bool,
    registered-at: uint,
    validated-assessments: uint
  }
)

(define-map skill-domains
  { skill-name: (string-ascii 50) }
  {
    description: (string-ascii 200),
    min-reputation-required: uint,
    expert-count: uint,
    active: bool
  }
)

(define-map expert-skills
  { expert-id: principal, skill-name: (string-ascii 50) }
  {
    certified: bool,
    expertise-level: uint,
    certification-date: uint,
    endorsements: uint
  }
)

;; Variables
(define-data-var total-experts uint u0)
(define-data-var total-skills uint u0)
(define-data-var contract-active bool true)

;; Public functions

;; Register new expert
(define-public (register-expert (name (string-ascii 100)) (email (string-ascii 100)) (initial-skills (list 10 (string-ascii 50))))
  (let (
    (expert-id tx-sender)
    (current-block u1000)
  )
    (asserts! (var-get contract-active) err-unauthorized)
    (asserts! (is-none (map-get? experts { expert-id: expert-id })) err-already-registered)
    (asserts! (> (len name) u0) err-invalid-skill)
    (asserts! (> (len email) u0) err-invalid-skill)
    
    ;; Store expert information
    (map-set experts 
      { expert-id: expert-id }
      {
        name: name,
        email: email,
        skills: initial-skills,
        reputation-score: u10,
        certifications: (list),
        active: true,
        registered-at: current-block,
        validated-assessments: u0
      }
    )
    
    ;; Update total count
    (var-set total-experts (+ (var-get total-experts) u1))
    
    (ok expert-id)
  )
)

;; Add skill domain
(define-public (add-skill-domain (skill-name (string-ascii 50)) (description (string-ascii 200)) (min-reputation uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (var-get contract-active) err-unauthorized)
    (asserts! (is-none (map-get? skill-domains { skill-name: skill-name })) err-already-registered)
    
    (map-set skill-domains
      { skill-name: skill-name }
      {
        description: description,
        min-reputation-required: min-reputation,
        expert-count: u0,
        active: true
      }
    )
    
    (var-set total-skills (+ (var-get total-skills) u1))
    (ok skill-name)
  )
)

;; Certify expert for skill
(define-public (certify-expert-skill (expert-id principal) (skill-name (string-ascii 50)) (expertise-level uint))
  (let (
    (expert-data (unwrap! (map-get? experts { expert-id: expert-id }) err-not-found))
    (skill-data (unwrap! (map-get? skill-domains { skill-name: skill-name }) err-not-found))
    (current-block u1000)
  )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (var-get contract-active) err-unauthorized)
    (asserts! (get active expert-data) err-unauthorized)
    (asserts! (get active skill-data) err-unauthorized)
    (asserts! (>= (get reputation-score expert-data) (get min-reputation-required skill-data)) err-insufficient-reputation)
    (asserts! (<= expertise-level u5) err-invalid-skill)
    
    ;; Set expert skill certification
    (map-set expert-skills
      { expert-id: expert-id, skill-name: skill-name }
      {
        certified: true,
        expertise-level: expertise-level,
        certification-date: current-block,
        endorsements: u0
      }
    )
    
    ;; Update skill domain expert count
    (map-set skill-domains
      { skill-name: skill-name }
      (merge skill-data { expert-count: (+ (get expert-count skill-data) u1) })
    )
    
    (ok true)
  )
)

;; Update expert reputation
(define-public (update-reputation (expert-id principal) (score-change int) (assessment-completed bool))
  (let (
    (expert-data (unwrap! (map-get? experts { expert-id: expert-id }) err-not-found))
    (current-reputation (get reputation-score expert-data))
    (new-reputation (if (>= score-change 0) 
                      (+ current-reputation (to-uint score-change))
                      (if (>= current-reputation (to-uint (* score-change -1)))
                        (- current-reputation (to-uint (* score-change -1)))
                        u0)))
  )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (var-get contract-active) err-unauthorized)
    (asserts! (get active expert-data) err-unauthorized)
    
    (map-set experts
      { expert-id: expert-id }
      (merge expert-data {
        reputation-score: new-reputation,
        validated-assessments: (if assessment-completed
                                 (+ (get validated-assessments expert-data) u1)
                                 (get validated-assessments expert-data))
      })
    )
    
    (ok new-reputation)
  )
)

;; Endorse expert skill
(define-public (endorse-expert-skill (expert-id principal) (skill-name (string-ascii 50)))
  (let (
    (skill-cert (unwrap! (map-get? expert-skills { expert-id: expert-id, skill-name: skill-name }) err-not-found))
    (endorser-data (unwrap! (map-get? experts { expert-id: tx-sender }) err-not-found))
  )
    (asserts! (var-get contract-active) err-unauthorized)
    (asserts! (get active endorser-data) err-unauthorized)
    (asserts! (get certified skill-cert) err-unauthorized)
    (asserts! (>= (get reputation-score endorser-data) u50) err-insufficient-reputation)
    
    (map-set expert-skills
      { expert-id: expert-id, skill-name: skill-name }
      (merge skill-cert { endorsements: (+ (get endorsements skill-cert) u1) })
    )
    
    (ok (+ (get endorsements skill-cert) u1))
  )
)

;; Read-only functions

;; Get expert information
(define-read-only (get-expert (expert-id principal))
  (map-get? experts { expert-id: expert-id })
)

;; Get skill domain information
(define-read-only (get-skill-domain (skill-name (string-ascii 50)))
  (map-get? skill-domains { skill-name: skill-name })
)

;; Get expert skill certification
(define-read-only (get-expert-skill (expert-id principal) (skill-name (string-ascii 50)))
  (map-get? expert-skills { expert-id: expert-id, skill-name: skill-name })
)

;; Check if expert is certified for skill
(define-read-only (is-expert-certified (expert-id principal) (skill-name (string-ascii 50)))
  (match (map-get? expert-skills { expert-id: expert-id, skill-name: skill-name })
    skill-cert (get certified skill-cert)
    false
  )
)

;; Get contract statistics
(define-read-only (get-contract-stats)
  {
    total-experts: (var-get total-experts),
    total-skills: (var-get total-skills),
    contract-active: (var-get contract-active),
    contract-owner: contract-owner
  }
)

;; Private functions


;; Toggle contract active status (owner only)
(define-public (toggle-contract-status)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set contract-active (not (var-get contract-active)))
    (ok (var-get contract-active))
  )
)
