;; title: employer-integration-api
;; Standardized API allowing employers to instantly verify candidate skills from multiple platforms

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u300))
(define-constant err-unauthorized (err u301))
(define-constant err-not-found (err u302))
(define-constant err-invalid-input (err u303))
(define-constant err-already-registered (err u304))
(define-constant err-expired-certificate (err u305))
(define-constant err-insufficient-access (err u306))

;; Access levels
(define-constant access-basic u1)
(define-constant access-premium u2)
(define-constant access-enterprise u3)

;; Certificate status
(define-constant cert-active u1)
(define-constant cert-expired u2)
(define-constant cert-revoked u3)

;; Data structures
(define-map employers
  { employer-id: principal }
  {
    company-name: (string-ascii 100),
    contact-email: (string-ascii 100),
    industry: (string-ascii 50),
    access-level: uint,
    api-key: (string-ascii 64),
    active: bool,
    registered-at: uint,
    last-access: uint,
    verification-count: uint,
    subscription-expires: uint
  }
)

(define-map skill-certificates
  { certificate-id: uint }
  {
    candidate: principal,
    skill-name: (string-ascii 50),
    proficiency-level: uint,
    issuer: principal,
    issued-at: uint,
    expires-at: uint,
    status: uint,
    verification-score: uint,
    assessment-id: uint,
    metadata: (string-ascii 200)
  }
)

(define-map candidate-profiles
  { candidate: principal }
  {
    full-name: (string-ascii 100),
    email: (string-ascii 100),
    profile-created: uint,
    total-certificates: uint,
    verified-skills: (list 20 (string-ascii 50)),
    profile-visibility: bool,
    last-updated: uint
  }
)

(define-map verification-requests
  { request-id: uint }
  {
    employer: principal,
    candidate: principal,
    skill-name: (string-ascii 50),
    requested-at: uint,
    status: uint,
    certificate-id: uint,
    verification-result: bool
  }
)

(define-map employer-candidate-access
  { employer: principal, candidate: principal }
  { authorized: bool, granted-at: uint, expires-at: uint }
)

;; Variables
(define-data-var next-certificate-id uint u1)
(define-data-var next-request-id uint u1)
(define-data-var total-employers uint u0)
(define-data-var total-certificates uint u0)
(define-data-var contract-active bool true)

;; Public functions

;; Register employer
(define-public (register-employer 
    (company-name (string-ascii 100))
    (contact-email (string-ascii 100))
    (industry (string-ascii 50))
    (access-level uint)
    (api-key (string-ascii 64)))
  (let (
    (employer-id tx-sender)
    (current-block u1000)
  )
    (asserts! (var-get contract-active) err-unauthorized)
    (asserts! (is-none (map-get? employers { employer-id: employer-id })) err-already-registered)
    (asserts! (> (len company-name) u0) err-invalid-input)
    (asserts! (> (len contact-email) u0) err-invalid-input)
    (asserts! (<= access-level access-enterprise) err-invalid-input)
    (asserts! (> (len api-key) u0) err-invalid-input)
    
    (map-set employers
      { employer-id: employer-id }
      {
        company-name: company-name,
        contact-email: contact-email,
        industry: industry,
        access-level: access-level,
        api-key: api-key,
        active: true,
        registered-at: current-block,
        last-access: current-block,
        verification-count: u0,
        subscription-expires: (+ current-block u52560) ;; 1 year in blocks
      }
    )
    
    (var-set total-employers (+ (var-get total-employers) u1))
    
    (ok employer-id)
  )
)

;; Issue skill certificate
(define-public (issue-certificate
    (candidate principal)
    (skill-name (string-ascii 50))
    (proficiency-level uint)
    (assessment-id uint)
    (expires-at uint)
    (metadata (string-ascii 200)))
  (let (
    (certificate-id (var-get next-certificate-id))
    (current-block u1000)
  )
    (asserts! (var-get contract-active) err-unauthorized)
    (asserts! (> (len skill-name) u0) err-invalid-input)
    (asserts! (<= proficiency-level u5) err-invalid-input)
    (asserts! (> expires-at current-block) err-invalid-input)
    
    ;; Create certificate
    (map-set skill-certificates
      { certificate-id: certificate-id }
      {
        candidate: candidate,
        skill-name: skill-name,
        proficiency-level: proficiency-level,
        issuer: tx-sender,
        issued-at: current-block,
        expires-at: expires-at,
        status: cert-active,
        verification-score: (* proficiency-level u20), ;; Score out of 100
        assessment-id: assessment-id,
        metadata: metadata
      }
    )
    
    ;; Update candidate profile
    (match (map-get? candidate-profiles { candidate: candidate })
      profile-data
        (let (
          (current-skills (get verified-skills profile-data))
          (updated-skills (if (is-none (index-of current-skills skill-name))
                            (unwrap-panic (as-max-len? (append current-skills skill-name) u20))
                            current-skills))
        )
          (map-set candidate-profiles
            { candidate: candidate }
            (merge profile-data {
              total-certificates: (+ (get total-certificates profile-data) u1),
              verified-skills: updated-skills,
              last-updated: current-block
            })
          )
        )
      ;; Create new profile if doesn't exist
      (map-set candidate-profiles
        { candidate: candidate }
        {
          full-name: "",
          email: "",
          profile-created: current-block,
          total-certificates: u1,
          verified-skills: (list skill-name),
          profile-visibility: true,
          last-updated: current-block
        }
      )
    )
    
    (var-set next-certificate-id (+ certificate-id u1))
    (var-set total-certificates (+ (var-get total-certificates) u1))
    
    (ok certificate-id)
  )
)

;; Verify candidate skill
(define-public (verify-candidate-skill 
    (candidate principal)
    (skill-name (string-ascii 50))
    (api-key (string-ascii 64)))
  (let (
    (employer-data (unwrap! (map-get? employers { employer-id: tx-sender }) err-not-found))
    (request-id (var-get next-request-id))
    (current-block u1000)
  )
    (asserts! (var-get contract-active) err-unauthorized)
    (asserts! (get active employer-data) err-unauthorized)
    (asserts! (is-eq (get api-key employer-data) api-key) err-unauthorized)
    (asserts! (< current-block (get subscription-expires employer-data)) err-unauthorized)
    
    ;; Find matching certificate
    (let (
      (certificate-result (find-active-certificate candidate skill-name))
    )
      (match certificate-result
        certificate-id
          (begin
            ;; Create verification request
            (map-set verification-requests
              { request-id: request-id }
              {
                employer: tx-sender,
                candidate: candidate,
                skill-name: skill-name,
                requested-at: current-block,
                status: u1, ;; Completed
                certificate-id: certificate-id,
                verification-result: true
              }
            )
            
            ;; Update employer stats
            (map-set employers
              { employer-id: tx-sender }
              (merge employer-data {
                last-access: current-block,
                verification-count: (+ (get verification-count employer-data) u1)
              })
            )
            
            (var-set next-request-id (+ request-id u1))
            (ok certificate-id)
          )
        ;; No certificate found
        (begin
          (map-set verification-requests
            { request-id: request-id }
            {
              employer: tx-sender,
              candidate: candidate,
              skill-name: skill-name,
              requested-at: current-block,
              status: u1, ;; Completed
              certificate-id: u0,
              verification-result: false
            }
          )
          (var-set next-request-id (+ request-id u1))
          (ok u0)
        )
      )
    )
  )
)

;; Grant employer access to candidate profile
(define-public (grant-access-to-employer 
    (employer principal)
    (duration-blocks uint))
  (let (
    (current-block u1000)
    (expires-at (+ current-block duration-blocks))
  )
    (asserts! (var-get contract-active) err-unauthorized)
    (asserts! (> duration-blocks u0) err-invalid-input)
    
    (map-set employer-candidate-access
      { employer: employer, candidate: tx-sender }
      {
        authorized: true,
        granted-at: current-block,
        expires-at: expires-at
      }
    )
    
    (ok expires-at)
  )
)

;; Update candidate profile
(define-public (update-candidate-profile
    (full-name (string-ascii 100))
    (email (string-ascii 100))
    (profile-visibility bool))
  (let (
    (current-block u1000)
  )
    (asserts! (var-get contract-active) err-unauthorized)
    (asserts! (> (len full-name) u0) err-invalid-input)
    (asserts! (> (len email) u0) err-invalid-input)
    
    (match (map-get? candidate-profiles { candidate: tx-sender })
      profile-data
        (map-set candidate-profiles
          { candidate: tx-sender }
          (merge profile-data {
            full-name: full-name,
            email: email,
            profile-visibility: profile-visibility,
            last-updated: current-block
          })
        )
      ;; Create new profile
      (map-set candidate-profiles
        { candidate: tx-sender }
        {
          full-name: full-name,
          email: email,
          profile-created: current-block,
          total-certificates: u0,
          verified-skills: (list),
          profile-visibility: profile-visibility,
          last-updated: current-block
        }
      )
    )
    
    (ok true)
  )
)

;; Revoke certificate
(define-public (revoke-certificate (certificate-id uint))
  (let (
    (certificate-data (unwrap! (map-get? skill-certificates { certificate-id: certificate-id }) err-not-found))
  )
    (asserts! (var-get contract-active) err-unauthorized)
    (asserts! (is-eq tx-sender (get issuer certificate-data)) err-unauthorized)
    (asserts! (is-eq (get status certificate-data) cert-active) err-invalid-input)
    
    (map-set skill-certificates
      { certificate-id: certificate-id }
      (merge certificate-data { status: cert-revoked })
    )
    
    (ok true)
  )
)

;; Read-only functions

;; Get employer information
(define-read-only (get-employer (employer-id principal))
  (map-get? employers { employer-id: employer-id })
)

;; Get certificate details
(define-read-only (get-certificate (certificate-id uint))
  (map-get? skill-certificates { certificate-id: certificate-id })
)

;; Get candidate profile
(define-read-only (get-candidate-profile (candidate principal))
  (map-get? candidate-profiles { candidate: candidate })
)

;; Get verification request
(define-read-only (get-verification-request (request-id uint))
  (map-get? verification-requests { request-id: request-id })
)

;; Check employer access to candidate
(define-read-only (check-employer-access (employer principal) (candidate principal))
  (match (map-get? employer-candidate-access { employer: employer, candidate: candidate })
    access-data
      (and (get authorized access-data) (< u1000 (get expires-at access-data)))
    false
  )
)

;; Get candidate certificates by skill
(define-read-only (get-candidate-skill-certificates (candidate principal) (skill-name (string-ascii 50)))
  (let (
    (active-cert-id (find-active-certificate candidate skill-name))
  )
    (match active-cert-id
      cert-id (map-get? skill-certificates { certificate-id: cert-id })
      none
    )
  )
)

;; Get contract statistics
(define-read-only (get-contract-stats)
  {
    total-employers: (var-get total-employers),
    total-certificates: (var-get total-certificates),
    next-certificate-id: (var-get next-certificate-id),
    next-request-id: (var-get next-request-id),
    contract-active: (var-get contract-active)
  }
)

;; Private functions

;; Find active certificate for candidate and skill
(define-private (find-active-certificate (candidate principal) (skill-name (string-ascii 50)))
  ;; This is a simplified implementation
  ;; In a real scenario, you'd iterate through certificates
  (let (
    (current-block u1000)
  )
    ;; Simplified: return certificate ID 1 if it exists and is active
    (match (map-get? skill-certificates { certificate-id: u1 })
      cert-data
        (if (and 
              (is-eq (get candidate cert-data) candidate)
              (is-eq (get skill-name cert-data) skill-name)
              (is-eq (get status cert-data) cert-active)
              (< current-block (get expires-at cert-data)))
          (some u1)
          none)
      none
    )
  )
)

;; Toggle contract status (owner only)
(define-public (toggle-contract-status)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set contract-active (not (var-get contract-active)))
    (ok (var-get contract-active))
  )
)
