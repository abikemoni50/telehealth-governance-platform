;; Telehealth Platform Provider Network Management and Credentialing Contract
;; Manages healthcare provider registration, credentialing, and network participation

;; Constants for error handling
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-PROVIDER-NOT-FOUND (err u101))
(define-constant ERR-CREDENTIAL-NOT-FOUND (err u102))
(define-constant ERR-INVALID-LICENSE (err u103))
(define-constant ERR-EXPIRED-CREDENTIAL (err u104))
(define-constant ERR-PROVIDER-EXISTS (err u105))
(define-constant ERR-INSUFFICIENT-RATING (err u106))
(define-constant ERR-INVALID-SPECIALIZATION (err u107))
(define-constant ERR-NETWORK-SUSPENDED (err u108))

;; Contract deployer as platform administrator
(define-constant PLATFORM-ADMIN tx-sender)

;; Healthcare provider profiles with comprehensive information
(define-map provider-profiles
  { provider-id: uint }
  {
    name: (string-ascii 100),
    license-number: (string-ascii 50),
    medical-degree: (string-ascii 100),
    primary-specialization: (string-ascii 50),
    secondary-specializations: (list 5 (string-ascii 50)),
    years-of-experience: uint,
    board-certifications: (list 10 (string-ascii 50)),
    registration-date: uint,
    license-expiry: uint,
    current-status: (string-ascii 20),
    network-tier: (string-ascii 20),
    is-verified: bool,
    contact-info: (string-ascii 200)
  }
)

;; Credential verification and management
(define-map provider-credentials
  { credential-id: uint }
  {
    provider-id: uint,
    credential-type: (string-ascii 50),
    issuing-institution: (string-ascii 100),
    credential-number: (string-ascii 50),
    issue-date: uint,
    expiry-date: uint,
    verification-status: (string-ascii 20),
    verification-date: uint,
    verifier-id: (string-ascii 50),
    renewal-required: bool,
    credential-level: (string-ascii 30)
  }
)

;; Performance metrics and quality scoring
(define-map provider-performance
  { provider-id: uint }
  {
    total-consultations: uint,
    patient-satisfaction-score: uint,
    response-time-average: uint,
    completion-rate: uint,
    quality-rating: uint,
    peer-review-score: uint,
    continuing-education-hours: uint,
    last-performance-review: uint,
    improvement-areas: (list 5 (string-ascii 50)),
    commendations: (list 5 (string-ascii 100))
  }
)

;; Network participation and status tracking
(define-map network-participation
  { provider-id: uint }
  {
    join-date: uint,
    participation-level: (string-ascii 30),
    availability-hours: uint,
    preferred-consultation-types: (list 10 (string-ascii 50)),
    accepted-insurance-plans: (list 20 (string-ascii 50)),
    consultation-fee-range: { min: uint, max: uint },
    geographical-coverage: (list 10 (string-ascii 50)),
    technology-platforms: (list 5 (string-ascii 30)),
    suspension-history: uint,
    last-activity: uint
  }
)

;; Specialization and competency verification
(define-map specialization-competencies
  { competency-id: uint }
  {
    provider-id: uint,
    specialization: (string-ascii 50),
    competency-level: (string-ascii 20),
    assessment-date: uint,
    assessor-id: (string-ascii 50),
    competency-score: uint,
    required-training-hours: uint,
    completed-training-hours: uint,
    certification-status: (string-ascii 20),
    next-assessment-due: uint,
    skill-areas: (list 10 (string-ascii 50))
  }
)

;; Compliance and regulatory tracking
(define-map compliance-records
  { compliance-id: uint }
  {
    provider-id: uint,
    regulatory-body: (string-ascii 100),
    compliance-type: (string-ascii 50),
    compliance-status: (string-ascii 20),
    last-audit-date: uint,
    next-audit-due: uint,
    violations-count: uint,
    corrective-actions: (string-ascii 500),
    compliance-score: uint,
    documentation-complete: bool
  }
)

;; Auto-incrementing IDs for various entities
(define-data-var next-provider-id uint u1)
(define-data-var next-credential-id uint u1)
(define-data-var next-competency-id uint u1)
(define-data-var next-compliance-id uint u1)

;; Authorized credentialing personnel
(define-map authorized-credentialers principal bool)

;; Platform governance parameters
(define-data-var min-quality-rating uint u75)
(define-data-var max-suspension-count uint u3)
(define-data-var credential-renewal-notice-period uint u2160) ;; ~30 days in blocks

;; Initialize contract with admin authorization
(map-set authorized-credentialers PLATFORM-ADMIN true)

;; Authorization check for credentialing operations
(define-private (is-authorized-credentialer (user principal))
  (default-to false (map-get? authorized-credentialers user))
)

;; Add authorized credentialing personnel (admin only)
(define-public (add-credentialer (credentialer principal))
  (begin
    (asserts! (is-eq tx-sender PLATFORM-ADMIN) ERR-NOT-AUTHORIZED)
    (ok (map-set authorized-credentialers credentialer true))
  )
)

;; Register new healthcare provider
(define-public (register-provider
    (name (string-ascii 100))
    (license-number (string-ascii 50))
    (medical-degree (string-ascii 100))
    (primary-specialization (string-ascii 50))
    (years-of-experience uint)
    (license-expiry uint)
    (contact-info (string-ascii 200)))
  (begin
    (asserts! (is-authorized-credentialer tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (> license-expiry block-height) ERR-EXPIRED-CREDENTIAL)
    (let ((provider-id (var-get next-provider-id)))
      (map-set provider-profiles
        { provider-id: provider-id }
        {
          name: name,
          license-number: license-number,
          medical-degree: medical-degree,
          primary-specialization: primary-specialization,
          secondary-specializations: (list),
          years-of-experience: years-of-experience,
          board-certifications: (list),
          registration-date: block-height,
          license-expiry: license-expiry,
          current-status: "pending-verification",
          network-tier: "basic",
          is-verified: false,
          contact-info: contact-info
        }
      )
      (var-set next-provider-id (+ provider-id u1))
      (ok provider-id)
    )
  )
)

;; Add provider credential
(define-public (add-provider-credential
    (provider-id uint)
    (credential-type (string-ascii 50))
    (issuing-institution (string-ascii 100))
    (credential-number (string-ascii 50))
    (issue-date uint)
    (expiry-date uint)
    (credential-level (string-ascii 30)))
  (begin
    (asserts! (is-authorized-credentialer tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-some (map-get? provider-profiles { provider-id: provider-id })) ERR-PROVIDER-NOT-FOUND)
    (asserts! (> expiry-date block-height) ERR-EXPIRED-CREDENTIAL)
    (let ((credential-id (var-get next-credential-id)))
      (map-set provider-credentials
        { credential-id: credential-id }
        {
          provider-id: provider-id,
          credential-type: credential-type,
          issuing-institution: issuing-institution,
          credential-number: credential-number,
          issue-date: issue-date,
          expiry-date: expiry-date,
          verification-status: "pending",
          verification-date: u0,
          verifier-id: "",
          renewal-required: false,
          credential-level: credential-level
        }
      )
      (var-set next-credential-id (+ credential-id u1))
      (ok credential-id)
    )
  )
)

;; Update provider performance metrics
(define-public (update-provider-performance
    (provider-id uint)
    (total-consultations uint)
    (patient-satisfaction-score uint)
    (response-time-average uint)
    (completion-rate uint)
    (continuing-education-hours uint))
  (begin
    (asserts! (is-authorized-credentialer tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-some (map-get? provider-profiles { provider-id: provider-id })) ERR-PROVIDER-NOT-FOUND)
    (asserts! (and (<= patient-satisfaction-score u100) (<= completion-rate u100)) ERR-INVALID-LICENSE)
    (let 
      (
        (quality-rating (/ (+ patient-satisfaction-score completion-rate) u2))
        (peer-review-score u85) ;; Default peer review score
      )
      (map-set provider-performance
        { provider-id: provider-id }
        {
          total-consultations: total-consultations,
          patient-satisfaction-score: patient-satisfaction-score,
          response-time-average: response-time-average,
          completion-rate: completion-rate,
          quality-rating: quality-rating,
          peer-review-score: peer-review-score,
          continuing-education-hours: continuing-education-hours,
          last-performance-review: block-height,
          improvement-areas: (list),
          commendations: (list)
        }
      )
      (ok true)
    )
  )
)

;; Set network participation details
(define-public (set-network-participation
    (provider-id uint)
    (participation-level (string-ascii 30))
    (availability-hours uint)
    (consultation-fee-min uint)
    (consultation-fee-max uint))
  (begin
    (asserts! (is-authorized-credentialer tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-some (map-get? provider-profiles { provider-id: provider-id })) ERR-PROVIDER-NOT-FOUND)
    (asserts! (<= consultation-fee-min consultation-fee-max) ERR-INVALID-LICENSE)
    (map-set network-participation
      { provider-id: provider-id }
      {
        join-date: block-height,
        participation-level: participation-level,
        availability-hours: availability-hours,
        preferred-consultation-types: (list),
        accepted-insurance-plans: (list),
        consultation-fee-range: { min: consultation-fee-min, max: consultation-fee-max },
        geographical-coverage: (list),
        technology-platforms: (list),
        suspension-history: u0,
        last-activity: block-height
      }
    )
    (ok true)
  )
)

;; Add specialization competency assessment
(define-public (add-specialization-competency
    (provider-id uint)
    (specialization (string-ascii 50))
    (competency-level (string-ascii 20))
    (assessor-id (string-ascii 50))
    (competency-score uint)
    (required-training-hours uint))
  (begin
    (asserts! (is-authorized-credentialer tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-some (map-get? provider-profiles { provider-id: provider-id })) ERR-PROVIDER-NOT-FOUND)
    (asserts! (<= competency-score u100) ERR-INVALID-LICENSE)
    (let ((competency-id (var-get next-competency-id)))
      (map-set specialization-competencies
        { competency-id: competency-id }
        {
          provider-id: provider-id,
          specialization: specialization,
          competency-level: competency-level,
          assessment-date: block-height,
          assessor-id: assessor-id,
          competency-score: competency-score,
          required-training-hours: required-training-hours,
          completed-training-hours: u0,
          certification-status: "active",
          next-assessment-due: (+ block-height u26280), ;; ~1 year
          skill-areas: (list)
        }
      )
      (var-set next-competency-id (+ competency-id u1))
      (ok competency-id)
    )
  )
)

;; Update provider verification status
(define-public (update-provider-status
    (provider-id uint)
    (new-status (string-ascii 20))
    (network-tier (string-ascii 20)))
  (begin
    (asserts! (is-authorized-credentialer tx-sender) ERR-NOT-AUTHORIZED)
    (match (map-get? provider-profiles { provider-id: provider-id })
      provider-data
      (let ((verification-status (if (is-eq new-status "verified") true false)))
        (map-set provider-profiles
          { provider-id: provider-id }
          (merge provider-data {
            current-status: new-status,
            network-tier: network-tier,
            is-verified: verification-status
          })
        )
        (ok true)
      )
      ERR-PROVIDER-NOT-FOUND
    )
  )
)

;; Record compliance audit
(define-public (record-compliance-audit
    (provider-id uint)
    (regulatory-body (string-ascii 100))
    (compliance-type (string-ascii 50))
    (compliance-status (string-ascii 20))
    (compliance-score uint)
    (violations-count uint))
  (begin
    (asserts! (is-authorized-credentialer tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-some (map-get? provider-profiles { provider-id: provider-id })) ERR-PROVIDER-NOT-FOUND)
    (asserts! (<= compliance-score u100) ERR-INVALID-LICENSE)
    (let ((compliance-id (var-get next-compliance-id)))
      (map-set compliance-records
        { compliance-id: compliance-id }
        {
          provider-id: provider-id,
          regulatory-body: regulatory-body,
          compliance-type: compliance-type,
          compliance-status: compliance-status,
          last-audit-date: block-height,
          next-audit-due: (+ block-height u26280), ;; ~1 year
          violations-count: violations-count,
          corrective-actions: "",
          compliance-score: compliance-score,
          documentation-complete: true
        }
      )
      (var-set next-compliance-id (+ compliance-id u1))
      (ok compliance-id)
    )
  )
)

;; Read-only functions for data retrieval
(define-read-only (get-provider-profile (provider-id uint))
  (map-get? provider-profiles { provider-id: provider-id })
)

(define-read-only (get-provider-credentials (credential-id uint))
  (map-get? provider-credentials { credential-id: credential-id })
)

(define-read-only (get-provider-performance (provider-id uint))
  (map-get? provider-performance { provider-id: provider-id })
)

(define-read-only (get-network-participation (provider-id uint))
  (map-get? network-participation { provider-id: provider-id })
)

(define-read-only (get-specialization-competency (competency-id uint))
  (map-get? specialization-competencies { competency-id: competency-id })
)

(define-read-only (get-compliance-record (compliance-id uint))
  (map-get? compliance-records { compliance-id: compliance-id })
)

;; Check if provider credentials are expiring soon
(define-read-only (check-credential-expiry (credential-id uint))
  (match (map-get? provider-credentials { credential-id: credential-id })
    credential-data
    (let 
      (
        (expiry-date (get expiry-date credential-data))
        (warning-threshold (+ block-height (var-get credential-renewal-notice-period)))
      )
      {
        expires-soon: (< expiry-date warning-threshold),
        days-until-expiry: (if (> expiry-date block-height) (- expiry-date block-height) u0),
        is-expired: (< expiry-date block-height)
      }
    )
    { expires-soon: false, days-until-expiry: u0, is-expired: true }
  )
)

;; Calculate provider network eligibility score
(define-read-only (calculate-network-eligibility (provider-id uint))
  (let 
    (
      (performance-data (map-get? provider-performance { provider-id: provider-id }))
      (compliance-data (map-get? compliance-records { compliance-id: u1 })) ;; Simplified lookup
      (profile-data (map-get? provider-profiles { provider-id: provider-id }))
    )
    (match performance-data
      perf-data
      (let 
        (
          (quality-score (get quality-rating perf-data))
          (completion-rate (get completion-rate perf-data))
          (satisfaction-score (get patient-satisfaction-score perf-data))
          (overall-score (/ (+ quality-score completion-rate satisfaction-score) u3))
        )
        {
          eligible: (>= overall-score (var-get min-quality-rating)),
          overall-score: overall-score,
          quality-rating: quality-score,
          meets-minimum: (>= overall-score (var-get min-quality-rating))
        }
      )
      {
        eligible: false,
        overall-score: u0,
        quality-rating: u0,
        meets-minimum: false
      }
    )
  )
)
