;; Support Coordinator Contract
;; Manages peer support sessions, matching, and reward distribution for MindDAO

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u200))
(define-constant err-not-found (err u201))
(define-constant err-unauthorized (err u202))
(define-constant err-invalid-amount (err u203))
(define-constant err-session-not-active (err u204))
(define-constant err-already-exists (err u205))
(define-constant err-invalid-parameters (err u206))
(define-constant err-session-completed (err u207))
(define-constant err-insufficient-balance (err u208))
(define-constant err-crisis-priority (err u209))
(define-constant err-matching-failed (err u210))
(define-constant err-session-expired (err u211))
(define-constant err-provider-unavailable (err u212))

;; Session status constants
(define-constant session-status-pending u0)
(define-constant session-status-matched u1)
(define-constant session-status-active u2)
(define-constant session-status-completed u3)
(define-constant session-status-cancelled u4)
(define-constant session-status-crisis u5)

;; Session types
(define-constant session-type-regular u0)
(define-constant session-type-crisis u1)
(define-constant session-type-group u2)
(define-constant session-type-peer-check u3)

;; Priority levels for matching
(define-constant priority-low u0)
(define-constant priority-medium u1)
(define-constant priority-high u2)
(define-constant priority-crisis u3)

;; Reward amounts for different activities
(define-constant reward-session-completion u10)
(define-constant reward-crisis-intervention u25)
(define-constant reward-feedback-helpful u5)
(define-constant reward-first-time-provider u15)

;; Data Variables
(define-data-var next-session-id uint u1)
(define-data-var next-request-id uint u1)
(define-data-var total-sessions uint u0)
(define-data-var total-crisis-interventions uint u0)
(define-data-var total-rewards-distributed uint u0)
(define-data-var platform-fee-rate uint u5) ;; 5% platform fee on rewards
(define-data-var session-timeout-blocks uint u720) ;; ~5 days timeout
(define-data-var crisis-response-time-limit uint u72) ;; ~30 minutes for crisis response
(define-data-var min-provider-reputation uint u75) ;; Minimum reputation to provide support

;; Data Maps
;; Support requests from community members seeking help
(define-map support-requests
  uint ;; request-id
  {
    requester: uint, ;; member-id from community-registry
    request-type: uint, ;; session type
    priority-level: uint,
    topic-areas: (list 5 uint), ;; Support group types from community-registry
    description: (string-ascii 300),
    preferred-provider-type: uint, ;; Verification level preference
    anonymous-mode: bool,
    crisis-indicators: (list 5 (string-ascii 50)),
    request-date: uint,
    expiry-date: uint,
    status: uint,
    matched-provider: (optional uint),
    session-id: (optional uint)
  }
)

;; Support sessions between providers and seekers
(define-map support-sessions
  uint ;; session-id
  {
    request-id: uint,
    provider: uint, ;; member-id
    seeker: uint, ;; member-id
    session-type: uint,
    start-time: uint,
    end-time: (optional uint),
    duration-blocks: uint,
    status: uint,
    crisis-level: uint, ;; 0-3 scale
    provider-notes: (string-ascii 500),
    outcome-summary: (string-ascii 300),
    follow-up-needed: bool,
    referral-provided: bool,
    provider-rating: (optional uint), ;; 1-5 rating from seeker
    seeker-feedback: (string-ascii 200)
  }
)

;; Provider availability and scheduling
(define-map provider-availability
  uint ;; member-id
  {
    is-available: bool,
    expertise-areas: (list 10 uint), ;; Support group types
    max-concurrent-sessions: uint,
    current-session-count: uint,
    preferred-session-types: (list 4 uint),
    crisis-trained: bool,
    availability-hours: (list 24 bool), ;; 24-hour availability bitmap
    timezone-offset: int, ;; UTC offset in hours
    last-updated: uint,
    total-sessions-provided: uint,
    average-rating: uint, ;; 1-5 scale * 100 for precision
    crisis-interventions: uint
  }
)

;; Matching algorithm preferences and history
(define-map matching-preferences
  uint ;; member-id (seeker)
  {
    preferred-provider-gender: (optional (string-ascii 20)),
    preferred-provider-age-range: (optional (string-ascii 20)),
    language-preferences: (list 5 (string-ascii 10)),
    cultural-preferences: (list 3 (string-ascii 50)),
    communication-style: (string-ascii 50),
    trigger-warnings: (list 10 (string-ascii 50)),
    previous-providers: (list 20 uint), ;; Avoid repeated matching
    successful-matches: (list 10 uint), ;; Prefer similar providers
    matching-score-threshold: uint ;; Minimum compatibility score
  }
)

;; Token reward system for community participation
(define-map member-reward-balances
  uint ;; member-id
  uint ;; token balance
)

;; Reward transaction history
(define-map reward-transactions
  uint ;; transaction-id
  {
    recipient: uint, ;; member-id
    amount: uint,
    reward-type: (string-ascii 50),
    related-session: (optional uint),
    transaction-date: uint,
    description: (string-ascii 100)
  }
)

(define-data-var next-transaction-id uint u1)

;; Crisis intervention tracking
(define-map crisis-interventions
  uint ;; intervention-id
  {
    session-id: uint,
    crisis-level: uint, ;; 1-3 severity
    intervention-type: (string-ascii 50),
    provider-actions: (list 5 (string-ascii 100)),
    professional-referral: bool,
    emergency-services: bool,
    follow-up-scheduled: bool,
    intervention-date: uint,
    outcome: (string-ascii 300)
  }
)

(define-data-var next-intervention-id uint u1)

;; Session feedback and quality metrics
(define-map session-feedback
  uint ;; session-id
  {
    helpfulness-rating: uint, ;; 1-5 scale
    provider-empathy: uint, ;; 1-5 scale
    session-effectiveness: uint, ;; 1-5 scale
    would-recommend: bool,
    areas-for-improvement: (string-ascii 200),
    positive-highlights: (string-ascii 200),
    anonymous-feedback: bool,
    feedback-date: uint
  }
)

;; Private Functions

;; Calculate matching score between provider and request
(define-private (calculate-matching-score (provider-id uint) (request-id uint))
  (let (
    (provider-data (unwrap! (map-get? provider-availability provider-id) u0))
    (request-data (unwrap! (map-get? support-requests request-id) u0))
    (expertise-match (len (get expertise-areas provider-data))) ;; Simplified for now
    (availability-score (if (get is-available provider-data) u25 u0))
    (raw-experience (/ (get total-sessions-provided provider-data) u5))
    (experience-score (if (> raw-experience u25) u25 raw-experience)) ;; Manual min function
    (rating-score (/ (get average-rating provider-data) u20))
  )
    (+ (+ expertise-match availability-score) (+ experience-score rating-score))
  )
)

;; Helper function for topic matching
(define-private (match-topic (topic uint))
  ;; This would contain the actual matching logic
  ;; For simplicity, returning true
  true
)

;; Distribute rewards to session participants
(define-private (distribute-session-rewards (session-id uint) (provider-id uint) (base-amount uint))
  (match (map-get? support-sessions session-id)
    session-data
      (let (
        (provider-reward base-amount)
        (platform-fee (/ (* provider-reward (var-get platform-fee-rate)) u100))
        (net-reward (- provider-reward platform-fee))
        (current-balance (default-to u0 (map-get? member-reward-balances provider-id)))
        (transaction-id (var-get next-transaction-id))
      )
        ;; Update provider balance
        (map-set member-reward-balances provider-id (+ current-balance net-reward))
        
        ;; Record transaction
        (map-set reward-transactions transaction-id {
          recipient: provider-id,
          amount: net-reward,
          reward-type: "session_completion",
          related-session: (some session-id),
          transaction-date: burn-block-height,
          description: "Support session completion reward"
        })
        
        ;; Update global counters
        (var-set next-transaction-id (+ transaction-id u1))
        (var-set total-rewards-distributed (+ (var-get total-rewards-distributed) net-reward))
        
        net-reward
      )
    u0 ;; Return 0 if session not found
  )
)

;; Update provider statistics after session
(define-private (update-provider-stats (provider-id uint) (rating uint) (crisis-session bool))
  (match (map-get? provider-availability provider-id)
    provider-data
      (let (
        (sessions-count (get total-sessions-provided provider-data))
        (current-avg (get average-rating provider-data))
        (new-avg (if (is-eq sessions-count u0) 
                   (* rating u100)
                   (/ (+ (* current-avg sessions-count) (* rating u100)) (+ sessions-count u1))))
        (crisis-count (if crisis-session 
                        (+ (get crisis-interventions provider-data) u1)
                        (get crisis-interventions provider-data)))
      )
        (map-set provider-availability provider-id
          (merge provider-data {
            total-sessions-provided: (+ sessions-count u1),
            average-rating: new-avg,
            crisis-interventions: crisis-count,
            current-session-count: (- (get current-session-count provider-data) u1)
          })
        )
        true
      )
    false ;; Return false if provider not found
  )
)

;; Check if provider is available for new session
(define-private (is-provider-available (provider-id uint) (session-type uint))
  (let (
    (provider-data (map-get? provider-availability provider-id))
  )
    (match provider-data
      provider-info
        (and 
          (get is-available provider-info)
          (< (get current-session-count provider-info) (get max-concurrent-sessions provider-info))
          (or (not (is-eq session-type session-type-crisis))
              (get crisis-trained provider-info))
        )
      false
    )
  )
)

;; Public Functions

;; Register as support provider
(define-public (register-provider
  (expertise-areas (list 10 uint))
  (max-concurrent-sessions uint)
  (preferred-session-types (list 4 uint))
  (crisis-trained bool)
  (timezone-offset int)
)
  (let (
    (caller tx-sender)
    ;; In real implementation, would get member-id from community-registry contract
    ;; For demo, using a placeholder
    (member-id u1) ;; This would be derived from community registry lookup
  )
    ;; Validate parameters
    (asserts! (> max-concurrent-sessions u0) err-invalid-parameters)
    (asserts! (and (>= timezone-offset -12) (<= timezone-offset 14)) err-invalid-parameters)
    
    ;; Register provider availability
    (map-set provider-availability member-id {
      is-available: true,
      expertise-areas: expertise-areas,
      max-concurrent-sessions: max-concurrent-sessions,
      current-session-count: u0,
      preferred-session-types: preferred-session-types,
      crisis-trained: crisis-trained,
      availability-hours: (list true true true true true true true true true true true true true true true true true true true true true true true true),
      timezone-offset: timezone-offset,
      last-updated: burn-block-height,
      total-sessions-provided: u0,
      average-rating: u400, ;; Start with 4.0 rating
      crisis-interventions: u0
    })
    
    ;; Initialize reward balance
    (map-set member-reward-balances member-id u0)
    
    (ok true)
  )
)

;; Create support request
(define-public (create-support-request
  (request-type uint)
  (priority-level uint)
  (topic-areas (list 5 uint))
  (description (string-ascii 300))
  (preferred-provider-type uint)
  (anonymous-mode bool)
  (crisis-indicators (list 5 (string-ascii 50)))
)
  (let (
    (caller tx-sender)
    (request-id (var-get next-request-id))
    (member-id u2) ;; Placeholder for member-id lookup
    (expiry-blocks (if (is-eq priority-level priority-crisis)
                     (var-get crisis-response-time-limit)
                     (var-get session-timeout-blocks)))
  )
    ;; Validate parameters
    (asserts! (<= request-type session-type-peer-check) err-invalid-parameters)
    (asserts! (<= priority-level priority-crisis) err-invalid-parameters)
    
    ;; Create support request
    (map-set support-requests request-id {
      requester: member-id,
      request-type: request-type,
      priority-level: priority-level,
      topic-areas: topic-areas,
      description: description,
      preferred-provider-type: preferred-provider-type,
      anonymous-mode: anonymous-mode,
      crisis-indicators: crisis-indicators,
      request-date: burn-block-height,
      expiry-date: (+ burn-block-height expiry-blocks),
      status: session-status-pending,
      matched-provider: none,
      session-id: none
    })
    
    (var-set next-request-id (+ request-id u1))
    (ok request-id)
  )
)

;; Accept support request (by provider)
(define-public (accept-support-request (request-id uint))
  (let (
    (caller tx-sender)
    (provider-id u3) ;; Placeholder for member-id lookup
    (request-data (unwrap! (map-get? support-requests request-id) err-not-found))
    (session-id (var-get next-session-id))
  )
    ;; Validate request is still available
    (asserts! (is-eq (get status request-data) session-status-pending) err-invalid-parameters)
    (asserts! (< burn-block-height (get expiry-date request-data)) err-session-expired)
    
    ;; Check provider availability
    (asserts! (is-provider-available provider-id (get request-type request-data)) err-provider-unavailable)
    
    ;; Create support session
    (map-set support-sessions session-id {
      request-id: request-id,
      provider: provider-id,
      seeker: (get requester request-data),
      session-type: (get request-type request-data),
      start-time: burn-block-height,
      end-time: none,
      duration-blocks: u0,
      status: session-status-active,
      crisis-level: (if (is-eq (get priority-level request-data) priority-crisis) u2 u0),
      provider-notes: "",
      outcome-summary: "",
      follow-up-needed: false,
      referral-provided: false,
      provider-rating: none,
      seeker-feedback: ""
    })
    
    ;; Update request status
    (map-set support-requests request-id
      (merge request-data {
        status: session-status-matched,
        matched-provider: (some provider-id),
        session-id: (some session-id)
      })
    )
    
    ;; Update provider session count
    (let (
      (provider-data (unwrap! (map-get? provider-availability provider-id) err-not-found))
    )
      (map-set provider-availability provider-id
        (merge provider-data {
          current-session-count: (+ (get current-session-count provider-data) u1)
        })
      )
    )
    
    (var-set next-session-id (+ session-id u1))
    (var-set total-sessions (+ (var-get total-sessions) u1))
    
    (ok session-id)
  )
)

;; Complete support session
(define-public (complete-session
  (session-id uint)
  (provider-notes (string-ascii 500))
  (outcome-summary (string-ascii 300))
  (follow-up-needed bool)
  (referral-provided bool)
)
  (let (
    (caller tx-sender)
    (session-data (unwrap! (map-get? support-sessions session-id) err-not-found))
    (provider-id (get provider session-data))
    (duration (- burn-block-height (get start-time session-data)))
  )
    ;; Only provider can complete session
    ;; In real implementation, would verify provider identity
    (asserts! (is-eq (get status session-data) session-status-active) err-session-not-active)
    
    ;; Update session record
    (map-set support-sessions session-id
      (merge session-data {
        end-time: (some burn-block-height),
        duration-blocks: duration,
        status: session-status-completed,
        provider-notes: provider-notes,
        outcome-summary: outcome-summary,
        follow-up-needed: follow-up-needed,
        referral-provided: referral-provided
      })
    )
    
    ;; Award completion rewards
    (let (
      (base-reward (if (> (get crisis-level session-data) u0)
                     reward-crisis-intervention
                     reward-session-completion))
      (bonus-reward (if referral-provided u5 u0))
      (total-reward (+ base-reward bonus-reward))
      (reward-result (distribute-session-rewards session-id provider-id total-reward))
    )
      reward-result
    )
    
    ;; Track crisis intervention if applicable
    (let (
      (crisis-result (if (> (get crisis-level session-data) u0)
        (let (
          (intervention-id (var-get next-intervention-id))
        )
          (map-set crisis-interventions intervention-id {
            session-id: session-id,
            crisis-level: (get crisis-level session-data),
            intervention-type: "peer_support",
            provider-actions: (list "emotional_support" "resource_sharing" "active_listening" "safety_assessment" "referral_guidance"),
            professional-referral: referral-provided,
            emergency-services: false,
            follow-up-scheduled: follow-up-needed,
            intervention-date: burn-block-height,
            outcome: outcome-summary
          })
          (var-set next-intervention-id (+ intervention-id u1))
          (var-set total-crisis-interventions (+ (var-get total-crisis-interventions) u1))
          true
        )
        true
      ))
    )
      crisis-result
    )
    
    (ok true)
  )
)

;; Submit session feedback (by seeker)
(define-public (submit-session-feedback
  (session-id uint)
  (helpfulness-rating uint)
  (provider-empathy uint)
  (session-effectiveness uint)
  (would-recommend bool)
  (areas-for-improvement (string-ascii 200))
  (positive-highlights (string-ascii 200))
  (anonymous-feedback bool)
)
  (let (
    (caller tx-sender)
    (session-data (unwrap! (map-get? support-sessions session-id) err-not-found))
  )
    ;; Validate ratings are in range
    (asserts! (and (>= helpfulness-rating u1) (<= helpfulness-rating u5)) err-invalid-parameters)
    (asserts! (and (>= provider-empathy u1) (<= provider-empathy u5)) err-invalid-parameters)
    (asserts! (and (>= session-effectiveness u1) (<= session-effectiveness u5)) err-invalid-parameters)
    
    ;; Only seeker can provide feedback
    ;; In real implementation, would verify seeker identity
    (asserts! (is-eq (get status session-data) session-status-completed) err-session-not-active)
    
    ;; Record feedback
    (map-set session-feedback session-id {
      helpfulness-rating: helpfulness-rating,
      provider-empathy: provider-empathy,
      session-effectiveness: session-effectiveness,
      would-recommend: would-recommend,
      areas-for-improvement: areas-for-improvement,
      positive-highlights: positive-highlights,
      anonymous-feedback: anonymous-feedback,
      feedback-date: burn-block-height
    })
    
    ;; Update session with rating
    (map-set support-sessions session-id
      (merge session-data {
        provider-rating: (some helpfulness-rating),
        seeker-feedback: positive-highlights
      })
    )
    
    ;; Update provider statistics and award bonus reward
    (let (
      (stats-result (update-provider-stats 
                      (get provider session-data) 
                      helpfulness-rating 
                      (> (get crisis-level session-data) u0)))
      (bonus-result (if (and would-recommend (>= helpfulness-rating u4))
                      (distribute-session-rewards session-id (get provider session-data) reward-feedback-helpful)
                      u0))
    )
      (ok true)
    )
  )
)

;; Set provider availability
(define-public (update-provider-availability (is-available bool))
  (let (
    (caller tx-sender)
    (provider-id u4) ;; Placeholder for member-id lookup
    (provider-data (unwrap! (map-get? provider-availability provider-id) err-not-found))
  )
    (map-set provider-availability provider-id
      (merge provider-data {
        is-available: is-available,
        last-updated: burn-block-height
      })
    )
    (ok true)
  )
)

;; Read-only functions

;; Get support request details
(define-read-only (get-support-request (request-id uint))
  (map-get? support-requests request-id)
)

;; Get session details
(define-read-only (get-session-details (session-id uint))
  (map-get? support-sessions session-id)
)

;; Get provider availability
(define-read-only (get-provider-availability (provider-id uint))
  (map-get? provider-availability provider-id)
)

;; Get member reward balance
(define-read-only (get-reward-balance (member-id uint))
  (default-to u0 (map-get? member-reward-balances member-id))
)

;; Get platform statistics
(define-read-only (get-platform-stats)
  {
    total-sessions: (var-get total-sessions),
    total-crisis-interventions: (var-get total-crisis-interventions),
    total-rewards-distributed: (var-get total-rewards-distributed),
    next-session-id: (var-get next-session-id),
    next-request-id: (var-get next-request-id)
  }
)

;; Get session feedback
(define-read-only (get-session-feedback (session-id uint))
  (map-get? session-feedback session-id)
)

;; Check provider availability for session type
(define-read-only (check-provider-availability (provider-id uint) (session-type uint))
  (is-provider-available provider-id session-type)
)
