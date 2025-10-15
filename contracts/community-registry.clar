;; Community Registry Contract
;; Manages member registration, wellness tracking, and community reputation for MindDAO

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-already-exists (err u104))
(define-constant err-invalid-parameters (err u105))
(define-constant err-insufficient-reputation (err u106))
(define-constant err-wellness-limit-reached (err u107))
(define-constant err-invalid-mood-score (err u108))
(define-constant err-group-full (err u109))
(define-constant err-not-group-member (err u110))

;; Member verification levels
(define-constant verification-none u0)
(define-constant verification-email u1)
(define-constant verification-identity u2)
(define-constant verification-professional u3)

;; Member types
(define-constant member-type-seeker u0)
(define-constant member-type-provider u1)
(define-constant member-type-both u2)
(define-constant member-type-moderator u3)

;; Wellness mood scale (1-10)
(define-constant mood-min u1)
(define-constant mood-max u10)

;; Support group types
(define-constant group-type-anxiety u0)
(define-constant group-type-depression u1)
(define-constant group-type-addiction u2)
(define-constant group-type-grief u3)
(define-constant group-type-general u4)
(define-constant group-type-crisis u5)

;; Data Variables
(define-data-var next-member-id uint u1)
(define-data-var next-group-id uint u1)
(define-data-var total-members uint u0)
(define-data-var total-wellness-checkins uint u0)
(define-data-var platform-reputation-threshold uint u100) ;; Minimum reputation for certain actions
(define-data-var max-group-size uint u50) ;; Maximum members per support group
(define-data-var daily-checkin-limit uint u3) ;; Max check-ins per day

;; Data Maps
;; Member registry - stores all community member information
(define-map members
  uint ;; member-id
  {
    owner: principal,
    pseudonym: (string-ascii 50),
    member-type: uint,
    verification-level: uint,
    registration-date: uint,
    last-activity: uint,
    reputation-score: uint,
    total-support-given: uint,
    total-support-received: uint,
    crisis-interventions: uint,
    preferred-topics: (list 10 uint), ;; List of support group types
    is-active: bool,
    wellness-streak: uint, ;; Consecutive days of check-ins
    total-checkins: uint
  }
)

;; Principal to member-id mapping for quick lookups
(define-map principal-to-member-id
  principal
  uint
)

;; Wellness tracking - daily mood and wellness scores
(define-map wellness-checkins
  { member-id: uint, checkin-date: uint }
  {
    mood-score: uint, ;; 1-10 scale
    anxiety-level: uint, ;; 1-10 scale
    energy-level: uint, ;; 1-10 scale
    social-connection: uint, ;; 1-10 scale
    notes: (string-ascii 200),
    crisis-flag: bool,
    checkin-time: uint ;; block height
  }
)

;; Daily checkin counter to enforce limits
(define-map daily-checkin-count
  { member-id: uint, date: uint }
  uint
)

;; Reputation events tracking
(define-map reputation-events
  { member-id: uint, event-id: uint }
  {
    event-type: (string-ascii 50), ;; "support_given", "helpful_feedback", "crisis_help"
    reputation-change: int, ;; Can be positive or negative
    event-date: uint,
    related-member: (optional uint), ;; Member who gave/received the action
    description: (string-ascii 100)
  }
)

;; Support groups for focused communities
(define-map support-groups
  uint ;; group-id
  {
    group-name: (string-ascii 100),
    group-type: uint,
    description: (string-ascii 300),
    creator: uint, ;; member-id
    creation-date: uint,
    member-count: uint,
    max-members: uint,
    is-active: bool,
    requires-approval: bool,
    moderators: (list 5 uint) ;; member-ids of group moderators
  }
)

;; Group membership tracking
(define-map group-memberships
  { group-id: uint, member-id: uint }
  {
    join-date: uint,
    role: uint, ;; 0=member, 1=moderator, 2=admin
    contribution-score: uint,
    last-activity: uint
  }
)

;; Member's groups list for quick access
(define-map member-groups
  uint ;; member-id
  (list 20 uint) ;; list of group-ids
)

;; Mental health resources shared by community
(define-map community-resources
  uint ;; resource-id
  {
    title: (string-ascii 100),
    description: (string-ascii 300),
    resource-type: (string-ascii 50), ;; "article", "video", "tool", "hotline"
    url: (string-ascii 200),
    contributor: uint, ;; member-id
    contribution-date: uint,
    upvotes: uint,
    downvotes: uint,
    is-verified: bool,
    tags: (list 10 (string-ascii 20))
  }
)

(define-data-var next-resource-id uint u1)
(define-data-var next-event-id uint u1)

;; Private Functions

;; Add member to a support group
(define-private (add-member-to-group (member-id uint) (group-id uint))
  (let (
    (current-groups (default-to (list) (map-get? member-groups member-id)))
  )
    (map-set member-groups member-id 
      (unwrap! (as-max-len? (append current-groups group-id) u20) false)
    )
  )
)

;; Calculate wellness score based on multiple factors
(define-private (calculate-wellness-score (mood uint) (anxiety uint) (energy uint) (social uint))
  (let (
    ;; Anxiety is inverted (lower anxiety = better wellness)
    (adjusted-anxiety (- u11 anxiety))
    (total-score (+ (+ mood adjusted-anxiety) (+ energy social)))
  )
    ;; Return average score (1-10 scale)
    (/ total-score u4)
  )
)

;; Update member activity timestamp
(define-private (update-member-activity (member-id uint))
  (let (
    (member-data (unwrap! (map-get? members member-id) false))
  )
    (map-set members member-id
      (merge member-data {
        last-activity: burn-block-height
      })
    )
  )
)

;; Check if member can perform action based on reputation
(define-private (has-sufficient-reputation (member-id uint) (required-reputation uint))
  (let (
    (member-data (map-get? members member-id))
  )
    (match member-data
      member-info (>= (get reputation-score member-info) required-reputation)
      false
    )
  )
)

;; Public Functions

;; Register new community member
(define-public (register-member 
  (pseudonym (string-ascii 50))
  (member-type uint)
  (preferred-topics (list 10 uint))
)
  (let (
    (caller tx-sender)
    (member-id (var-get next-member-id))
  )
    ;; Validate inputs
    (asserts! (is-none (map-get? principal-to-member-id caller)) err-already-exists)
    (asserts! (<= member-type member-type-moderator) err-invalid-parameters)
    
    ;; Create member profile
    (map-set members member-id {
      owner: caller,
      pseudonym: pseudonym,
      member-type: member-type,
      verification-level: verification-none,
      registration-date: burn-block-height,
      last-activity: burn-block-height,
      reputation-score: u50, ;; Starting reputation
      total-support-given: u0,
      total-support-received: u0,
      crisis-interventions: u0,
      preferred-topics: preferred-topics,
      is-active: true,
      wellness-streak: u0,
      total-checkins: u0
    })
    
    ;; Map principal to member-id
    (map-set principal-to-member-id caller member-id)
    
    ;; Update global counters
    (var-set next-member-id (+ member-id u1))
    (var-set total-members (+ (var-get total-members) u1))
    
    (ok member-id)
  )
)

;; Daily wellness check-in
(define-public (wellness-checkin
  (mood-score uint)
  (anxiety-level uint)
  (energy-level uint)
  (social-connection uint)
  (notes (string-ascii 200))
  (crisis-flag bool)
)
  (let (
    (caller tx-sender)
    (member-id-opt (map-get? principal-to-member-id caller))
    (today (/ burn-block-height u144)) ;; Approximate day (assuming ~10 min blocks)
  )
    ;; Validate member exists
    (asserts! (is-some member-id-opt) err-not-found)
    (let (
      (member-id (unwrap! member-id-opt err-not-found))
      (member-data (unwrap! (map-get? members member-id) err-not-found))
      (daily-count (default-to u0 (map-get? daily-checkin-count { member-id: member-id, date: today })))
    )
      ;; Validate input ranges
      (asserts! (and (>= mood-score mood-min) (<= mood-score mood-max)) err-invalid-mood-score)
      (asserts! (and (>= anxiety-level mood-min) (<= anxiety-level mood-max)) err-invalid-mood-score)
      (asserts! (and (>= energy-level mood-min) (<= energy-level mood-max)) err-invalid-mood-score)
      (asserts! (and (>= social-connection mood-min) (<= social-connection mood-max)) err-invalid-mood-score)
      
      ;; Check daily limit
      (asserts! (< daily-count (var-get daily-checkin-limit)) err-wellness-limit-reached)
      
      ;; Record wellness check-in
      (map-set wellness-checkins
        { member-id: member-id, checkin-date: today }
        {
          mood-score: mood-score,
          anxiety-level: anxiety-level,
          energy-level: energy-level,
          social-connection: social-connection,
          notes: notes,
          crisis-flag: crisis-flag,
          checkin-time: burn-block-height
        }
      )
      
      ;; Update daily checkin counter
      (map-set daily-checkin-count 
        { member-id: member-id, date: today }
        (+ daily-count u1)
      )
      
      ;; Update member wellness streak and totals
      (let (
        (new-streak (if (> daily-count u0) (get wellness-streak member-data) (+ (get wellness-streak member-data) u1)))
      )
        (map-set members member-id
          (merge member-data {
            wellness-streak: new-streak,
            total-checkins: (+ (get total-checkins member-data) u1),
            last-activity: burn-block-height
          })
        )
      )
      
      ;; Update global counter
      (var-set total-wellness-checkins (+ (var-get total-wellness-checkins) u1))
      
      ;; Award reputation for consistent check-ins
      (let (
        (reputation-result (if (> (get wellness-streak member-data) u6) ;; Weekly streak bonus
                             (award-reputation member-id u5 "wellness_streak")
                             (award-reputation member-id u1 "daily_checkin")))
      )
        (match reputation-result
          success (ok { 
            wellness-score: (calculate-wellness-score mood-score anxiety-level energy-level social-connection),
            streak: (+ (get wellness-streak member-data) u1)
          })
          error-val (err error-val)
        )
      )
    )
  )
)

;; Award reputation to member
(define-public (award-reputation 
  (member-id uint)
  (amount uint)
  (event-type (string-ascii 50))
)
  (let (
    (caller tx-sender)
    (member-data (unwrap! (map-get? members member-id) err-not-found))
    (event-id (var-get next-event-id))
  )
    ;; Only contract owner or high-reputation members can award reputation
    (asserts! (or 
                (is-eq caller contract-owner)
                (has-sufficient-reputation 
                  (unwrap! (map-get? principal-to-member-id caller) err-not-found) 
                  (var-get platform-reputation-threshold))
              ) err-unauthorized)
    
    ;; Update member reputation
    (map-set members member-id
      (merge member-data {
        reputation-score: (+ (get reputation-score member-data) amount)
      })
    )
    
    ;; Record reputation event
    (map-set reputation-events
      { member-id: member-id, event-id: event-id }
      {
        event-type: event-type,
        reputation-change: (to-int amount),
        event-date: burn-block-height,
        related-member: (map-get? principal-to-member-id caller),
        description: event-type
      }
    )
    
    (var-set next-event-id (+ event-id u1))
    (ok true)
  )
)

;; Create new support group
(define-public (create-support-group
  (group-name (string-ascii 100))
  (group-type uint)
  (description (string-ascii 300))
  (max-members uint)
  (requires-approval bool)
)
  (let (
    (caller tx-sender)
    (member-id-opt (map-get? principal-to-member-id caller))
    (group-id (var-get next-group-id))
  )
    ;; Validate member exists and has sufficient reputation
    (asserts! (is-some member-id-opt) err-not-found)
    (let (
      (member-id (unwrap! member-id-opt err-not-found))
    )
      (asserts! (has-sufficient-reputation member-id u75) err-insufficient-reputation)
      (asserts! (<= group-type group-type-crisis) err-invalid-parameters)
      (asserts! (and (> max-members u0) (<= max-members (var-get max-group-size))) err-invalid-parameters)
      
      ;; Create support group
      (map-set support-groups group-id {
        group-name: group-name,
        group-type: group-type,
        description: description,
        creator: member-id,
        creation-date: burn-block-height,
        member-count: u1,
        max-members: max-members,
        is-active: true,
        requires-approval: requires-approval,
        moderators: (list member-id)
      })
      
      ;; Add creator as first member
      (map-set group-memberships
        { group-id: group-id, member-id: member-id }
        {
          join-date: burn-block-height,
          role: u2, ;; admin role
          contribution-score: u0,
          last-activity: burn-block-height
        }
      )
      
      ;; Add group to member's group list
      (add-member-to-group member-id group-id)
      
      ;; Update activity
      (update-member-activity member-id)
      
      (var-set next-group-id (+ group-id u1))
      (ok group-id)
    )
  )
)

;; Join a support group
(define-public (join-support-group (group-id uint))
  (let (
    (caller tx-sender)
    (member-id-opt (map-get? principal-to-member-id caller))
    (group-data (unwrap! (map-get? support-groups group-id) err-not-found))
  )
    ;; Validate member exists
    (asserts! (is-some member-id-opt) err-not-found)
    (let (
      (member-id (unwrap! member-id-opt err-not-found))
    )
      ;; Check group capacity and status
      (asserts! (get is-active group-data) err-invalid-parameters)
      (asserts! (< (get member-count group-data) (get max-members group-data)) err-group-full)
      (asserts! (is-none (map-get? group-memberships { group-id: group-id, member-id: member-id })) err-already-exists)
      
      ;; Add member to group
      (map-set group-memberships
        { group-id: group-id, member-id: member-id }
        {
          join-date: burn-block-height,
          role: u0, ;; regular member
          contribution-score: u0,
          last-activity: burn-block-height
        }
      )
      
      ;; Update group member count
      (map-set support-groups group-id
        (merge group-data {
          member-count: (+ (get member-count group-data) u1)
        })
      )
      
      ;; Add group to member's group list
      (add-member-to-group member-id group-id)
      
      ;; Update activity
      (update-member-activity member-id)
      
      (ok true)
    )
  )
)

;; Update member verification level (admin only)
(define-public (update-verification-level (member-id uint) (new-level uint))
  (let (
    (caller tx-sender)
    (member-data (unwrap! (map-get? members member-id) err-not-found))
  )
    ;; Only contract owner can update verification
    (asserts! (is-eq caller contract-owner) err-owner-only)
    (asserts! (<= new-level verification-professional) err-invalid-parameters)
    
    ;; Update verification level
    (map-set members member-id
      (merge member-data {
        verification-level: new-level
      })
    )
    
    ;; Award reputation bonus for verification
    (let (
      (bonus-result (if (> new-level (get verification-level member-data))
                      (award-reputation member-id (* (- new-level (get verification-level member-data)) u10) "verification_upgrade")
                      (ok true)))
    )
      bonus-result
    )
  )
)

;; Read-only functions

;; Get member details
(define-read-only (get-member-details (member-id uint))
  (map-get? members member-id)
)

;; Get member by principal
(define-read-only (get-member-by-principal (user principal))
  (let (
    (member-id-opt (map-get? principal-to-member-id user))
  )
    (match member-id-opt
      member-id (map-get? members member-id)
      none
    )
  )
)

;; Get wellness check-in
(define-read-only (get-wellness-checkin (member-id uint) (checkin-date uint))
  (map-get? wellness-checkins { member-id: member-id, checkin-date: checkin-date })
)

;; Get support group details
(define-read-only (get-support-group-details (group-id uint))
  (map-get? support-groups group-id)
)

;; Get member's groups
(define-read-only (get-member-groups (member-id uint))
  (map-get? member-groups member-id)
)

;; Get platform statistics
(define-read-only (get-platform-stats)
  {
    total-members: (var-get total-members),
    total-checkins: (var-get total-wellness-checkins),
    next-member-id: (var-get next-member-id),
    next-group-id: (var-get next-group-id),
    reputation-threshold: (var-get platform-reputation-threshold)
  }
)

;; Check if member has sufficient reputation for action
(define-read-only (check-reputation-requirement (member-id uint) (required-reputation uint))
  (has-sufficient-reputation member-id required-reputation)
)
