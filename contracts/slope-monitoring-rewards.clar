;; title: slope-monitoring-rewards
;; version: 1.0.0
;; summary: Token incentives for sensor maintenance, ground observation reporting, and community preparedness
;; description: Reward system for community participation in landslide monitoring and disaster preparedness

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u400))
(define-constant ERR_INVALID_PARTICIPANT (err u401))
(define-constant ERR_INVALID_DATA (err u402))
(define-constant ERR_INSUFFICIENT_BALANCE (err u403))
(define-constant ERR_REWARD_ALREADY_CLAIMED (err u404))
(define-constant ERR_INVALID_TASK (err u405))

;; Reward amounts (in micro-tokens)
(define-constant SENSOR_MAINTENANCE_REWARD u1000)
(define-constant OBSERVATION_REPORT_REWARD u500)
(define-constant COMMUNITY_TRAINING_REWARD u300)
(define-constant ALERT_RESPONSE_REWARD u200)
(define-constant VALIDATOR_REWARD u800)
(define-constant EMERGENCY_RESPONSE_REWARD u1500)

;; Task types
(define-constant TASK_MAINTENANCE u0)
(define-constant TASK_OBSERVATION u1)
(define-constant TASK_TRAINING u2)
(define-constant TASK_ALERT_RESPONSE u3)
(define-constant TASK_VALIDATION u4)
(define-constant TASK_EMERGENCY u5)

;; Participant levels
(define-constant LEVEL_NEWCOMER u0)
(define-constant LEVEL_OBSERVER u1)
(define-constant LEVEL_MAINTAINER u2)
(define-constant LEVEL_VALIDATOR u3)
(define-constant LEVEL_EXPERT u4)

;; data vars
(define-data-var total-participants uint u0)
(define-data-var total-tasks-completed uint u0)
(define-data-var total-rewards-distributed uint u0)
(define-data-var next-task-id uint u1)
(define-data-var treasury-balance uint u1000000) ;; Initial treasury

;; data maps
(define-map participants
  { participant: principal }
  {
    registration-date: uint,
    participant-level: uint,
    total-tasks-completed: uint,
    total-rewards-earned: uint,
    reputation-score: uint,
    specializations: (list 5 (string-ascii 32)),
    location-lat: int,
    location-lon: int,
    contact-info: (string-ascii 128),
    is-active: bool,
    validator-status: bool
  }
)

(define-map reward-tasks
  { task-id: uint }
  {
    task-type: uint,
    task-description: (string-ascii 256),
    assigned-to: principal,
    created-by: principal,
    creation-date: uint,
    completion-date: uint,
    reward-amount: uint,
    verification-required: bool,
    verified-by: (optional principal),
    status: (string-ascii 32),
    location-lat: int,
    location-lon: int
  }
)

(define-map participant-balances
  { participant: principal }
  { balance: uint }
)

(define-map task-completions
  { participant: principal, task-id: uint }
  {
    completion-timestamp: uint,
    quality-score: uint,
    verification-notes: (string-ascii 256),
    reward-claimed: bool
  }
)

(define-map community-contributions
  { contribution-id: uint }
  {
    contributor: principal,
    contribution-type: (string-ascii 64),
    description: (string-ascii 256),
    impact-score: uint,
    reward-amount: uint,
    timestamp: uint,
    verified: bool
  }
)

(define-map monthly-leaderboard
  { month: uint, participant: principal }
  {
    tasks-completed: uint,
    rewards-earned: uint,
    quality-average: uint,
    rank: uint
  }
)

;; private functions
(define-private (calculate-reward-multiplier (participant-level uint) (quality-score uint))
  (let
    (
      (level-multiplier (+ u100 (* participant-level u20))) ;; 100% base + 20% per level
      (quality-multiplier (if (>= quality-score u90)
                           u120  ;; 20% bonus for excellent work
                           (if (>= quality-score u70)
                             u110  ;; 10% bonus for good work
                             u100  ;; base rate
                           )
                         ))
    )
    (/ (* level-multiplier quality-multiplier) u10000) ;; Convert to percentage
  )
)

(define-private (get-reward-amount-by-task-type (task-type uint))
  (if (is-eq task-type TASK_MAINTENANCE)
    SENSOR_MAINTENANCE_REWARD
    (if (is-eq task-type TASK_OBSERVATION)
      OBSERVATION_REPORT_REWARD
      (if (is-eq task-type TASK_TRAINING)
        COMMUNITY_TRAINING_REWARD
        (if (is-eq task-type TASK_ALERT_RESPONSE)
          ALERT_RESPONSE_REWARD
          (if (is-eq task-type TASK_VALIDATION)
            VALIDATOR_REWARD
            (if (is-eq task-type TASK_EMERGENCY)
              EMERGENCY_RESPONSE_REWARD
              u100 ;; default minimal reward
            )
          )
        )
      )
    )
  )
)

(define-private (update-participant-level (participant principal))
  (let
    (
      (participant-data (unwrap! (map-get? participants { participant: participant }) (err false)))
      (tasks-completed (get total-tasks-completed participant-data))
      (reputation (get reputation-score participant-data))
      (new-level (if (and (>= tasks-completed u100) (>= reputation u900))
                   LEVEL_EXPERT
                   (if (and (>= tasks-completed u50) (>= reputation u700))
                     LEVEL_VALIDATOR
                     (if (and (>= tasks-completed u20) (>= reputation u500))
                       LEVEL_MAINTAINER
                       (if (and (>= tasks-completed u5) (>= reputation u200))
                         LEVEL_OBSERVER
                         LEVEL_NEWCOMER
                       )
                     )
                   )
                 ))
    )
    (map-set participants
      { participant: participant }
      (merge participant-data { participant-level: new-level })
    )
    (ok new-level)
  )
)

(define-private (validate-coordinates (lat int) (lon int))
  (and
    (and (>= lat -90000000) (<= lat 90000000))   ;; lat in degrees * 1000000
    (and (>= lon -180000000) (<= lon 180000000)) ;; lon in degrees * 1000000
  )
)

;; public functions
(define-public (register-participant
  (location-lat int)
  (location-lon int)
  (contact-info (string-ascii 128))
  (specializations (list 5 (string-ascii 32)))
)
  (begin
    (asserts! (validate-coordinates location-lat location-lon) ERR_INVALID_DATA)
    (asserts! (is-none (map-get? participants { participant: tx-sender })) ERR_INVALID_PARTICIPANT)
    
    (map-set participants
      { participant: tx-sender }
      {
        registration-date: stacks-block-height,
        participant-level: LEVEL_NEWCOMER,
        total-tasks-completed: u0,
        total-rewards-earned: u0,
        reputation-score: u100, ;; Start with base reputation
        specializations: specializations,
        location-lat: location-lat,
        location-lon: location-lon,
        contact-info: contact-info,
        is-active: true,
        validator-status: false
      }
    )
    
    (map-set participant-balances
      { participant: tx-sender }
      { balance: u0 }
    )
    
    (var-set total-participants (+ (var-get total-participants) u1))
    (ok tx-sender)
  )
)

(define-public (create-reward-task
  (task-type uint)
  (task-description (string-ascii 256))
  (assigned-to principal)
  (verification-required bool)
  (location-lat int)
  (location-lon int)
)
  (let
    (
      (task-id (var-get next-task-id))
      (reward-amount (get-reward-amount-by-task-type task-type))
    )
    (asserts! (<= task-type TASK_EMERGENCY) ERR_INVALID_DATA)
    (asserts! (validate-coordinates location-lat location-lon) ERR_INVALID_DATA)
    (asserts! (is-some (map-get? participants { participant: assigned-to })) ERR_INVALID_PARTICIPANT)
    
    (map-set reward-tasks
      { task-id: task-id }
      {
        task-type: task-type,
        task-description: task-description,
        assigned-to: assigned-to,
        created-by: tx-sender,
        creation-date: stacks-block-height,
        completion-date: u0,
        reward-amount: reward-amount,
        verification-required: verification-required,
        verified-by: none,
        status: "PENDING",
        location-lat: location-lat,
        location-lon: location-lon
      }
    )
    
    (var-set next-task-id (+ task-id u1))
    (ok task-id)
  )
)

(define-public (complete-task
  (task-id uint)
  (quality-score uint)
  (completion-notes (string-ascii 256))
)
  (let
    (
      (task (unwrap! (map-get? reward-tasks { task-id: task-id }) ERR_INVALID_TASK))
      (participant-data (unwrap! (map-get? participants { participant: tx-sender }) ERR_INVALID_PARTICIPANT))
    )
    (asserts! (is-eq (get assigned-to task) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status task) "PENDING") ERR_INVALID_TASK)
    (asserts! (<= quality-score u100) ERR_INVALID_DATA)
    
    ;; Update task status
    (map-set reward-tasks
      { task-id: task-id }
      (merge task {
        completion-date: stacks-block-height,
        status: (if (get verification-required task) "COMPLETED_PENDING_VERIFICATION" "COMPLETED")
      })
    )
    
    ;; Record completion
    (map-set task-completions
      { participant: tx-sender, task-id: task-id }
      {
        completion-timestamp: stacks-block-height,
        quality-score: quality-score,
        verification-notes: completion-notes,
        reward-claimed: false
      }
    )
    
    ;; Update participant stats
    (map-set participants
      { participant: tx-sender }
      (merge participant-data {
        total-tasks-completed: (+ (get total-tasks-completed participant-data) u1),
        reputation-score: (+ (get reputation-score participant-data) (/ quality-score u10))
      })
    )
    
    (var-set total-tasks-completed (+ (var-get total-tasks-completed) u1))
    
    ;; Auto-award reward if no verification required
    (if (not (get verification-required task))
      (begin
        (unwrap! (claim-task-reward task-id) ERR_INVALID_DATA)
        (ok true)
      )
      (ok true)
    )
  )
)

(define-public (verify-task-completion
  (task-id uint)
  (verification-notes (string-ascii 256))
  (approved bool)
)
  (let
    (
      (task (unwrap! (map-get? reward-tasks { task-id: task-id }) ERR_INVALID_TASK))
      (participant-data (unwrap! (map-get? participants { participant: tx-sender }) ERR_INVALID_PARTICIPANT))
    )
    (asserts! (get validator-status participant-data) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status task) "COMPLETED_PENDING_VERIFICATION") ERR_INVALID_TASK)
    
    (map-set reward-tasks
      { task-id: task-id }
      (merge task {
        verified-by: (some tx-sender),
        status: (if approved "VERIFIED" "REJECTED")
      })
    )
    
    ;; Award reward if approved
    (if approved
      (begin
        (unwrap! (claim-task-reward task-id) ERR_INVALID_DATA)
        (ok true)
      )
      (ok false)
    )
  )
)

(define-public (claim-task-reward (task-id uint))
  (let
    (
      (task (unwrap! (map-get? reward-tasks { task-id: task-id }) ERR_INVALID_TASK))
      (completion (unwrap! (map-get? task-completions { participant: (get assigned-to task), task-id: task-id }) ERR_INVALID_TASK))
      (participant-data (unwrap! (map-get? participants { participant: (get assigned-to task) }) ERR_INVALID_PARTICIPANT))
      (current-balance (get balance (default-to { balance: u0 } (map-get? participant-balances { participant: (get assigned-to task) }))))
      (base-reward (get reward-amount task))
      (multiplier (calculate-reward-multiplier (get participant-level participant-data) (get quality-score completion)))
      (final-reward (/ (* base-reward multiplier) u100))
    )
    (asserts! (not (get reward-claimed completion)) ERR_REWARD_ALREADY_CLAIMED)
    (asserts! (or (is-eq (get status task) "COMPLETED") (is-eq (get status task) "VERIFIED")) ERR_INVALID_TASK)
    (asserts! (>= (var-get treasury-balance) final-reward) ERR_INSUFFICIENT_BALANCE)
    
    ;; Update balances
    (map-set participant-balances
      { participant: (get assigned-to task) }
      { balance: (+ current-balance final-reward) }
    )
    
    ;; Mark reward as claimed
    (map-set task-completions
      { participant: (get assigned-to task), task-id: task-id }
      (merge completion { reward-claimed: true })
    )
    
    ;; Update participant total rewards
    (map-set participants
      { participant: (get assigned-to task) }
      (merge participant-data {
        total-rewards-earned: (+ (get total-rewards-earned participant-data) final-reward)
      })
    )
    
    ;; Update treasury and global stats
    (var-set treasury-balance (- (var-get treasury-balance) final-reward))
    (var-set total-rewards-distributed (+ (var-get total-rewards-distributed) final-reward))
    
    ;; Update participant level
    (unwrap! (update-participant-level (get assigned-to task)) ERR_INVALID_DATA)
    
    (ok final-reward)
  )
)

(define-public (withdraw-rewards (amount uint))
  (let
    (
      (current-balance (get balance (default-to { balance: u0 } (map-get? participant-balances { participant: tx-sender }))))
    )
    (asserts! (is-some (map-get? participants { participant: tx-sender })) ERR_INVALID_PARTICIPANT)
    (asserts! (>= current-balance amount) ERR_INSUFFICIENT_BALANCE)
    
    (map-set participant-balances
      { participant: tx-sender }
      { balance: (- current-balance amount) }
    )
    
    ;; In a real implementation, this would transfer tokens to the participant
    (ok amount)
  )
)

;; read only functions
(define-read-only (get-participant-info (participant principal))
  (map-get? participants { participant: participant })
)

(define-read-only (get-participant-balance (participant principal))
  (get balance (default-to { balance: u0 } (map-get? participant-balances { participant: participant })))
)

(define-read-only (get-task-info (task-id uint))
  (map-get? reward-tasks { task-id: task-id })
)

(define-read-only (get-task-completion (participant principal) (task-id uint))
  (map-get? task-completions { participant: participant, task-id: task-id })
)

(define-read-only (get-system-stats)
  {
    total-participants: (var-get total-participants),
    total-tasks-completed: (var-get total-tasks-completed),
    total-rewards-distributed: (var-get total-rewards-distributed),
    treasury-balance: (var-get treasury-balance),
    next-task-id: (var-get next-task-id)
  }
)

