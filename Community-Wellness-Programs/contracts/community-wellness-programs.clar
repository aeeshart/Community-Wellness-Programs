;; Community Wellness Programs Smart Contract
;; Manages group health initiatives with participation tracking and rewards

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-ALREADY-EXISTS (err u102))
(define-constant ERR-INVALID-PARAMS (err u103))
(define-constant ERR-PROGRAM-ENDED (err u104))
(define-constant ERR-INSUFFICIENT-BALANCE (err u105))
(define-constant ERR-ALREADY-PARTICIPATED (err u106))

;; Data Variables
(define-data-var next-program-id uint u1)
(define-data-var contract-balance uint u0)

;; Data Maps
(define-map programs
  uint
  {
    name: (string-utf8 100),
    description: (string-utf8 500),
    creator: principal,
    reward-pool: uint,
    reward-per-participant: uint,
    start-block: uint,
    end-block: uint,
    max-participants: uint,
    current-participants: uint,
    is-active: bool
  }
)

(define-map program-participants
  { program-id: uint, participant: principal }
  {
    joined-block: uint,
    activities-completed: uint,
    total-points: uint,
    rewards-claimed: uint,
    is-active: bool
  }
)

(define-map participant-activities
  { program-id: uint, participant: principal, activity-id: uint }
  {
    activity-type: (string-utf8 50),
    points-earned: uint,
    completed-block: uint,
    verified: bool
  }
)

(define-map program-activities
  { program-id: uint, activity-id: uint }
  {
    name: (string-utf8 100),
    description: (string-utf8 300),
    points-value: uint,
    is-active: bool
  }
)

(define-map user-stats
  principal
  {
    total-programs-joined: uint,
    total-activities-completed: uint,
    total-points-earned: uint,
    total-rewards-earned: uint
  }
)

;; Private Functions
(define-private (is-program-active (program-id uint))
  (let ((program-data (unwrap! (map-get? programs program-id) false)))
    (and 
      (get is-active program-data)
      (>= block-height (get start-block program-data))
      (<= block-height (get end-block program-data))
    )
  )
)

(define-private (calculate-reward (program-id uint) (participant principal))
  (let (
    (program-data (unwrap! (map-get? programs program-id) u0))
    (participant-data (unwrap! (map-get? program-participants { program-id: program-id, participant: participant }) u0))
  )
    (if (> (get activities-completed participant-data) u0)
        (/ (* (get reward-pool program-data) (get total-points participant-data)) 
           (* (get current-participants program-data) u100))
        u0
    )
  )
)

(define-private (update-user-stats (user principal) (points uint) (reward uint))
  (let ((current-stats (default-to 
    { total-programs-joined: u0, total-activities-completed: u0, total-points-earned: u0, total-rewards-earned: u0 }
    (map-get? user-stats user))))
    (map-set user-stats user
      {
        total-programs-joined: (get total-programs-joined current-stats),
        total-activities-completed: (+ (get total-activities-completed current-stats) u1),
        total-points-earned: (+ (get total-points-earned current-stats) points),
        total-rewards-earned: (+ (get total-rewards-earned current-stats) reward)
      }
    )
  )
)

;; Public Functions

;; Create a new wellness program
(define-public (create-program 
  (name (string-utf8 100))
  (description (string-utf8 500))
  (reward-pool uint)
  (reward-per-participant uint)
  (duration-blocks uint)
  (max-participants uint)
)
  (let ((program-id (var-get next-program-id)))
    (asserts! (> (len name) u0) ERR-INVALID-PARAMS)
    (asserts! (> reward-pool u0) ERR-INVALID-PARAMS)
    (asserts! (> duration-blocks u0) ERR-INVALID-PARAMS)
    (asserts! (> max-participants u0) ERR-INVALID-PARAMS)
    
    (map-set programs program-id
      {
        name: name,
        description: description,
        creator: tx-sender,
        reward-pool: reward-pool,
        reward-per-participant: reward-per-participant,
        start-block: block-height,
        end-block: (+ block-height duration-blocks),
        max-participants: max-participants,
        current-participants: u0,
        is-active: true
      }
    )
    
    (var-set next-program-id (+ program-id u1))
    (var-set contract-balance (+ (var-get contract-balance) reward-pool))
    (ok program-id)
  )
)

;; Join a wellness program
(define-public (join-program (program-id uint))
  (let ((program-data (unwrap! (map-get? programs program-id) ERR-NOT-FOUND)))
    (asserts! (is-program-active program-id) ERR-PROGRAM-ENDED)
    (asserts! (< (get current-participants program-data) (get max-participants program-data)) ERR-INVALID-PARAMS)
    (asserts! (is-none (map-get? program-participants { program-id: program-id, participant: tx-sender })) ERR-ALREADY-PARTICIPATED)
    
    (map-set program-participants 
      { program-id: program-id, participant: tx-sender }
      {
        joined-block: block-height,
        activities-completed: u0,
        total-points: u0,
        rewards-claimed: u0,
        is-active: true
      }
    )
    
    (map-set programs program-id
      (merge program-data { current-participants: (+ (get current-participants program-data) u1) })
    )
    
    (let ((current-stats (default-to 
      { total-programs-joined: u0, total-activities-completed: u0, total-points-earned: u0, total-rewards-earned: u0 }
      (map-get? user-stats tx-sender))))
      (map-set user-stats tx-sender
        (merge current-stats { total-programs-joined: (+ (get total-programs-joined current-stats) u1) })
      )
    )
    
    (ok true)
  )
)

;; Add activity type to a program (only program creator)
(define-public (add-activity-type 
  (program-id uint) 
  (activity-id uint)
  (name (string-utf8 100))
  (description (string-utf8 300))
  (points-value uint)
)
  (let ((program-data (unwrap! (map-get? programs program-id) ERR-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get creator program-data)) ERR-UNAUTHORIZED)
    (asserts! (> (len name) u0) ERR-INVALID-PARAMS)
    (asserts! (> points-value u0) ERR-INVALID-PARAMS)
    
    (map-set program-activities
      { program-id: program-id, activity-id: activity-id }
      {
        name: name,
        description: description,
        points-value: points-value,
        is-active: true
      }
    )
    (ok true)
  )
)

;; Record activity completion
(define-public (complete-activity (program-id uint) (activity-id uint))
  (let (
    (program-data (unwrap! (map-get? programs program-id) ERR-NOT-FOUND))
    (activity-data (unwrap! (map-get? program-activities { program-id: program-id, activity-id: activity-id }) ERR-NOT-FOUND))
    (participant-data (unwrap! (map-get? program-participants { program-id: program-id, participant: tx-sender }) ERR-NOT-FOUND))
  )
    (asserts! (is-program-active program-id) ERR-PROGRAM-ENDED)
    (asserts! (get is-active participant-data) ERR-UNAUTHORIZED)
    (asserts! (get is-active activity-data) ERR-INVALID-PARAMS)
    
    (map-set participant-activities
      { program-id: program-id, participant: tx-sender, activity-id: activity-id }
      {
        activity-type: (get name activity-data),
        points-earned: (get points-value activity-data),
        completed-block: block-height,
        verified: false
      }
    )
    
    (map-set program-participants 
      { program-id: program-id, participant: tx-sender }
      {
        joined-block: (get joined-block participant-data),
        activities-completed: (+ (get activities-completed participant-data) u1),
        total-points: (+ (get total-points participant-data) (get points-value activity-data)),
        rewards-claimed: (get rewards-claimed participant-data),
        is-active: (get is-active participant-data)
      }
    )
    
    (update-user-stats tx-sender (get points-value activity-data) u0)
    (ok true)
  )
)

;; Verify activity completion (only program creator)
(define-public (verify-activity (program-id uint) (participant principal) (activity-id uint))
  (let ((program-data (unwrap! (map-get? programs program-id) ERR-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get creator program-data)) ERR-UNAUTHORIZED)
    (asserts! (is-some (map-get? participant-activities { program-id: program-id, participant: participant, activity-id: activity-id })) ERR-NOT-FOUND)
    
    (let ((activity-record (unwrap! (map-get? participant-activities { program-id: program-id, participant: participant, activity-id: activity-id }) ERR-NOT-FOUND)))
      (map-set participant-activities
        { program-id: program-id, participant: participant, activity-id: activity-id }
        (merge activity-record { verified: true })
      )
    )
    (ok true)
  )
)

;; Claim rewards
(define-public (claim-rewards (program-id uint))
  (let (
    (program-data (unwrap! (map-get? programs program-id) ERR-NOT-FOUND))
    (participant-data (unwrap! (map-get? program-participants { program-id: program-id, participant: tx-sender }) ERR-NOT-FOUND))
  )
    (asserts! (> block-height (get end-block program-data)) ERR-PROGRAM-ENDED)
    (asserts! (is-eq (get rewards-claimed participant-data) u0) ERR-ALREADY-EXISTS)
    
    (let ((reward-amount (calculate-reward program-id tx-sender)))
      (asserts! (> reward-amount u0) ERR-INVALID-PARAMS)
      (asserts! (>= (var-get contract-balance) reward-amount) ERR-INSUFFICIENT-BALANCE)
      
      (map-set program-participants 
        { program-id: program-id, participant: tx-sender }
        (merge participant-data { rewards-claimed: reward-amount })
      )
      
      (var-set contract-balance (- (var-get contract-balance) reward-amount))
      (update-user-stats tx-sender u0 reward-amount)
      (ok reward-amount)
    )
  )
)

;; Read-only functions

(define-read-only (get-program (program-id uint))
  (map-get? programs program-id)
)

(define-read-only (get-participant-data (program-id uint) (participant principal))
  (map-get? program-participants { program-id: program-id, participant: participant })
)

(define-read-only (get-activity-data (program-id uint) (activity-id uint))
  (map-get? program-activities { program-id: program-id, activity-id: activity-id })
)

(define-read-only (get-user-stats (user principal))
  (map-get? user-stats user)
)

(define-read-only (get-next-program-id)
  (var-get next-program-id)
)

(define-read-only (get-contract-balance)
  (var-get contract-balance)
)

(define-read-only (is-participant (program-id uint) (user principal))
  (is-some (map-get? program-participants { program-id: program-id, participant: user }))
)

(define-read-only (get-participant-activity (program-id uint) (participant principal) (activity-id uint))
  (map-get? participant-activities { program-id: program-id, participant: participant, activity-id: activity-id })
)