;; Post-Production Workflow Management Contract
;; Coordinates editing, effects, color correction, and final delivery

;; Error codes
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-PROJECT-NOT-FOUND (err u101))
(define-constant ERR-TASK-NOT-FOUND (err u102))
(define-constant ERR-INVALID-STATUS (err u103))
(define-constant ERR-INVALID-PHASE (err u104))
(define-constant ERR-DEPENDENCY-NOT-MET (err u105))
(define-constant ERR-ALREADY-COMPLETED (err u106))

;; Contract owner
(define-constant CONTRACT-OWNER tx-sender)

;; Project phases
(define-constant PHASE-EDITING u1)
(define-constant PHASE-VFX u2)
(define-constant PHASE-COLOR-CORRECTION u3)
(define-constant PHASE-AUDIO-MIX u4)
(define-constant PHASE-FINAL-DELIVERY u5)

;; Task status
(define-constant STATUS-PENDING u1)
(define-constant STATUS-IN-PROGRESS u2)
(define-constant STATUS-REVIEW u3)
(define-constant STATUS-COMPLETED u4)
(define-constant STATUS-REJECTED u5)

;; Priority levels
(define-constant PRIORITY-LOW u1)
(define-constant PRIORITY-MEDIUM u2)
(define-constant PRIORITY-HIGH u3)
(define-constant PRIORITY-URGENT u4)

;; Data variables
(define-data-var project-counter uint u0)
(define-data-var task-counter uint u0)

;; Project management map
(define-map projects
  { project-id: uint }
  {
    client: principal,
    project-name: (string-ascii 100),
    total-phases: uint,
    current-phase: uint,
    start-date: uint,
    deadline: uint,
    budget: uint,
    progress-percentage: uint,
    status: uint
  }
)

;; Task management map
(define-map tasks
  { task-id: uint }
  {
    project-id: uint,
    assignee: principal,
    task-name: (string-ascii 100),
    description: (string-ascii 200),
    phase: uint,
    priority: uint,
    estimated-hours: uint,
    actual-hours: uint,
    status: uint,
    created-at: uint,
    due-date: uint,
    completed-at: (optional uint)
  }
)

;; Phase requirements map
(define-map phase-requirements
  { project-id: uint, phase: uint }
  {
    required-tasks: uint,
    completed-tasks: uint,
    phase-status: uint,
    phase-budget: uint,
    notes: (string-ascii 200)
  }
)

;; Asset tracking map
(define-map assets
  { project-id: uint, asset-name: (string-ascii 100) }
  {
    asset-type: (string-ascii 50),
    file-size: uint,
    version: uint,
    status: uint,
    last-modified: uint,
    assignee: principal
  }
)

;; Review feedback map
(define-map reviews
  { task-id: uint, reviewer: principal }
  {
    rating: uint,
    feedback: (string-ascii 300),
    approved: bool,
    submitted-at: uint
  }
)

;; Create new post-production project
(define-public (create-project (project-name (string-ascii 100)) (client principal) (deadline uint) (budget uint))
  (let
    (
      (project-id (+ (var-get project-counter) u1))
    )
    (asserts! (> (len project-name) u0) ERR-INVALID-STATUS)
    (asserts! (> deadline stacks-block-height) ERR-INVALID-STATUS)
    (asserts! (> budget u0) ERR-INVALID-STATUS)
    
    (map-set projects
      { project-id: project-id }
      {
        client: client,
        project-name: project-name,
        total-phases: u5,
        current-phase: PHASE-EDITING,
        start-date: stacks-block-height,
        deadline: deadline,
        budget: budget,
        progress-percentage: u0,
        status: STATUS-PENDING
      }
    )
    
    ;; Initialize phase requirements
    (map-set phase-requirements
      { project-id: project-id, phase: PHASE-EDITING }
      {
        required-tasks: u0,
        completed-tasks: u0,
        phase-status: STATUS-PENDING,
        phase-budget: (/ budget u5),
        notes: "Initial editing phase"
      }
    )
    
    (var-set project-counter project-id)
    (ok project-id)
  )
)

;; Create new task within project
(define-public (create-task (project-id uint) (assignee principal) (task-name (string-ascii 100)) (description (string-ascii 200)) (phase uint) (priority uint) (estimated-hours uint) (due-date uint))
  (let
    (
      (task-id (+ (var-get task-counter) u1))
      (project (unwrap! (map-get? projects { project-id: project-id }) ERR-PROJECT-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (get client project)) ERR-NOT-AUTHORIZED)
    (asserts! (and (>= phase u1) (<= phase u5)) ERR-INVALID-PHASE)
    (asserts! (and (>= priority u1) (<= priority u4)) ERR-INVALID-STATUS)
    (asserts! (> due-date stacks-block-height) ERR-INVALID-STATUS)
    
    (map-set tasks
      { task-id: task-id }
      {
        project-id: project-id,
        assignee: assignee,
        task-name: task-name,
        description: description,
        phase: phase,
        priority: priority,
        estimated-hours: estimated-hours,
        actual-hours: u0,
        status: STATUS-PENDING,
        created-at: stacks-block-height,
        due-date: due-date,
        completed-at: none
      }
    )
    
    ;; Update phase requirements
    (let
      (
        (phase-req (default-to
          {
            required-tasks: u0,
            completed-tasks: u0,
            phase-status: STATUS-PENDING,
            phase-budget: u0,
            notes: ""
          }
          (map-get? phase-requirements { project-id: project-id, phase: phase })
        ))
      )
      (map-set phase-requirements
        { project-id: project-id, phase: phase }
        (merge phase-req { required-tasks: (+ (get required-tasks phase-req) u1) })
      )
    )
    
    (var-set task-counter task-id)
    (ok task-id)
  )
)

;; Update task status
(define-public (update-task-status (task-id uint) (new-status uint) (actual-hours uint))
  (let
    (
      (task (unwrap! (map-get? tasks { task-id: task-id }) ERR-TASK-NOT-FOUND))
      (project (unwrap! (map-get? projects { project-id: (get project-id task) }) ERR-PROJECT-NOT-FOUND))
    )
    (asserts! (or (is-eq tx-sender (get assignee task)) (is-eq tx-sender (get client project))) ERR-NOT-AUTHORIZED)
    (asserts! (and (>= new-status u1) (<= new-status u5)) ERR-INVALID-STATUS)
    
    ;; Update task
    (map-set tasks
      { task-id: task-id }
      (merge task {
        status: new-status,
        actual-hours: actual-hours,
        completed-at: (if (is-eq new-status STATUS-COMPLETED) (some stacks-block-height) (get completed-at task))
      })
    )
    
    ;; Update phase completion if task completed
    (if (is-eq new-status STATUS-COMPLETED)
      (let
        (
          (phase-req (unwrap! (map-get? phase-requirements { project-id: (get project-id task), phase: (get phase task) }) ERR-INVALID-PHASE))
        )
        (map-set phase-requirements
          { project-id: (get project-id task), phase: (get phase task) }
          (merge phase-req { completed-tasks: (+ (get completed-tasks phase-req) u1) })
        )
        (ok true)
      )
      (ok true)
    )
  )
)

;; Submit review for task
(define-public (submit-review (task-id uint) (rating uint) (feedback (string-ascii 300)) (approved bool))
  (let
    (
      (task (unwrap! (map-get? tasks { task-id: task-id }) ERR-TASK-NOT-FOUND))
      (project (unwrap! (map-get? projects { project-id: (get project-id task) }) ERR-PROJECT-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (get client project)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status task) STATUS-REVIEW) ERR-INVALID-STATUS)
    (asserts! (and (>= rating u1) (<= rating u5)) ERR-INVALID-STATUS)
    
    (map-set reviews
      { task-id: task-id, reviewer: tx-sender }
      {
        rating: rating,
        feedback: feedback,
        approved: approved,
        submitted-at: stacks-block-height
      }
    )
    
    ;; Update task status based on approval
    (map-set tasks
      { task-id: task-id }
      (merge task {
        status: (if approved STATUS-COMPLETED STATUS-REJECTED)
      })
    )
    
    (ok approved)
  )
)

;; Track asset version
(define-public (track-asset (project-id uint) (asset-name (string-ascii 100)) (asset-type (string-ascii 50)) (file-size uint) (version uint))
  (let
    (
      (project (unwrap! (map-get? projects { project-id: project-id }) ERR-PROJECT-NOT-FOUND))
    )
    (asserts! (or (is-eq tx-sender (get client project)) (is-eq tx-sender CONTRACT-OWNER)) ERR-NOT-AUTHORIZED)
    (asserts! (> file-size u0) ERR-INVALID-STATUS)
    
    (map-set assets
      { project-id: project-id, asset-name: asset-name }
      {
        asset-type: asset-type,
        file-size: file-size,
        version: version,
        status: STATUS-IN-PROGRESS,
        last-modified: stacks-block-height,
        assignee: tx-sender
      }
    )
    
    (ok true)
  )
)

;; Advance project phase
(define-public (advance-phase (project-id uint))
  (let
    (
      (project (unwrap! (map-get? projects { project-id: project-id }) ERR-PROJECT-NOT-FOUND))
      (current-phase (get current-phase project))
      (phase-req (unwrap! (map-get? phase-requirements { project-id: project-id, phase: current-phase }) ERR-INVALID-PHASE))
    )
    (asserts! (is-eq tx-sender (get client project)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get required-tasks phase-req) (get completed-tasks phase-req)) ERR-DEPENDENCY-NOT-MET)
    (asserts! (< current-phase u5) ERR-ALREADY-COMPLETED)
    
    (let
      (
        (next-phase (+ current-phase u1))
        (new-progress (/ (* next-phase u100) u5))
      )
      (map-set projects
        { project-id: project-id }
        (merge project {
          current-phase: next-phase,
          progress-percentage: new-progress
        })
      )
      
      ;; Initialize next phase requirements
      (map-set phase-requirements
        { project-id: project-id, phase: next-phase }
        {
          required-tasks: u0,
          completed-tasks: u0,
          phase-status: STATUS-PENDING,
          phase-budget: (/ (get budget project) u5),
          notes: "Phase initialized"
        }
      )
      
      (ok next-phase)
    )
  )
)

;; Get project details
(define-read-only (get-project (project-id uint))
  (map-get? projects { project-id: project-id })
)

;; Get task details
(define-read-only (get-task (task-id uint))
  (map-get? tasks { task-id: task-id })
)

;; Get phase requirements
(define-read-only (get-phase-requirements (project-id uint) (phase uint))
  (map-get? phase-requirements { project-id: project-id, phase: phase })
)

;; Get asset details
(define-read-only (get-asset (project-id uint) (asset-name (string-ascii 100)))
  (map-get? assets { project-id: project-id, asset-name: asset-name })
)

;; Get review details
(define-read-only (get-review (task-id uint) (reviewer principal))
  (map-get? reviews { task-id: task-id, reviewer: reviewer })
)

;; Get project count
(define-read-only (get-project-count)
  (var-get project-counter)
)

;; Get task count
(define-read-only (get-task-count)
  (var-get task-counter)
)

;; Check if phase is completed
(define-read-only (is-phase-completed (project-id uint) (phase uint))
  (match (map-get? phase-requirements { project-id: project-id, phase: phase })
    phase-req (is-eq (get required-tasks phase-req) (get completed-tasks phase-req))
    false
  )
)
