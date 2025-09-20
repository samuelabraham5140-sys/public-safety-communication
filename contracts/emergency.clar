;; Emergency Services Communication System
;; Manages incident reporting, resource dispatch, and inter-agency coordination

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-INVALID-INCIDENT (err u101))
(define-constant ERR-NOT-FOUND (err u102))
(define-constant ERR-ALREADY-CLOSED (err u103))
(define-constant ERR-INVALID-PRIORITY (err u104))
(define-constant ERR-RESOURCE-UNAVAILABLE (err u105))

;; Data variables
(define-data-var system-admin principal tx-sender)
(define-data-var next-incident-id uint u1)
(define-data-var next-resource-id uint u1)

;; Incident priorities
(define-constant PRIORITY-LOW u1)
(define-constant PRIORITY-MEDIUM u2)
(define-constant PRIORITY-HIGH u3)
(define-constant PRIORITY-CRITICAL u4)

;; Incident statuses
(define-constant STATUS-REPORTED u0)
(define-constant STATUS-DISPATCHED u1)
(define-constant STATUS-IN-PROGRESS u2)
(define-constant STATUS-RESOLVED u3)
(define-constant STATUS-CLOSED u4)

;; Resource types
(define-constant TYPE-POLICE u1)
(define-constant TYPE-FIRE u2)
(define-constant TYPE-MEDICAL u3)
(define-constant TYPE-RESCUE u4)

;; Data maps
(define-map incidents
  { incident-id: uint }
  {
    reporter: principal,
    location: (string-ascii 200),
    description: (string-ascii 500),
    incident-type: (string-ascii 50),
    priority: uint,
    status: uint,
    reported-at: uint,
    updated-at: uint,
    assigned-resources: (list 10 uint)
  }
)

(define-map emergency-resources
  { resource-id: uint }
  {
    resource-type: uint,
    identifier: (string-ascii 50),
    status: (string-ascii 20),
    current-location: (string-ascii 200),
    assigned-incident: (optional uint),
    operator: principal
  }
)

(define-map authorized-dispatchers
  { dispatcher: principal }
  { authorized: bool, agency: (string-ascii 50) }
)

(define-map incident-updates
  { update-id: { incident-id: uint, sequence: uint } }
  {
    updater: principal,
    update-text: (string-ascii 300),
    timestamp: uint
  }
)

(define-map public-alerts
  { alert-id: uint }
  {
    title: (string-ascii 100),
    message: (string-ascii 500),
    severity: uint,
    area: (string-ascii 100),
    issued-at: uint,
    expires-at: uint,
    active: bool
  }
)

;; Public functions
(define-public (report-incident (location (string-ascii 200)) (description (string-ascii 500)) (incident-type (string-ascii 50)) (priority uint))
  (let
    (
      (incident-id (var-get next-incident-id))
    )
    (asserts! (<= priority PRIORITY-CRITICAL) ERR-INVALID-PRIORITY)
    (asserts! (>= priority PRIORITY-LOW) ERR-INVALID-PRIORITY)
    (asserts! (> (len location) u0) ERR-INVALID-INCIDENT)
    (asserts! (> (len description) u0) ERR-INVALID-INCIDENT)
    
    ;; Create incident
    (map-set incidents
      { incident-id: incident-id }
      {
        reporter: tx-sender,
        location: location,
        description: description,
        incident-type: incident-type,
        priority: priority,
        status: STATUS-REPORTED,
        reported-at: stacks-block-height,
        updated-at: stacks-block-height,
        assigned-resources: (list)
      }
    )
    
    ;; Increment incident ID
    (var-set next-incident-id (+ incident-id u1))
    
    (ok incident-id)
  )
)

(define-public (dispatch-resources (incident-id uint) (resource-ids (list 10 uint)))
  (let
    (
      (incident (unwrap! (map-get? incidents { incident-id: incident-id }) ERR-NOT-FOUND))
    )
    (asserts! (is-authorized-dispatcher tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (< (get status incident) STATUS-RESOLVED) ERR-ALREADY-CLOSED)
    
    ;; Update incident with assigned resources
    (map-set incidents
      { incident-id: incident-id }
      (merge incident {
        status: STATUS-DISPATCHED,
        updated-at: stacks-block-height,
        assigned-resources: resource-ids
      })
    )
    
    ;; Update resource assignments
    (fold update-resource-assignment resource-ids (ok incident-id))
  )
)

(define-public (update-incident-status (incident-id uint) (new-status uint) (update-note (string-ascii 300)))
  (let
    (
      (incident (unwrap! (map-get? incidents { incident-id: incident-id }) ERR-NOT-FOUND))
      (sequence-num (+ (len (get assigned-resources incident)) u1))
    )
    (asserts! (is-authorized-dispatcher tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (<= new-status STATUS-CLOSED) ERR-INVALID-INCIDENT)
    
    ;; Update incident status
    (map-set incidents
      { incident-id: incident-id }
      (merge incident {
        status: new-status,
        updated-at: stacks-block-height
      })
    )
    
    ;; Add update note
    (map-set incident-updates
      { update-id: { incident-id: incident-id, sequence: sequence-num } }
      {
        updater: tx-sender,
        update-text: update-note,
        timestamp: stacks-block-height
      }
    )
    
    (ok true)
  )
)

(define-public (register-resource (resource-type uint) (identifier (string-ascii 50)) (initial-location (string-ascii 200)))
  (let
    (
      (resource-id (var-get next-resource-id))
    )
    (asserts! (is-authorized-dispatcher tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (<= resource-type TYPE-RESCUE) ERR-INVALID-INCIDENT)
    (asserts! (>= resource-type TYPE-POLICE) ERR-INVALID-INCIDENT)
    
    ;; Register resource
    (map-set emergency-resources
      { resource-id: resource-id }
      {
        resource-type: resource-type,
        identifier: identifier,
        status: "available",
        current-location: initial-location,
        assigned-incident: none,
        operator: tx-sender
      }
    )
    
    ;; Increment resource ID
    (var-set next-resource-id (+ resource-id u1))
    
    (ok resource-id)
  )
)

(define-public (issue-public-alert (title (string-ascii 100)) (message (string-ascii 500)) (severity uint) (area (string-ascii 100)) (duration-blocks uint))
  (let
    (
      (alert-id (var-get next-incident-id))
    )
    (asserts! (is-eq tx-sender (var-get system-admin)) ERR-NOT-AUTHORIZED)
    (asserts! (<= severity u5) ERR-INVALID-PRIORITY)
    (asserts! (>= severity u1) ERR-INVALID-PRIORITY)
    
    ;; Create public alert
    (map-set public-alerts
      { alert-id: alert-id }
      {
        title: title,
        message: message,
        severity: severity,
        area: area,
        issued-at: stacks-block-height,
        expires-at: (+ stacks-block-height duration-blocks),
        active: true
      }
    )
    
    (ok alert-id)
  )
)

(define-public (authorize-dispatcher (dispatcher principal) (agency (string-ascii 50)))
  (begin
    (asserts! (is-eq tx-sender (var-get system-admin)) ERR-NOT-AUTHORIZED)
    (map-set authorized-dispatchers
      { dispatcher: dispatcher }
      { authorized: true, agency: agency }
    )
    (ok true)
  )
)

(define-public (update-resource-location (resource-id uint) (new-location (string-ascii 200)))
  (let
    (
      (resource (unwrap! (map-get? emergency-resources { resource-id: resource-id }) ERR-NOT-FOUND))
    )
    (asserts! (is-eq (get operator resource) tx-sender) ERR-NOT-AUTHORIZED)
    
    (map-set emergency-resources
      { resource-id: resource-id }
      (merge resource { current-location: new-location })
    )
    
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-incident (incident-id uint))
  (map-get? incidents { incident-id: incident-id })
)

(define-read-only (get-resource (resource-id uint))
  (map-get? emergency-resources { resource-id: resource-id })
)

(define-read-only (get-public-alert (alert-id uint))
  (map-get? public-alerts { alert-id: alert-id })
)

(define-read-only (is-authorized-dispatcher (user principal))
  (match (map-get? authorized-dispatchers { dispatcher: user })
    some-auth (get authorized some-auth)
    false
  )
)

(define-read-only (get-incident-updates (incident-id uint) (sequence uint))
  (map-get? incident-updates { update-id: { incident-id: incident-id, sequence: sequence } })
)

(define-read-only (is-alert-active (alert-id uint))
  (match (map-get? public-alerts { alert-id: alert-id })
    some-alert (and (get active some-alert) (< stacks-block-height (get expires-at some-alert)))
    false
  )
)

;; Private functions
(define-private (update-resource-assignment (resource-id uint) (result (response uint uint)))
  (match (map-get? emergency-resources { resource-id: resource-id })
    some-resource 
      (begin
        (map-set emergency-resources
          { resource-id: resource-id }
          (merge some-resource {
            status: "dispatched",
            assigned-incident: (some (try! result))
          })
        )
        result
      )
    result
  )
)
