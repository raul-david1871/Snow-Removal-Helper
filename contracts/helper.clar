;; ===========================================
;; SNOW REMOVAL HELPER - MAIN CONTRACT
;; ===========================================
;; Winter service coordination system for elderly/disabled neighbors
;; Handles service requests, weather alerts, and volunteer coordination

;; ===========================================
;; CONSTANTS & ERROR CODES
;; ===========================================

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-status (err u104))
(define-constant err-already-assigned (err u105))
(define-constant err-invalid-priority (err u106))

;; Service request statuses
(define-constant status-pending u1)
(define-constant status-assigned u2)
(define-constant status-in-progress u3)
(define-constant status-completed u4)
(define-constant status-cancelled u5)

;; Priority levels
(define-constant priority-low u1)
(define-constant priority-medium u2)
(define-constant priority-high u3)
(define-constant priority-urgent u4)

;; ===========================================
;; DATA STRUCTURES
;; ===========================================

;; Service request structure
(define-map service-requests
  { request-id: uint }
  {
    requester: principal,
    address: (string-ascii 200),
    description: (string-ascii 500),
    priority: uint,
    status: uint,
    assigned-volunteer: (optional principal),
    created-at: uint,
    completed-at: (optional uint),
    weather-alert-level: uint
  }
)

;; Volunteer profiles
(define-map volunteers
  { volunteer: principal }
  {
    name: (string-ascii 100),
    contact: (string-ascii 100),
    available: bool,
    active-requests: uint,
    completed-services: uint,
    registered-at: uint
  }
)

;; Requester profiles (elderly/disabled neighbors)
(define-map service-requesters
  { requester: principal }
  {
    name: (string-ascii 100),
    address: (string-ascii 200),
    contact: (string-ascii 100),
    accessibility-needs: (string-ascii 300),
    priority-status: uint,
    registered-at: uint
  }
)

;; Weather alerts
(define-map weather-alerts
  { alert-id: uint }
  {
    severity: uint,
    description: (string-ascii 300),
    active: bool,
    created-at: uint,
    expires-at: uint
  }
)

;; ===========================================
;; DATA VARIABLES
;; ===========================================

(define-data-var next-request-id uint u1)
(define-data-var next-alert-id uint u1)
(define-data-var total-volunteers uint u0)
(define-data-var total-requesters uint u0)
(define-data-var emergency-mode bool false)

;; ===========================================
;; REGISTRATION FUNCTIONS
;; ===========================================

;; Register as a volunteer
(define-public (register-volunteer (name (string-ascii 100)) (contact (string-ascii 100)))
  (let ((volunteer tx-sender))
    (asserts! (is-none (map-get? volunteers { volunteer: volunteer })) err-already-exists)
    (map-set volunteers
      { volunteer: volunteer }
      {
        name: name,
        contact: contact,
        available: true,
        active-requests: u0,
        completed-services: u0,
        registered-at: stacks-block-height
      }
    )
    (var-set total-volunteers (+ (var-get total-volunteers) u1))
    (ok volunteer)
  )
)

;; Register as a service requester
(define-public (register-requester
  (name (string-ascii 100))
  (address (string-ascii 200))
  (contact (string-ascii 100))
  (accessibility-needs (string-ascii 300))
  (priority-status uint))
  (let ((requester tx-sender))
    (asserts! (is-none (map-get? service-requesters { requester: requester })) err-already-exists)
    (asserts! (<= priority-status priority-urgent) err-invalid-priority)
    (map-set service-requesters
      { requester: requester }
      {
        name: name,
        address: address,
        contact: contact,
        accessibility-needs: accessibility-needs,
        priority-status: priority-status,
        registered-at: stacks-block-height
      }
    )
    (var-set total-requesters (+ (var-get total-requesters) u1))
    (ok requester)
  )
)

;; ===========================================
;; SERVICE REQUEST FUNCTIONS
;; ===========================================

;; Create a service request
(define-public (create-service-request
  (address (string-ascii 200))
  (description (string-ascii 500))
  (priority uint))
  (let (
    (request-id (var-get next-request-id))
    (requester tx-sender)
    (current-weather-level (get-current-weather-alert-level))
  )
    (asserts! (is-some (map-get? service-requesters { requester: requester })) err-unauthorized)
    (asserts! (<= priority priority-urgent) err-invalid-priority)

    (map-set service-requests
      { request-id: request-id }
      {
        requester: requester,
        address: address,
        description: description,
        priority: priority,
        status: status-pending,
        assigned-volunteer: none,
        created-at: stacks-block-height,
        completed-at: none,
        weather-alert-level: current-weather-level
      }
    )

    (var-set next-request-id (+ request-id u1))
    (ok request-id)
  )
)

;; Volunteer accepts a service request
(define-public (accept-service-request (request-id uint))
  (let (
    (volunteer tx-sender)
    (request (unwrap! (map-get? service-requests { request-id: request-id }) err-not-found))
    (volunteer-profile (unwrap! (map-get? volunteers { volunteer: volunteer }) err-unauthorized))
  )
    (asserts! (get available volunteer-profile) err-unauthorized)
    (asserts! (is-eq (get status request) status-pending) err-invalid-status)
    (asserts! (is-none (get assigned-volunteer request)) err-already-assigned)

    ;; Update request status
    (map-set service-requests
      { request-id: request-id }
      (merge request {
        status: status-assigned,
        assigned-volunteer: (some volunteer)
      })
    )

    ;; Update volunteer profile
    (map-set volunteers
      { volunteer: volunteer }
      (merge volunteer-profile {
        active-requests: (+ (get active-requests volunteer-profile) u1)
      })
    )

    (ok request-id)
  )
)

;; Mark service as in progress
(define-public (start-service (request-id uint))
  (let (
    (volunteer tx-sender)
    (request (unwrap! (map-get? service-requests { request-id: request-id }) err-not-found))
  )
    (asserts! (is-eq (some volunteer) (get assigned-volunteer request)) err-unauthorized)
    (asserts! (is-eq (get status request) status-assigned) err-invalid-status)

    (map-set service-requests
      { request-id: request-id }
      (merge request { status: status-in-progress })
    )

    (ok request-id)
  )
)

;; Complete a service request
(define-public (complete-service (request-id uint))
  (let (
    (volunteer tx-sender)
    (request (unwrap! (map-get? service-requests { request-id: request-id }) err-not-found))
    (volunteer-profile (unwrap! (map-get? volunteers { volunteer: volunteer }) err-unauthorized))
  )
    (asserts! (is-eq (some volunteer) (get assigned-volunteer request)) err-unauthorized)
    (asserts! (is-eq (get status request) status-in-progress) err-invalid-status)

    ;; Update request as completed
    (map-set service-requests
      { request-id: request-id }
      (merge request {
        status: status-completed,
        completed-at: (some stacks-block-height)
      })
    )

    ;; Update volunteer stats
    (map-set volunteers
      { volunteer: volunteer }
      (merge volunteer-profile {
        active-requests: (- (get active-requests volunteer-profile) u1),
        completed-services: (+ (get completed-services volunteer-profile) u1)
      })
    )

    (ok request-id)
  )
)

;; ===========================================
;; WEATHER ALERT FUNCTIONS
;; ===========================================

;; Create weather alert (owner only)
(define-public (create-weather-alert
  (severity uint)
  (description (string-ascii 300))
  (duration-blocks uint))
  (let ((alert-id (var-get next-alert-id)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= severity priority-urgent) err-invalid-priority)

    (map-set weather-alerts
      { alert-id: alert-id }
      {
        severity: severity,
        description: description,
        active: true,
        created-at: stacks-block-height,
        expires-at: (+ stacks-block-height duration-blocks)
      }
    )

    (var-set next-alert-id (+ alert-id u1))

    ;; Activate emergency mode for high severity alerts
    (if (>= severity priority-high)
      (var-set emergency-mode true)
      true
    )

    (ok alert-id)
  )
)

;; Deactivate weather alert
(define-public (deactivate-weather-alert (alert-id uint))
  (let ((alert (unwrap! (map-get? weather-alerts { alert-id: alert-id }) err-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (get active alert) err-invalid-status)

    (map-set weather-alerts
      { alert-id: alert-id }
      (merge alert { active: false })
    )

    (ok alert-id)
  )
)

;; ===========================================
;; VOLUNTEER MANAGEMENT FUNCTIONS
;; ===========================================

;; Toggle volunteer availability
(define-public (toggle-availability)
  (let (
    (volunteer tx-sender)
    (profile (unwrap! (map-get? volunteers { volunteer: volunteer }) err-unauthorized))
  )
    (map-set volunteers
      { volunteer: volunteer }
      (merge profile { available: (not (get available profile)) })
    )
    (ok (not (get available profile)))
  )
)

;; ===========================================
;; READ-ONLY FUNCTIONS
;; ===========================================

;; Get service request details
(define-read-only (get-service-request (request-id uint))
  (map-get? service-requests { request-id: request-id })
)

;; Get volunteer profile
(define-read-only (get-volunteer (volunteer principal))
  (map-get? volunteers { volunteer: volunteer })
)

;; Get requester profile
(define-read-only (get-requester (requester principal))
  (map-get? service-requesters { requester: requester })
)

;; Get weather alert
(define-read-only (get-weather-alert (alert-id uint))
  (map-get? weather-alerts { alert-id: alert-id })
)

;; Get current weather alert level (highest active alert)
(define-read-only (get-current-weather-alert-level)
  (if (var-get emergency-mode) priority-urgent priority-low)
)

;; Get system stats
(define-read-only (get-system-stats)
  {
    total-volunteers: (var-get total-volunteers),
    total-requesters: (var-get total-requesters),
    next-request-id: (var-get next-request-id),
    emergency-mode: (var-get emergency-mode),
    current-block: stacks-block-height
  }
)

;; Check if volunteer is available
(define-read-only (is-volunteer-available (volunteer principal))
  (match (map-get? volunteers { volunteer: volunteer })
    profile (get available profile)
    false
  )
)

;; Get pending requests count
(define-read-only (get-pending-requests-count)
  ;; This would require iteration in a full implementation
  ;; For now, return a placeholder
  u0
)

;; ===========================================
;; ADMIN FUNCTIONS
;; ===========================================

;; Toggle emergency mode (owner only)
(define-public (toggle-emergency-mode)
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set emergency-mode (not (var-get emergency-mode)))
    (ok (var-get emergency-mode))
  )
)

;; Cancel service request (owner or requester only)
(define-public (cancel-service-request (request-id uint))
  (let (
    (request (unwrap! (map-get? service-requests { request-id: request-id }) err-not-found))
    (requester (get requester request))
  )
    (asserts! (or (is-eq tx-sender contract-owner) (is-eq tx-sender requester)) err-unauthorized)
    (asserts! (not (is-eq (get status request) status-completed)) err-invalid-status)

    ;; Update request status
    (map-set service-requests
      { request-id: request-id }
      (merge request { status: status-cancelled })
    )

    ;; If assigned, update volunteer's active request count
    (match (get assigned-volunteer request)
      volunteer-principal (let ((volunteer-profile (unwrap! (map-get? volunteers { volunteer: volunteer-principal }) err-not-found)))
        (map-set volunteers
          { volunteer: volunteer-principal }
          (merge volunteer-profile {
            active-requests: (if (> (get active-requests volunteer-profile) u0)
                               (- (get active-requests volunteer-profile) u1)
                               u0)
          })
        )
      )
      true
    )

    (ok request-id)
  )
)
