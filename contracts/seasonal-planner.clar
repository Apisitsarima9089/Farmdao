;; Seasonal Planning & Coordination System for FarmDAO
;; Enables farmers to coordinate seasonal activities and labor sharing

;; Error constants
(define-constant ERR_NOT_AUTHORIZED (err u200))
(define-constant ERR_NOT_MEMBER (err u201))
(define-constant ERR_ACTIVITY_NOT_FOUND (err u202))
(define-constant ERR_INVALID_DATE (err u203))
(define-constant ERR_ACTIVITY_COMPLETED (err u204))
(define-constant ERR_LABOR_REQUEST_NOT_FOUND (err u205))
(define-constant ERR_ALREADY_RESPONDED (err u206))
(define-constant ERR_INVALID_HOURS (err u207))
(define-constant ERR_SELF_HELP_NOT_ALLOWED (err u208))

;; Data variables
(define-data-var next-activity-id uint u1)
(define-data-var next-labor-request-id uint u1)

;; Reference to main FarmDAO contract for member verification
(define-constant FARMDAO_CONTRACT .Farmdao)

;; Seasonal activities map
(define-map seasonal-activities uint
  {
    creator: principal,
    title: (string-ascii 100),
    description: (string-ascii 300),
    activity-type: (string-ascii 50), ;; "planting", "harvesting", "maintenance", etc.
    start-date: uint, ;; block height
    end-date: uint,   ;; block height
    location: (string-ascii 100),
    resources-needed: (string-ascii 200),
    status: (string-ascii 20), ;; "planned", "active", "completed", "cancelled"
    participants-needed: uint,
    current-participants: uint,
    created-at: uint
  }
)

;; Labor help requests map
(define-map labor-requests uint
  {
    activity-id: uint,
    requester: principal,
    hours-needed: uint,
    skills-required: (string-ascii 150),
    compensation-offered: uint, ;; STX amount
    deadline: uint,
    status: (string-ascii 20), ;; "open", "filled", "cancelled"
    created-at: uint
  }
)

;; Labor offers/responses map
(define-map labor-offers {request-id: uint, helper: principal}
  {
    hours-offered: uint,
    compensation-requested: uint,
    availability-start: uint,
    availability-end: uint,
    skills-offered: (string-ascii 150),
    offered-at: uint,
    accepted: bool
  }
)

;; Activity participants map
(define-map activity-participants {activity-id: uint, participant: principal} bool)

;; Public functions

;; Create a seasonal activity
(define-public (create-seasonal-activity 
    (title (string-ascii 100))
    (description (string-ascii 300))
    (activity-type (string-ascii 50))
    (start-date uint)
    (end-date uint)
    (location (string-ascii 100))
    (resources-needed (string-ascii 200))
    (participants-needed uint))
  (let (
    (activity-id (var-get next-activity-id))
    (member-check (contract-call? FARMDAO_CONTRACT get-member tx-sender))
  )
    ;; Verify member exists
    (asserts! (is-some member-check) ERR_NOT_MEMBER)
    ;; Validate dates
    (asserts! (> start-date stacks-block-height) ERR_INVALID_DATE)
    (asserts! (> end-date start-date) ERR_INVALID_DATE)
    ;; Create activity
    (map-set seasonal-activities activity-id {
      creator: tx-sender,
      title: title,
      description: description,
      activity-type: activity-type,
      start-date: start-date,
      end-date: end-date,
      location: location,
      resources-needed: resources-needed,
      status: "planned",
      participants-needed: participants-needed,
      current-participants: u1,
      created-at: stacks-block-height
    })
    ;; Add creator as first participant
    (map-set activity-participants {activity-id: activity-id, participant: tx-sender} true)
    ;; Increment activity ID
    (var-set next-activity-id (+ activity-id u1))
    (ok activity-id)
  )
)

;; Join a seasonal activity
(define-public (join-seasonal-activity (activity-id uint))
  (let (
    (activity (unwrap! (map-get? seasonal-activities activity-id) ERR_ACTIVITY_NOT_FOUND))
    (member-check (contract-call? FARMDAO_CONTRACT get-member tx-sender))
    (participant-key {activity-id: activity-id, participant: tx-sender})
  )
    ;; Verify member exists
    (asserts! (is-some member-check) ERR_NOT_MEMBER)
    ;; Check activity is still open
    (asserts! (is-eq (get status activity) "planned") ERR_ACTIVITY_COMPLETED)
    ;; Check not already participant
    (asserts! (is-none (map-get? activity-participants participant-key)) ERR_ALREADY_RESPONDED)
    ;; Check capacity
    (asserts! (< (get current-participants activity) (get participants-needed activity)) ERR_NOT_AUTHORIZED)
    ;; Add participant
    (map-set activity-participants participant-key true)
    ;; Update participant count
    (map-set seasonal-activities activity-id 
      (merge activity {current-participants: (+ (get current-participants activity) u1)}))
    (ok true)
  )
)

;; Create labor help request
(define-public (create-labor-request 
    (activity-id uint)
    (hours-needed uint)
    (skills-required (string-ascii 150))
    (compensation-offered uint)
    (deadline uint))
  (let (
    (request-id (var-get next-labor-request-id))
    (activity (unwrap! (map-get? seasonal-activities activity-id) ERR_ACTIVITY_NOT_FOUND))
    (member-check (contract-call? FARMDAO_CONTRACT get-member tx-sender))
  )
    ;; Verify member exists
    (asserts! (is-some member-check) ERR_NOT_MEMBER)
    ;; Verify user is creator or participant of activity
    (asserts! (or 
      (is-eq tx-sender (get creator activity))
      (is-some (map-get? activity-participants {activity-id: activity-id, participant: tx-sender}))
    ) ERR_NOT_AUTHORIZED)
    ;; Validate inputs
    (asserts! (> hours-needed u0) ERR_INVALID_HOURS)
    (asserts! (> deadline stacks-block-height) ERR_INVALID_DATE)
    ;; Create labor request
    (map-set labor-requests request-id {
      activity-id: activity-id,
      requester: tx-sender,
      hours-needed: hours-needed,
      skills-required: skills-required,
      compensation-offered: compensation-offered,
      deadline: deadline,
      status: "open",
      created-at: stacks-block-height
    })
    ;; Increment request ID
    (var-set next-labor-request-id (+ request-id u1))
    (ok request-id)
  )
)

;; Offer labor help
(define-public (offer-labor-help 
    (request-id uint)
    (hours-offered uint)
    (compensation-requested uint)
    (availability-start uint)
    (availability-end uint)
    (skills-offered (string-ascii 150)))
  (let (
    (labor-request (unwrap! (map-get? labor-requests request-id) ERR_LABOR_REQUEST_NOT_FOUND))
    (member-check (contract-call? FARMDAO_CONTRACT get-member tx-sender))
    (offer-key {request-id: request-id, helper: tx-sender})
  )
    ;; Verify member exists
    (asserts! (is-some member-check) ERR_NOT_MEMBER)
    ;; Cannot help yourself
    (asserts! (not (is-eq tx-sender (get requester labor-request))) ERR_SELF_HELP_NOT_ALLOWED)
    ;; Check request is open
    (asserts! (is-eq (get status labor-request) "open") ERR_ACTIVITY_COMPLETED)
    ;; Check not already offered
    (asserts! (is-none (map-get? labor-offers offer-key)) ERR_ALREADY_RESPONDED)
    ;; Validate inputs
    (asserts! (> hours-offered u0) ERR_INVALID_HOURS)
    (asserts! (> availability-end availability-start) ERR_INVALID_DATE)
    ;; Create offer
    (map-set labor-offers offer-key {
      hours-offered: hours-offered,
      compensation-requested: compensation-requested,
      availability-start: availability-start,
      availability-end: availability-end,
      skills-offered: skills-offered,
      offered-at: stacks-block-height,
      accepted: false
    })
    (ok true)
  )
)

;; Accept labor help offer
(define-public (accept-labor-offer (request-id uint) (helper principal))
  (let (
    (labor-request (unwrap! (map-get? labor-requests request-id) ERR_LABOR_REQUEST_NOT_FOUND))
    (offer-key {request-id: request-id, helper: helper})
    (labor-offer (unwrap! (map-get? labor-offers offer-key) ERR_ACTIVITY_NOT_FOUND))
    (member-check (contract-call? FARMDAO_CONTRACT get-member tx-sender))
  )
    ;; Verify member exists and is requester
    (asserts! (is-some member-check) ERR_NOT_MEMBER)
    (asserts! (is-eq tx-sender (get requester labor-request)) ERR_NOT_AUTHORIZED)
    ;; Check request is still open
    (asserts! (is-eq (get status labor-request) "open") ERR_ACTIVITY_COMPLETED)
    ;; Pay compensation if offered
    (if (> (get compensation-offered labor-request) u0)
      (try! (stx-transfer? (get compensation-offered labor-request) tx-sender helper))
      true
    )
    ;; Mark offer as accepted
    (map-set labor-offers offer-key (merge labor-offer {accepted: true}))
    ;; Mark request as filled
    (map-set labor-requests request-id (merge labor-request {status: "filled"}))
    (ok true)
  )
)

;; Update activity status
(define-public (update-activity-status (activity-id uint) (new-status (string-ascii 20)))
  (let (
    (activity (unwrap! (map-get? seasonal-activities activity-id) ERR_ACTIVITY_NOT_FOUND))
    (member-check (contract-call? FARMDAO_CONTRACT get-member tx-sender))
  )
    ;; Verify member exists and is creator
    (asserts! (is-some member-check) ERR_NOT_MEMBER)
    (asserts! (is-eq tx-sender (get creator activity)) ERR_NOT_AUTHORIZED)
    ;; Update status
    (map-set seasonal-activities activity-id (merge activity {status: new-status}))
    (ok true)
  )
)

;; Read-only functions

;; Get seasonal activity details
(define-read-only (get-seasonal-activity (activity-id uint))
  (map-get? seasonal-activities activity-id)
)

;; Get labor request details
(define-read-only (get-labor-request (request-id uint))
  (map-get? labor-requests request-id)
)

;; Get labor offer details
(define-read-only (get-labor-offer (request-id uint) (helper principal))
  (map-get? labor-offers {request-id: request-id, helper: helper})
)

;; Check if participant is in activity
(define-read-only (is-activity-participant (activity-id uint) (participant principal))
  (is-some (map-get? activity-participants {activity-id: activity-id, participant: participant}))
)

;; Get current activity and request IDs
(define-read-only (get-system-info)
  {
    next-activity-id: (var-get next-activity-id),
    next-labor-request-id: (var-get next-labor-request-id)
  }
)
