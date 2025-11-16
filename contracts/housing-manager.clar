
(define-map rooms
  { room-id: uint }
  { building: (string-ascii 32), room-number: (string-ascii 16), capacity: uint, assigned-student: (optional principal) }
)

(define-map student-assignments
  { student-id: principal }
  { room-id: uint, move-in-date: uint, move-out-date: uint, status: (string-ascii 16) }
)

(define-map maintenance-requests
  { request-id: uint }
  { room-id: uint, requestor: principal, issue-type: (string-ascii 64), status: (string-ascii 16), resolved: bool }
)

(define-map community-events
  { event-id: uint }
  { event-name: (string-ascii 64), date: uint, location: (string-ascii 32), attendees: uint }
)

(define-data-var next-room-id uint u0)
(define-data-var next-request-id uint u0)
(define-data-var next-event-id uint u0)
(define-data-var housing-admin principal tx-sender)

(define-public (register-room (building (string-ascii 32)) (room-number (string-ascii 16)) (capacity uint))
  (begin
    (asserts! (> capacity u0) (err u1))
    (asserts! (is-eq tx-sender (var-get housing-admin)) (err u2))
    (let ((room-id (var-get next-room-id)))
      (begin
        (map-set rooms { room-id: room-id }
          { building: building, room-number: room-number, capacity: capacity, assigned-student: none }
        )
        (var-set next-room-id (+ room-id u1))
        (ok room-id)
      )
    )
  )
)

(define-public (assign-room (room-id uint) (student-id principal) (move-in-date uint) (move-out-date uint))
  (begin
    (asserts! (is-some (map-get? rooms { room-id: room-id })) (err u3))
    (asserts! (is-eq tx-sender (var-get housing-admin)) (err u2))
    (asserts! (> move-out-date move-in-date) (err u4))
    (let ((room-data (unwrap! (map-get? rooms { room-id: room-id }) (err u3))))
      (begin
        (map-set rooms { room-id: room-id }
          { building: (get building room-data), room-number: (get room-number room-data), capacity: (get capacity room-data), assigned-student: (some student-id) }
        )
        (map-set student-assignments { student-id: student-id }
          { room-id: room-id, move-in-date: move-in-date, move-out-date: move-out-date, status: "active" }
        )
        (ok true)
      )
    )
  )
)

(define-public (submit-maintenance-request (room-id uint) (issue-type (string-ascii 64)))
  (begin
    (asserts! (is-some (map-get? rooms { room-id: room-id })) (err u3))
    (asserts! (> (len issue-type) u0) (err u5))
    (let ((request-id (var-get next-request-id)))
      (begin
        (map-set maintenance-requests { request-id: request-id }
          { room-id: room-id, requestor: tx-sender, issue-type: issue-type, status: "pending", resolved: false }
        )
        (var-set next-request-id (+ request-id u1))
        (ok request-id)
      )
    )
  )
)

(define-public (resolve-maintenance (request-id uint))
  (begin
    (asserts! (is-some (map-get? maintenance-requests { request-id: request-id })) (err u6))
    (asserts! (is-eq tx-sender (var-get housing-admin)) (err u2))
    (let ((request (unwrap! (map-get? maintenance-requests { request-id: request-id }) (err u6))))
      (ok (map-set maintenance-requests { request-id: request-id }
        { room-id: (get room-id request), requestor: (get requestor request), issue-type: (get issue-type request), status: "resolved", resolved: true }
      ))
    )
  )
)

(define-public (create-community-event (event-name (string-ascii 64)) (date uint) (location (string-ascii 32)) (expected-attendees uint))
  (begin
    (asserts! (is-eq tx-sender (var-get housing-admin)) (err u2))
    (asserts! (> (len event-name) u0) (err u7))
    (let ((event-id (var-get next-event-id)))
      (begin
        (map-set community-events { event-id: event-id }
          { event-name: event-name, date: date, location: location, attendees: expected-attendees }
        )
        (var-set next-event-id (+ event-id u1))
        (ok event-id)
      )
    )
  )
)

(define-read-only (get-room (room-id uint))
  (map-get? rooms { room-id: room-id })
)

(define-read-only (get-student-assignment (student-id principal))
  (map-get? student-assignments { student-id: student-id })
)

(define-read-only (get-maintenance-request (request-id uint))
  (map-get? maintenance-requests { request-id: request-id })
)

(define-read-only (get-community-event (event-id uint))
  (map-get? community-events { event-id: event-id })
)

(define-read-only (get-housing-admin)
  (var-get housing-admin)
)

