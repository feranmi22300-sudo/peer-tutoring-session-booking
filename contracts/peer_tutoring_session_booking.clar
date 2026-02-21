;; title: peer_tutoring_session_booking
;; version: 1.0.0
;; summary: Smart contract for Peer Tutoring Session Booking

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-TIME u400)
(define-constant ERR-ALREADY-BOOKED u409)
(define-constant ERR-INSUFFICIENT-BALANCE u402)

(define-data-var session-counter uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map sessions { session-id: uint } { tutor: principal, student: principal, subject: (string-ascii 50), start-block: uint, end-block: uint, rate-stx: uint, status: (string-ascii 20) })

(define-map tutor-availability { tutor: principal } { available: bool, hourly-rate-stx: uint, bio: (string-ascii 200) })

(define-map session-payments { session-id: uint } { paid: bool, amount: uint, paid-at-block: uint })

(define-map user-ratings { rater: principal, ratee: principal } { rating: uint, review: (string-ascii 256) })

(define-public (register-tutor (hourly-rate-stx uint) (bio (string-ascii 200)))
  (begin
    (asserts! (> hourly-rate-stx u0) (err ERR-INVALID-TIME))
    (map-set tutor-availability { tutor: tx-sender } { available: true, hourly-rate-stx: hourly-rate-stx, bio: bio })
    (ok true)
  )
)

(define-public (book-session (tutor principal) (subject (string-ascii 50)) (start-block uint) (duration-blocks uint))
  (let (
    (session-id (var-get session-counter))
    (tutor-info (map-get? tutor-availability { tutor: tutor }))
    (end-block (+ start-block duration-blocks))
  )
    (asserts! (is-some tutor-info) (err ERR-NOT-FOUND))
    (asserts! (> start-block burn-block-height) (err ERR-INVALID-TIME))
    (asserts! (> duration-blocks u0) (err ERR-INVALID-TIME))
    (let (
      (rate-stx (get hourly-rate-stx (unwrap! tutor-info (err ERR-NOT-FOUND))))
    )
      (map-set sessions { session-id: session-id } { tutor: tutor, student: tx-sender, subject: subject, start-block: start-block, end-block: end-block, rate-stx: rate-stx, status: "booked" })
      (map-set session-payments { session-id: session-id } { paid: false, amount: rate-stx, paid-at-block: u0 })
      (var-set session-counter (+ session-id u1))
      (ok session-id)
    )
  )
)

(define-public (pay-for-session (session-id uint))
  (let (
    (session (map-get? sessions { session-id: session-id }))
    (payment (map-get? session-payments { session-id: session-id }))
  )
    (asserts! (is-some session) (err ERR-NOT-FOUND))
    (asserts! (is-some payment) (err ERR-NOT-FOUND))
    (let (
      (sess (unwrap! session (err ERR-NOT-FOUND)))
      (pay (unwrap! payment (err ERR-NOT-FOUND)))
    )
      (asserts! (is-eq (get student sess) tx-sender) (err ERR-UNAUTHORIZED))
      (asserts! (not (get paid pay)) (err ERR-ALREADY-BOOKED))
      (try! (stx-transfer? (get amount pay) tx-sender (get tutor sess)))
      (map-set session-payments { session-id: session-id } { paid: true, amount: (get amount pay), paid-at-block: burn-block-height })
      (map-set sessions { session-id: session-id } { tutor: (get tutor sess), student: (get student sess), subject: (get subject sess), start-block: (get start-block sess), end-block: (get end-block sess), rate-stx: (get rate-stx sess), status: "paid" })
      (ok true)
    )
  )
)

(define-public (complete-session (session-id uint))
  (let (
    (session (map-get? sessions { session-id: session-id }))
  )
    (asserts! (is-some session) (err ERR-NOT-FOUND))
    (let (
      (sess (unwrap! session (err ERR-NOT-FOUND)))
    )
      (asserts! (is-eq (get tutor sess) tx-sender) (err ERR-UNAUTHORIZED))
      (map-set sessions { session-id: session-id } { tutor: (get tutor sess), student: (get student sess), subject: (get subject sess), start-block: (get start-block sess), end-block: (get end-block sess), rate-stx: (get rate-stx sess), status: "completed" })
      (ok true)
    )
  )
)

(define-public (rate-user (ratee principal) (rating uint) (review (string-ascii 256)))
  (begin
    (asserts! (<= rating u5) (err ERR-INVALID-TIME))
    (map-set user-ratings { rater: tx-sender, ratee: ratee } { rating: rating, review: review })
    (ok true)
  )
)

(define-read-only (get-session (session-id uint))
  (map-get? sessions { session-id: session-id })
)

(define-read-only (get-tutor-profile (tutor principal))
  (map-get? tutor-availability { tutor: tutor })
)

(define-read-only (get-session-payment-status (session-id uint))
  (map-get? session-payments { session-id: session-id })
)
