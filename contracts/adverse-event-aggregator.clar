;; Adverse Event Aggregator Contract
;; Real-time pharmaceutical adverse event reporting, pattern analysis, and recall coordination

;; Error constants
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_NOT_FOUND (err u101))
(define-constant ERR_INVALID (err u102))
(define-constant ERR_ALREADY_RECALLED (err u103))
(define-constant ERR_THRESHOLD_NOT_MET (err u104))

;; Data variables
(define-data-var product-count uint u0)
(define-data-var event-count uint u0)
(define-data-var alert-count uint u0)

;; Contract admin
(define-constant contract-admin tx-sender)

;; Registered pharmaceutical products
(define-map products
  { product-id: uint }
  {
    manufacturer: principal,
    name: (string-ascii 100),
    batch-number: (string-ascii 50),
    alert-threshold: uint,
    event-count: uint,
    recall-status: (string-ascii 20),
    is-active: bool
  }
)

;; Adverse event reports
(define-map adverse-events
  { event-id: uint }
  {
    product-id: uint,
    reporter: (optional principal),
    severity: (string-ascii 20),
    description: (string-ascii 500),
    reported-at: uint,
    verified: bool
  }
)

;; Safety alerts
(define-map safety-alerts
  { alert-id: uint }
  {
    product-id: uint,
    alert-type: (string-ascii 50),
    event-count: uint,
    severity-level: uint,
    issued-at: uint,
    message: (string-ascii 300)
  }
)

;; Authorized reporters (healthcare providers)
(define-map authorized-reporters
  { reporter: principal }
  { authorized: bool }
)

;; Read-only functions
(define-read-only (get-product (product-id uint))
  (map-get? products { product-id: product-id })
)

(define-read-only (get-event (event-id uint))
  (map-get? adverse-events { event-id: event-id })
)

(define-read-only (get-alert (alert-id uint))
  (map-get? safety-alerts { alert-id: alert-id })
)

(define-read-only (is-authorized-reporter (reporter principal))
  (default-to false (get authorized (map-get? authorized-reporters { reporter: reporter })))
)

(define-read-only (get-product-count) (ok (var-get product-count)))
(define-read-only (get-event-count) (ok (var-get event-count)))
(define-read-only (get-alert-count) (ok (var-get alert-count)))

;; Public functions

;; Register pharmaceutical product
(define-public (register-product
  (name (string-ascii 100))
  (batch-number (string-ascii 50))
  (alert-threshold uint)
)
  (let ((new-id (+ (var-get product-count) u1)))
    (asserts! (> alert-threshold u0) ERR_INVALID)
    (map-set products { product-id: new-id }
      { manufacturer: tx-sender,
        name: name,
        batch-number: batch-number,
        alert-threshold: alert-threshold,
        event-count: u0,
        recall-status: "active",
        is-active: true })
    (var-set product-count new-id)
    (ok new-id)
  )
)

;; Report adverse event
(define-public (report-adverse-event
  (product-id uint)
  (severity (string-ascii 20))
  (description (string-ascii 500))
  (anonymous bool)
)
  (let (
        (prod (unwrap! (get-product product-id) ERR_NOT_FOUND))
        (new-event-id (+ (var-get event-count) u1))
        (reporter-principal (if anonymous none (some tx-sender)))
      )
    (asserts! (get is-active prod) ERR_INVALID)
    (map-set adverse-events { event-id: new-event-id }
      { product-id: product-id,
        reporter: reporter-principal,
        severity: severity,
        description: description,
        reported-at: stacks-block-height,
        verified: false })
    (map-set products { product-id: product-id }
      (merge prod { event-count: (+ (get event-count prod) u1) }))
    (var-set event-count new-event-id)
    (try! (check-and-trigger-alert product-id))
    (ok new-event-id)
  )
)

;; Check if alert threshold met and trigger alert
(define-private (check-and-trigger-alert (product-id uint))
  (let ((prod (unwrap! (get-product product-id) ERR_NOT_FOUND)))
    (if (>= (get event-count prod) (get alert-threshold prod))
      (trigger-safety-alert product-id)
      (ok false)
    )
  )
)

;; Trigger safety alert
(define-private (trigger-safety-alert (product-id uint))
  (let (
        (prod (unwrap! (get-product product-id) ERR_NOT_FOUND))
        (new-alert-id (+ (var-get alert-count) u1))
      )
    (map-set safety-alerts { alert-id: new-alert-id }
      { product-id: product-id,
        alert-type: "threshold-exceeded",
        event-count: (get event-count prod),
        severity-level: u3,
        issued-at: stacks-block-height,
        message: "Adverse event threshold exceeded - investigation required" })
    (var-set alert-count new-alert-id)
    (ok true)
  )
)

;; Initiate product recall
(define-public (initiate-recall (product-id uint) (reason (string-ascii 300)))
  (let ((prod (unwrap! (get-product product-id) ERR_NOT_FOUND)))
    (asserts! (is-eq tx-sender (get manufacturer prod)) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq (get recall-status prod) "recalled")) ERR_ALREADY_RECALLED)
    (map-set products { product-id: product-id }
      (merge prod { recall-status: "recalled", is-active: false }))
    (let ((new-alert-id (+ (var-get alert-count) u1)))
      (map-set safety-alerts { alert-id: new-alert-id }
        { product-id: product-id,
          alert-type: "product-recall",
          event-count: (get event-count prod),
          severity-level: u5,
          issued-at: stacks-block-height,
          message: reason })
      (var-set alert-count new-alert-id)
    )
    (ok true)
  )
)

;; Verify adverse event (by authorized personnel)
(define-public (verify-event (event-id uint))
  (let ((evt (unwrap! (get-event event-id) ERR_NOT_FOUND)))
    (asserts! (is-eq tx-sender contract-admin) ERR_UNAUTHORIZED)
    (map-set adverse-events { event-id: event-id }
      (merge evt { verified: true }))
    (ok true)
  )
)

;; Authorize reporter
(define-public (authorize-reporter (reporter principal))
  (begin
    (asserts! (is-eq tx-sender contract-admin) ERR_UNAUTHORIZED)
    (map-set authorized-reporters { reporter: reporter } { authorized: true })
    (ok true)
  )
)

;; Revoke reporter authorization
(define-public (revoke-reporter (reporter principal))
  (begin
    (asserts! (is-eq tx-sender contract-admin) ERR_UNAUTHORIZED)
    (map-set authorized-reporters { reporter: reporter } { authorized: false })
    (ok true)
  )
)

;; Update alert threshold
(define-public (update-alert-threshold (product-id uint) (new-threshold uint))
  (let ((prod (unwrap! (get-product product-id) ERR_NOT_FOUND)))
    (asserts! (is-eq tx-sender (get manufacturer prod)) ERR_UNAUTHORIZED)
    (asserts! (> new-threshold u0) ERR_INVALID)
    (map-set products { product-id: product-id }
      (merge prod { alert-threshold: new-threshold }))
    (ok true)
  )
)

;; title: adverse-event-aggregator
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

