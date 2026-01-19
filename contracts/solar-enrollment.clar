
;; Solar Enrollment Smart Contract
;; Subscriber acquisition platform for community solar marketing initiatives
;; Manages campaign management, lead generation, enrollment, and customer lifecycle

;; constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-INVALID-CAMPAIGN (err u101))
(define-constant ERR-INVALID-LEAD (err u102))
(define-constant ERR-ALREADY-ENROLLED (err u103))
(define-constant ERR-ENROLLMENT-CLOSED (err u104))
(define-constant ERR-INACTIVE-CAMPAIGN (err u105))

;; data vars
(define-data-var total-campaigns uint u0)
(define-data-var total-leads uint u0)
(define-data-var total-enrollments uint u0)

;; data maps
(define-map campaigns
  { campaign-id: uint }
  {
    name: (string-ascii 100),
    description: (string-ascii 256),
    target-subscribers: uint,
    current-subscribers: uint,
    active: bool
  }
)

(define-map leads
  { lead-id: uint }
  {
    campaign-id: uint,
    prospect-name: (string-ascii 100),
    contact-info: (string-ascii 256),
    lead-source: (string-ascii 50),
    captured-date: uint,
    qualified: bool
  }
)

(define-map enrollments
  { enrollment-id: uint }
  {
    lead-id: uint,
    campaign-id: uint,
    subscriber: principal,
    enrollment-date: uint,
    subscription-amount: uint,
    status: (string-ascii 20)
  }
)

(define-map campaign-performance
  { campaign-id: uint }
  {
    leads-generated: uint,
    conversion-rate: uint,
    revenue-generated: uint
  }
)

(define-map customer-service-tickets
  { ticket-id: uint }
  {
    enrollment-id: uint,
    issue-type: (string-ascii 100),
    status: (string-ascii 20),
    created-date: uint
  }
)

;; public functions
(define-public (create-campaign (name (string-ascii 100)) (description (string-ascii 256)) (target-subscribers uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (let ((campaign-id (var-get total-campaigns)))
      (map-set campaigns
        { campaign-id: campaign-id }
        {
          name: name,
          description: description,
          target-subscribers: target-subscribers,
          current-subscribers: u0,
          active: true
        }
      )
      (map-set campaign-performance
        { campaign-id: campaign-id }
        {
          leads-generated: u0,
          conversion-rate: u0,
          revenue-generated: u0
        }
      )
      (var-set total-campaigns (+ campaign-id u1))
      (ok campaign-id)
    )
  )
)

(define-public (capture-lead (campaign-id uint) (prospect-name (string-ascii 100)) (contact-info (string-ascii 256)) (lead-source (string-ascii 50)))
  (begin
    (asserts! (is-some (map-get? campaigns { campaign-id: campaign-id })) ERR-INVALID-CAMPAIGN)
    (let ((lead-id (var-get total-leads))
          (perf (unwrap-panic (map-get? campaign-performance { campaign-id: campaign-id }))))
      (map-set leads
        { lead-id: lead-id }
        {
          campaign-id: campaign-id,
          prospect-name: prospect-name,
          contact-info: contact-info,
          lead-source: lead-source,
          captured-date: u0,
          qualified: false
        }
      )
      (map-set campaign-performance
        { campaign-id: campaign-id }
        {
          leads-generated: (+ (get leads-generated perf) u1),
          conversion-rate: (get conversion-rate perf),
          revenue-generated: (get revenue-generated perf)
        }
      )
      (var-set total-leads (+ lead-id u1))
      (ok lead-id)
    )
  )
)

(define-public (qualify-lead (lead-id uint))
  (begin
    (asserts! (is-some (map-get? leads { lead-id: lead-id })) ERR-INVALID-LEAD)
    (let ((lead (unwrap-panic (map-get? leads { lead-id: lead-id }))))
      (map-set leads
        { lead-id: lead-id }
        {
          campaign-id: (get campaign-id lead),
          prospect-name: (get prospect-name lead),
          contact-info: (get contact-info lead),
          lead-source: (get lead-source lead),
          captured-date: u0,
          qualified: true
        }
      )
      (ok true)
    )
  )
)

(define-public (enroll-subscriber (lead-id uint) (subscription-amount uint))
  (begin
    (asserts! (is-some (map-get? leads { lead-id: lead-id })) ERR-INVALID-LEAD)
    (let ((lead (unwrap-panic (map-get? leads { lead-id: lead-id })))
          (enrollment-id (var-get total-enrollments))
          (campaign (unwrap-panic (map-get? campaigns { campaign-id: (get campaign-id lead) }))))
      (asserts! (get active campaign) ERR-ENROLLMENT-CLOSED)
      (asserts! (get qualified lead) ERR-INVALID-LEAD)
      (map-set enrollments
        { enrollment-id: enrollment-id }
        {
          lead-id: lead-id,
          campaign-id: (get campaign-id lead),
          subscriber: tx-sender,
          enrollment-date: u0,
          subscription-amount: subscription-amount,
          status: "active"
        }
      )
      (var-set total-enrollments (+ enrollment-id u1))
      (ok enrollment-id)
    )
  )
)

(define-public (create-support-ticket (enrollment-id uint) (issue-type (string-ascii 100)))
  (begin
    (asserts! (is-some (map-get? enrollments { enrollment-id: enrollment-id })) ERR-INVALID-LEAD)
    (let ((ticket-id (var-get total-campaigns)))
      (map-set customer-service-tickets
        { ticket-id: ticket-id }
        {
          enrollment-id: enrollment-id,
          issue-type: issue-type,
          status: "open",
          created-date: u0
        }
      )
      (ok ticket-id)
    )
  )
)

;; read only functions
(define-read-only (get-campaign (campaign-id uint))
  (map-get? campaigns { campaign-id: campaign-id })
)

(define-read-only (get-lead (lead-id uint))
  (map-get? leads { lead-id: lead-id })
)

(define-read-only (get-enrollment (enrollment-id uint))
  (map-get? enrollments { enrollment-id: enrollment-id })
)

(define-read-only (get-campaign-performance (campaign-id uint))
  (map-get? campaign-performance { campaign-id: campaign-id })
)

(define-read-only (get-support-ticket (ticket-id uint))
  (map-get? customer-service-tickets { ticket-id: ticket-id })
)

(define-read-only (get-total-campaigns)
  (var-get total-campaigns)
)

