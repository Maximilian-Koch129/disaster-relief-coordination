;; title: relief-resource-manager
;; version: 1.0.0
;; summary: Tracks disaster relief resources with transparent allocation
;; description: Manages volunteer coordination and skill matching, handles transparent fund
;;              allocation with accountability measures, provides real-time impact reporting.

(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_NOT_FOUND (err u101))
(define-constant ERR_INSUFFICIENT_FUNDS (err u102))
(define-constant ERR_INVALID_AMOUNT (err u103))

(define-constant RESOURCE_TYPE_FOOD u1)
(define-constant RESOURCE_TYPE_WATER u2)
(define-constant RESOURCE_TYPE_MEDICAL u3)
(define-constant RESOURCE_TYPE_SHELTER u4)
(define-constant RESOURCE_TYPE_FUNDS u5)

(define-data-var total-disasters uint u0)
(define-data-var total-donations uint u0)
(define-data-var total-volunteers uint u0)
(define-data-var total-distributions uint u0)

(define-map disasters
  uint
  {
    disaster-id: uint,
    name: (string-ascii 100),
    location: (string-ascii 100),
    disaster-type: (string-ascii 50),
    severity: uint,
    declared-at: uint,
    active: bool,
    funds-needed: uint,
    funds-received: uint
  }
)

(define-map donations
  uint
  {
    donation-id: uint,
    donor: principal,
    disaster-id: uint,
    amount: uint,
    resource-type: uint,
    donated-at: uint,
    allocated: bool
  }
)

(define-map volunteers
  principal
  {
    name: (string-ascii 100),
    skills: (string-ascii 200),
    registered-at: uint,
    deployments: uint,
    active: bool
  }
)

(define-map volunteer-deployments
  { volunteer: principal, disaster-id: uint }
  {
    deployed-at: uint,
    role: (string-ascii 100),
    status: (string-ascii 50),
    hours-contributed: uint
  }
)

(define-map resource-distributions
  uint
  {
    distribution-id: uint,
    disaster-id: uint,
    resource-type: uint,
    amount: uint,
    beneficiaries: uint,
    distributed-at: uint,
    verified: bool
  }
)

(define-map impact-reports
  { disaster-id: uint, report-id: uint }
  {
    people-helped: uint,
    resources-distributed: uint,
    volunteers-deployed: uint,
    reported-at: uint,
    reporter: principal
  }
)

(define-public (declare-disaster
    (name (string-ascii 100))
    (location (string-ascii 100))
    (disaster-type (string-ascii 50))
    (severity uint)
    (funds-needed uint)
  )
  (let
    (
      (disaster-id (+ (var-get total-disasters) u1))
    )
    (map-set disasters disaster-id {
      disaster-id: disaster-id,
      name: name,
      location: location,
      disaster-type: disaster-type,
      severity: severity,
      declared-at: burn-block-height,
      active: true,
      funds-needed: funds-needed,
      funds-received: u0
    })
    (var-set total-disasters disaster-id)
    (ok disaster-id)
  )
)

(define-public (donate-resources
    (disaster-id uint)
    (amount uint)
    (resource-type uint)
  )
  (let
    (
      (donor tx-sender)
      (disaster (unwrap! (map-get? disasters disaster-id) ERR_NOT_FOUND))
      (donation-id (+ (var-get total-donations) u1))
    )
    (asserts! (get active disaster) ERR_NOT_FOUND)
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    
    (map-set donations donation-id {
      donation-id: donation-id,
      donor: donor,
      disaster-id: disaster-id,
      amount: amount,
      resource-type: resource-type,
      donated-at: burn-block-height,
      allocated: false
    })
    
    (if (is-eq resource-type RESOURCE_TYPE_FUNDS)
      (map-set disasters disaster-id
        (merge disaster {
          funds-received: (+ (get funds-received disaster) amount)
        }))
      true
    )
    
    (var-set total-donations donation-id)
    (ok donation-id)
  )
)

(define-public (register-volunteer (name (string-ascii 100)) (skills (string-ascii 200)))
  (let
    (
      (volunteer tx-sender)
    )
    (map-set volunteers volunteer {
      name: name,
      skills: skills,
      registered-at: burn-block-height,
      deployments: u0,
      active: true
    })
    (var-set total-volunteers (+ (var-get total-volunteers) u1))
    (ok true)
  )
)

(define-public (deploy-volunteer
    (disaster-id uint)
    (role (string-ascii 100))
  )
  (let
    (
      (volunteer tx-sender)
      (volunteer-data (unwrap! (map-get? volunteers volunteer) ERR_UNAUTHORIZED))
      (disaster (unwrap! (map-get? disasters disaster-id) ERR_NOT_FOUND))
    )
    (asserts! (get active volunteer-data) ERR_UNAUTHORIZED)
    (asserts! (get active disaster) ERR_NOT_FOUND)
    
    (map-set volunteer-deployments { volunteer: volunteer, disaster-id: disaster-id } {
      deployed-at: burn-block-height,
      role: role,
      status: "active",
      hours-contributed: u0
    })
    
    (map-set volunteers volunteer
      (merge volunteer-data {
        deployments: (+ (get deployments volunteer-data) u1)
      }))
    
    (ok true)
  )
)

(define-public (distribute-resources
    (disaster-id uint)
    (resource-type uint)
    (amount uint)
    (beneficiaries uint)
  )
  (let
    (
      (disaster (unwrap! (map-get? disasters disaster-id) ERR_NOT_FOUND))
      (distribution-id (+ (var-get total-distributions) u1))
    )
    (asserts! (get active disaster) ERR_NOT_FOUND)
    
    (map-set resource-distributions distribution-id {
      distribution-id: distribution-id,
      disaster-id: disaster-id,
      resource-type: resource-type,
      amount: amount,
      beneficiaries: beneficiaries,
      distributed-at: burn-block-height,
      verified: false
    })
    
    (var-set total-distributions distribution-id)
    (ok distribution-id)
  )
)

(define-public (submit-impact-report
    (disaster-id uint)
    (report-id uint)
    (people-helped uint)
    (resources-distributed uint)
    (volunteers-deployed uint)
  )
  (let
    (
      (reporter tx-sender)
      (disaster (unwrap! (map-get? disasters disaster-id) ERR_NOT_FOUND))
    )
    (map-set impact-reports { disaster-id: disaster-id, report-id: report-id } {
      people-helped: people-helped,
      resources-distributed: resources-distributed,
      volunteers-deployed: volunteers-deployed,
      reported-at: burn-block-height,
      reporter: reporter
    })
    (ok true)
  )
)

(define-read-only (get-disaster (disaster-id uint))
  (ok (map-get? disasters disaster-id))
)

(define-read-only (get-donation (donation-id uint))
  (ok (map-get? donations donation-id))
)

(define-read-only (get-volunteer (volunteer principal))
  (ok (map-get? volunteers volunteer))
)

(define-read-only (get-distribution (distribution-id uint))
  (ok (map-get? resource-distributions distribution-id))
)

(define-read-only (get-impact-report (disaster-id uint) (report-id uint))
  (ok (map-get? impact-reports { disaster-id: disaster-id, report-id: report-id }))
)

(define-read-only (get-statistics)
  (ok {
    total-disasters: (var-get total-disasters),
    total-donations: (var-get total-donations),
    total-volunteers: (var-get total-volunteers),
    total-distributions: (var-get total-distributions)
  })
)
