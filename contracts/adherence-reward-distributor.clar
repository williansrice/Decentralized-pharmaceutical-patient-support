;; Adherence Reward Distributor Smart Contract
;; Tracks medication adherence, distributes rewards, manages incentive programs, and coordinates with providers

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-amount (err u104))

;; Data Variables
(define-data-var patient-count uint u0)
(define-data-var provider-count uint u0)
(define-data-var program-count uint u0)
(define-data-var total-rewards-distributed uint u0)

;; Data Maps
(define-map patients
  principal
  {
    name: (string-ascii 100),
    registered-at: uint,
    adherence-score: uint,
    total-rewards: uint,
    active: bool
  }
)

(define-map providers
  principal
  {
    name: (string-ascii 100),
    registered-at: uint,
    patients-enrolled: uint,
    active: bool
  }
)

(define-map programs
  uint
  {
    name: (string-ascii 100),
    reward-amount: uint,
    adherence-threshold: uint,
    active: bool
  }
)

(define-map adherence-records
  { patient: principal, record-id: uint }
  {
    medication: (string-ascii 100),
    taken-at: uint,
    verified: bool
  }
)

(define-map adherence-count
  principal
  uint
)

(define-map rewards
  { patient: principal, reward-id: uint }
  {
    amount: uint,
    program-id: uint,
    distributed-at: uint
  }
)

(define-map reward-count
  principal
  uint
)

;; Read-only functions
(define-read-only (get-patient (patient-addr principal))
  (map-get? patients patient-addr)
)

(define-read-only (get-provider (provider-addr principal))
  (map-get? providers provider-addr)
)

(define-read-only (get-program (program-id uint))
  (map-get? programs program-id)
)

(define-read-only (get-adherence-record (patient principal) (record-id uint))
  (map-get? adherence-records { patient: patient, record-id: record-id })
)

(define-read-only (get-adherence-count (patient principal))
  (default-to u0 (map-get? adherence-count patient))
)

(define-read-only (get-statistics)
  (ok {
    patients: (var-get patient-count),
    providers: (var-get provider-count),
    programs: (var-get program-count),
    rewards: (var-get total-rewards-distributed)
  })
)

;; Public functions
(define-public (register-patient (name (string-ascii 100)))
  (let ((patient-addr tx-sender))
    (map-set patients patient-addr
      {
        name: name,
        registered-at: block-height,
        adherence-score: u0,
        total-rewards: u0,
        active: true
      }
    )
    (var-set patient-count (+ (var-get patient-count) u1))
    (ok true)
  )
)

(define-public (register-provider (name (string-ascii 100)))
  (let ((provider-addr tx-sender))
    (map-set providers provider-addr
      {
        name: name,
        registered-at: block-height,
        patients-enrolled: u0,
        active: true
      }
    )
    (var-set provider-count (+ (var-get provider-count) u1))
    (ok true)
  )
)

(define-public (create-program
  (name (string-ascii 100))
  (reward-amount uint)
  (adherence-threshold uint)
  )
  (let ((program-id (+ (var-get program-count) u1)))
    (asserts! (is-eq contract-owner tx-sender) err-owner-only)
    (map-set programs program-id
      {
        name: name,
        reward-amount: reward-amount,
        adherence-threshold: adherence-threshold,
        active: true
      }
    )
    (var-set program-count program-id)
    (ok program-id)
  )
)

(define-public (record-adherence (patient principal) (medication (string-ascii 100)))
  (let (
    (provider-data (unwrap! (map-get? providers tx-sender) err-unauthorized))
    (patient-data (unwrap! (map-get? patients patient) err-not-found))
    (count (get-adherence-count patient))
    (new-record-id (+ count u1))
  )
    (map-set adherence-records
      { patient: patient, record-id: new-record-id }
      {
        medication: medication,
        taken-at: block-height,
        verified: true
      }
    )
    (map-set adherence-count patient new-record-id)
    (map-set patients patient
      (merge patient-data
        { adherence-score: (+ (get adherence-score patient-data) u10) }
      )
    )
    (ok new-record-id)
  )
)

(define-public (distribute-reward (patient principal) (program-id uint))
  (let (
    (patient-data (unwrap! (map-get? patients patient) err-not-found))
    (program-data (unwrap! (map-get? programs program-id) err-not-found))
    (reward-id (+ (default-to u0 (map-get? reward-count patient)) u1))
  )
    (asserts! (is-eq contract-owner tx-sender) err-owner-only)
    (asserts! (>= (get adherence-score patient-data) (get adherence-threshold program-data)) err-invalid-amount)
    (map-set rewards
      { patient: patient, reward-id: reward-id }
      {
        amount: (get reward-amount program-data),
        program-id: program-id,
        distributed-at: block-height
      }
    )
    (map-set reward-count patient reward-id)
    (map-set patients patient
      (merge patient-data
        { total-rewards: (+ (get total-rewards patient-data) (get reward-amount program-data)) }
      )
    )
    (var-set total-rewards-distributed (+ (var-get total-rewards-distributed) (get reward-amount program-data)))
    (ok reward-id)
  )
)
