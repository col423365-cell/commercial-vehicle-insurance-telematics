(define-map vehicles
  { vehicle-id: uint }
  {
    vin: (string-ascii 50),
    vehicle-owner: principal,
    vehicle-type: (string-ascii 30),
    enrollment-date: uint,
    active: bool
  }
)

(define-map driving-behaviors
  { behavior-id: uint }
  {
    vehicle-id: uint,
    trip-date: uint,
    speeding-incidents: uint,
    harsh-braking-count: uint,
    harsh-acceleration-count: uint,
    distraction-incidents: uint,
    behavior-score: uint
  }
)

(define-map risk-scores
  { risk-id: uint }
  {
    vehicle-id: uint,
    assessment-date: uint,
    driving-risk-score: uint,
    vehicle-maintenance-score: uint,
    overall-risk-rating: uint,
    risk-tier: (string-ascii 20)
  }
)

(define-map premium-adjustments
  { adjustment-id: uint }
  {
    vehicle-id: uint,
    adjustment-date: uint,
    base-premium: uint,
    risk-adjustment-percent: uint,
    adjusted-premium: uint,
    adjustment-reason: (string-ascii 100)
  }
)

(define-map feedback-records
  { feedback-id: uint }
  {
    vehicle-id: uint,
    feedback-date: uint,
    safety-tips: (string-ascii 200),
    improvement-areas: (string-ascii 200),
    driver-acknowledgment: bool
  }
)

(define-data-var vehicle-counter uint u0)
(define-data-var behavior-counter uint u0)
(define-data-var risk-counter uint u0)
(define-data-var adjustment-counter uint u0)
(define-data-var feedback-counter uint u0)

(define-public (enroll-vehicle (vin (string-ascii 50)) (vehicle-type (string-ascii 30)))
  (let ((vehicle-id (+ (var-get vehicle-counter) u1)))
    (map-insert vehicles
      { vehicle-id: vehicle-id }
      {
        vin: vin,
        vehicle-owner: tx-sender,
        vehicle-type: vehicle-type,
        enrollment-date: u0,
        active: true
      }
    )
    (var-set vehicle-counter vehicle-id)
    (ok vehicle-id)
  )
)

(define-public (record-driving-behavior (vehicle-id uint) (speeding uint) (braking uint) (acceleration uint) (distraction uint))
  (let ((behavior-id (+ (var-get behavior-counter) u1)))
    (match (map-get? vehicles { vehicle-id: vehicle-id })
      vehicle (begin
        (let ((score (if (> (+ speeding (+ braking (+ acceleration distraction))) u0)
          (/ u100 (+ u1 (+ speeding (+ braking (+ acceleration distraction)))))
          u100
        )))
          (map-insert driving-behaviors
            { behavior-id: behavior-id }
            {
              vehicle-id: vehicle-id,
              trip-date: u0,
              speeding-incidents: speeding,
              harsh-braking-count: braking,
              harsh-acceleration-count: acceleration,
              distraction-incidents: distraction,
              behavior-score: score
            }
          )
          (var-set behavior-counter behavior-id)
          (ok behavior-id)
        )
      )
      (err ERR_VEHICLE_NOT_FOUND)
    )
  )
)

(define-public (assess-risk-score (vehicle-id uint) (driving-risk uint) (maintenance-score uint))
  (let ((risk-id (+ (var-get risk-counter) u1)))
    (if (and (<= driving-risk u100) (<= maintenance-score u100))
      (match (map-get? vehicles { vehicle-id: vehicle-id })
        vehicle (begin
          (let ((overall-risk (/ (+ driving-risk maintenance-score) u2)))
            (let ((tier (if (>= overall-risk u80) "high"
              (if (>= overall-risk u50) "medium" "low"))))
              (map-insert risk-scores
                { risk-id: risk-id }
                {
                  vehicle-id: vehicle-id,
                  assessment-date: u0,
                  driving-risk-score: driving-risk,
                  vehicle-maintenance-score: maintenance-score,
                  overall-risk-rating: overall-risk,
                  risk-tier: tier
                }
              )
              (var-set risk-counter risk-id)
              (ok risk-id)
            )
          )
        )
        (err ERR_VEHICLE_NOT_FOUND)
      )
      (err ERR_INVALID_RISK_SCORE)
    )
  )
)

(define-public (calculate-premium-adjustment (vehicle-id uint) (base-premium uint) (risk-adjustment-percent uint) (reason (string-ascii 100)))
  (let ((adjustment-id (+ (var-get adjustment-counter) u1)))
    (if (<= risk-adjustment-percent u100)
      (match (map-get? vehicles { vehicle-id: vehicle-id })
        vehicle (begin
          (let ((adjustment-amount (/ (* base-premium risk-adjustment-percent) u100)))
            (let ((adjusted-premium (if (> risk-adjustment-percent u50)
              (+ base-premium adjustment-amount)
              (- base-premium adjustment-amount)
            )))
              (map-insert premium-adjustments
                { adjustment-id: adjustment-id }
                {
                  vehicle-id: vehicle-id,
                  adjustment-date: u0,
                  base-premium: base-premium,
                  risk-adjustment-percent: risk-adjustment-percent,
                  adjusted-premium: adjusted-premium,
                  adjustment-reason: reason
                }
              )
              (var-set adjustment-counter adjustment-id)
              (ok adjustment-id)
            )
          )
        )
        (err ERR_VEHICLE_NOT_FOUND)
      )
      (err ERR_INVALID_ADJUSTMENT_PERCENT)
    )
  )
)

(define-public (send-driver-feedback (vehicle-id uint) (safety-tips (string-ascii 200)) (improvements (string-ascii 200)))
  (let ((feedback-id (+ (var-get feedback-counter) u1)))
    (match (map-get? vehicles { vehicle-id: vehicle-id })
      vehicle (begin
        (map-insert feedback-records
          { feedback-id: feedback-id }
          {
            vehicle-id: vehicle-id,
            feedback-date: u0,
            safety-tips: safety-tips,
            improvement-areas: improvements,
            driver-acknowledgment: false
          }
        )
        (var-set feedback-counter feedback-id)
        (ok feedback-id)
      )
      (err ERR_VEHICLE_NOT_FOUND)
    )
  )
)

(define-public (acknowledge-feedback (feedback-id uint))
  (match (map-get? feedback-records { feedback-id: feedback-id })
    feedback (begin
      (map-set feedback-records
        { feedback-id: feedback-id }
        (merge feedback { driver-acknowledgment: true })
      )
      (ok true)
    )
    (err ERR_FEEDBACK_NOT_FOUND)
  )
)

(define-read-only (get-vehicle (vehicle-id uint))
  (map-get? vehicles { vehicle-id: vehicle-id })
)

(define-read-only (get-behavior (behavior-id uint))
  (map-get? driving-behaviors { behavior-id: behavior-id })
)

(define-read-only (get-risk (risk-id uint))
  (map-get? risk-scores { risk-id: risk-id })
)

(define-read-only (get-adjustment (adjustment-id uint))
  (map-get? premium-adjustments { adjustment-id: adjustment-id })
)

(define-read-only (get-feedback (feedback-id uint))
  (map-get? feedback-records { feedback-id: feedback-id })
)

(define-constant ERR_VEHICLE_NOT_FOUND (err u1))
(define-constant ERR_FEEDBACK_NOT_FOUND (err u2))
(define-constant ERR_INVALID_RISK_SCORE (err u3))
(define-constant ERR_INVALID_ADJUSTMENT_PERCENT (err u4))
