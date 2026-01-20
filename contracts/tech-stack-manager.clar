(define-map advisors
  { advisor-id: uint }
  {
    advisor-principal: principal,
    firm-name: (string-ascii 100),
    advisor-tier: (string-ascii 30),
    registration-date: uint,
    current-tech-stack: (string-ascii 100)
  }
)

(define-map software-evaluations
  { evaluation-id: uint }
  {
    advisor-id: uint,
    software-name: (string-ascii 100),
    category: (string-ascii 50),
    functionality-score: uint,
    cost-rating: uint,
    integration-ease: uint,
    overall-rating: uint
  }
)

(define-map implementation-plans
  { plan-id: uint }
  {
    advisor-id: uint,
    software-id: uint,
    plan-date: uint,
    phase-count: uint,
    estimated-timeline-days: uint,
    current-phase: uint,
    status: (string-ascii 20)
  }
)

(define-map workflow-designs
  { workflow-id: uint }
  {
    advisor-id: uint,
    workflow-name: (string-ascii 100),
    systems-involved: uint,
    automation-level: uint,
    efficiency-gain: uint,
    status: (string-ascii 20)
  }
)

(define-map efficiency-metrics
  { metric-id: uint }
  {
    advisor-id: uint,
    metric-date: uint,
    time-saved-hours: uint,
    cost-reduction-percent: uint,
    client-satisfaction-score: uint,
    productivity-increase: uint
  }
)

(define-data-var advisor-counter uint u0)
(define-data-var evaluation-counter uint u0)
(define-data-var plan-counter uint u0)
(define-data-var workflow-counter uint u0)
(define-data-var metric-counter uint u0)

(define-public (register-advisor (firm-name (string-ascii 100)) (tier (string-ascii 30)) (current-stack (string-ascii 100)))
  (let ((advisor-id (+ (var-get advisor-counter) u1)))
    (map-insert advisors
      { advisor-id: advisor-id }
      {
        advisor-principal: tx-sender,
        firm-name: firm-name,
        advisor-tier: tier,
        registration-date: u0,
        current-tech-stack: current-stack
      }
    )
    (var-set advisor-counter advisor-id)
    (ok advisor-id)
  )
)

(define-public (evaluate-software (advisor-id uint) (software (string-ascii 100)) (category (string-ascii 50)) (functionality uint) (cost uint) (integration uint))
  (let ((evaluation-id (+ (var-get evaluation-counter) u1)))
    (if (and (<= functionality u100) (<= cost u100) (<= integration u100))
      (match (map-get? advisors { advisor-id: advisor-id })
        advisor (begin
          (let ((overall (/ (+ functionality (+ cost integration)) u3)))
            (map-insert software-evaluations
              { evaluation-id: evaluation-id }
              {
                advisor-id: advisor-id,
                software-name: software,
                category: category,
                functionality-score: functionality,
                cost-rating: cost,
                integration-ease: integration,
                overall-rating: overall
              }
            )
            (var-set evaluation-counter evaluation-id)
            (ok evaluation-id)
          )
        )
        (err ERR_ADVISOR_NOT_FOUND)
      )
      (err ERR_INVALID_EVALUATION_SCORE)
    )
  )
)

(define-public (create-implementation-plan (advisor-id uint) (software-id uint) (phases uint) (timeline uint))
  (let ((plan-id (+ (var-get plan-counter) u1)))
    (match (map-get? advisors { advisor-id: advisor-id })
      advisor (begin
        (map-insert implementation-plans
          { plan-id: plan-id }
          {
            advisor-id: advisor-id,
            software-id: software-id,
            plan-date: u0,
            phase-count: phases,
            estimated-timeline-days: timeline,
            current-phase: u0,
            status: "planning"
          }
        )
        (var-set plan-counter plan-id)
        (ok plan-id)
      )
      (err ERR_ADVISOR_NOT_FOUND)
    )
  )
)

(define-public (update-implementation-status (plan-id uint) (phase uint) (status (string-ascii 20)))
  (match (map-get? implementation-plans { plan-id: plan-id })
    plan (begin
      (map-set implementation-plans
        { plan-id: plan-id }
        (merge plan { current-phase: phase, status: status })
      )
      (ok true)
    )
    (err ERR_PLAN_NOT_FOUND)
  )
)

(define-public (design-workflow (advisor-id uint) (workflow-name (string-ascii 100)) (systems uint) (automation uint) (efficiency uint))
  (let ((workflow-id (+ (var-get workflow-counter) u1)))
    (if (and (<= automation u100) (<= efficiency u100))
      (match (map-get? advisors { advisor-id: advisor-id })
        advisor (begin
          (map-insert workflow-designs
            { workflow-id: workflow-id }
            {
              advisor-id: advisor-id,
              workflow-name: workflow-name,
              systems-involved: systems,
              automation-level: automation,
              efficiency-gain: efficiency,
              status: "designed"
            }
          )
          (var-set workflow-counter workflow-id)
          (ok workflow-id)
        )
        (err ERR_ADVISOR_NOT_FOUND)
      )
      (err ERR_INVALID_WORKFLOW_SCORE)
    )
  )
)

(define-public (record-efficiency-metrics (advisor-id uint) (time-saved uint) (cost-reduction uint) (satisfaction uint) (productivity uint))
  (let ((metric-id (+ (var-get metric-counter) u1)))
    (if (and (<= cost-reduction u100) (<= satisfaction u100) (<= productivity u100))
      (match (map-get? advisors { advisor-id: advisor-id })
        advisor (begin
          (map-insert efficiency-metrics
            { metric-id: metric-id }
            {
              advisor-id: advisor-id,
              metric-date: u0,
              time-saved-hours: time-saved,
              cost-reduction-percent: cost-reduction,
              client-satisfaction-score: satisfaction,
              productivity-increase: productivity
            }
          )
          (var-set metric-counter metric-id)
          (ok metric-id)
        )
        (err ERR_ADVISOR_NOT_FOUND)
      )
      (err ERR_INVALID_EFFICIENCY_SCORE)
    )
  )
)

(define-read-only (get-advisor (advisor-id uint))
  (map-get? advisors { advisor-id: advisor-id })
)

(define-read-only (get-evaluation (evaluation-id uint))
  (map-get? software-evaluations { evaluation-id: evaluation-id })
)

(define-read-only (get-plan (plan-id uint))
  (map-get? implementation-plans { plan-id: plan-id })
)

(define-read-only (get-workflow (workflow-id uint))
  (map-get? workflow-designs { workflow-id: workflow-id })
)

(define-read-only (get-metrics (metric-id uint))
  (map-get? efficiency-metrics { metric-id: metric-id })
)

(define-constant ERR_ADVISOR_NOT_FOUND (err u1))
(define-constant ERR_PLAN_NOT_FOUND (err u2))
(define-constant ERR_INVALID_EVALUATION_SCORE (err u3))
(define-constant ERR_INVALID_WORKFLOW_SCORE (err u4))
(define-constant ERR_INVALID_EFFICIENCY_SCORE (err u5))
