
(define-map fleet-organizations
  { org-id: uint }
  {
    organization-name: (string-ascii 50),
    owner: principal,
    total-vehicles: uint,
    baseline-emissions: uint,
    current-emissions: uint,
    reduction-target: uint,
    registered-date: uint,
    status: (string-ascii 20)
  }
)

(define-map emission-baselines
  { org-id: uint }
  {
    measurement-year: uint,
    total-co2-equivalent: uint,
    per-vehicle-average: uint,
    fuel-breakdown-gasoline: uint,
    fuel-breakdown-diesel: uint,
    baseline-date: uint
  }
)

(define-map reduction-strategies
  { org-id: uint }
  {
    electric-vehicle-count: uint,
    alternative-fuel-rate: uint,
    route-optimization-score: uint,
    fleet-efficiency-improvements: uint,
    strategy-date: uint
  }
)

(define-map alternative-fuel-options
  { org-id: uint, fuel-type: (string-ascii 20) }
  {
    vehicle-count: uint,
    cost-per-unit: uint,
    co2-reduction-percent: uint,
    adoption-date: uint
  }
)

(define-data-var next-org-id uint u0)
(define-data-var baseline-year uint u2024)
(define-data-var reduction-deadline uint u2030)

(define-public (register-fleet-organization (name (string-ascii 50)) (vehicle-count uint))
  (let
    (
      (org-id (var-get next-org-id))
      (caller tx-sender)
    )
    (begin
      (map-set fleet-organizations
        { org-id: org-id }
        {
          organization-name: name,
          owner: caller,
          total-vehicles: vehicle-count,
          baseline-emissions: u0,
          current-emissions: u0,
          reduction-target: u0,
          registered-date: burn-block-height,
          status: "registered"
        }
      )
      (var-set next-org-id (+ org-id u1))
      (ok org-id)
    )
  )
)

(define-public (establish-baseline
  (org-id uint)
  (total-co2-eq uint)
  (per-vehicle-avg uint)
  (gas-breakdown uint)
  (diesel-breakdown uint)
)
  (match (map-get? fleet-organizations { org-id: org-id })
    org-data
      (begin
        (map-set emission-baselines
          { org-id: org-id }
          {
            measurement-year: (var-get baseline-year),
            total-co2-equivalent: total-co2-eq,
            per-vehicle-average: per-vehicle-avg,
            fuel-breakdown-gasoline: gas-breakdown,
            fuel-breakdown-diesel: diesel-breakdown,
            baseline-date: burn-block-height
          }
        )
        (map-set fleet-organizations
          { org-id: org-id }
          (merge org-data {
            baseline-emissions: total-co2-eq,
            reduction-target: (/ total-co2-eq u2)
          })
        )
        (ok true)
      )
    (err u1)
  )
)

(define-public (update-current-emissions (org-id uint) (current-co2-eq uint))
  (match (map-get? fleet-organizations { org-id: org-id })
    org-data
      (begin
        (map-set fleet-organizations
          { org-id: org-id }
          (merge org-data {
            current-emissions: current-co2-eq
          })
        )
        (ok true)
      )
    (err u1)
  )
)

(define-public (define-reduction-strategy
  (org-id uint)
  (ev-count uint)
  (alt-fuel-rate uint)
  (route-opt-score uint)
  (efficiency-improvements uint)
)
  (if (and (>= alt-fuel-rate u0) (<= alt-fuel-rate u100))
    (match (map-get? fleet-organizations { org-id: org-id })
      org-data
        (begin
          (map-set reduction-strategies
            { org-id: org-id }
            {
              electric-vehicle-count: ev-count,
              alternative-fuel-rate: alt-fuel-rate,
              route-optimization-score: route-opt-score,
              fleet-efficiency-improvements: efficiency-improvements,
              strategy-date: burn-block-height
            }
          )
          (ok true)
        )
      (err u1)
    )
    (err u2)
  )
)

(define-public (evaluate-alternative-fuel
  (org-id uint)
  (fuel-type (string-ascii 20))
  (vehicle-count uint)
  (cost-per-unit uint)
  (co2-reduction-pct uint)
)
  (if (<= co2-reduction-pct u100)
    (match (map-get? fleet-organizations { org-id: org-id })
      org-data
        (begin
          (map-set alternative-fuel-options
            { org-id: org-id, fuel-type: fuel-type }
            {
              vehicle-count: vehicle-count,
              cost-per-unit: cost-per-unit,
              co2-reduction-percent: co2-reduction-pct,
              adoption-date: burn-block-height
            }
          )
          (ok true)
        )
      (err u1)
    )
    (err u3)
  )
)

(define-public (calculate-progress (org-id uint))
  (match (map-get? fleet-organizations { org-id: org-id })
    org-data
      (let
        (
          (baseline (get baseline-emissions org-data))
          (current (get current-emissions org-data))
          (target (get reduction-target org-data))
          (reduction-achieved (if (> baseline u0) (/ (- baseline current) baseline) u0))
          (progress-toward-target (if (> target u0) (/ reduction-achieved target) u0))
        )
        (ok progress-toward-target)
      )
    (err u1)
  )
)

(define-read-only (get-fleet-organization (org-id uint))
  (map-get? fleet-organizations { org-id: org-id })
)

(define-read-only (get-baseline (org-id uint))
  (map-get? emission-baselines { org-id: org-id })
)

(define-read-only (get-reduction-strategy (org-id uint))
  (map-get? reduction-strategies { org-id: org-id })
)

(define-read-only (get-alternative-fuel-option (org-id uint) (fuel-type (string-ascii 20)))
  (map-get? alternative-fuel-options { org-id: org-id, fuel-type: fuel-type })
)

(define-read-only (get-next-org-id)
  (var-get next-org-id)
)

