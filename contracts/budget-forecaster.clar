(define-data-var admin principal tx-sender)
(define-data-var fiscal-year uint u2024)

(define-map revenue-projections
  { year: uint, revenue-source: (string-ascii 100) }
  {
    baseline-amount: uint,
    projected-growth: uint,
    actual-amount: uint,
    variance: int
  })

(define-map expenditure-trends
  { year: uint, category: (string-ascii 100) }
  {
    planned-amount: uint,
    historical-avg: uint,
    inflation-adjusted: uint,
    status: (string-ascii 50)
  })

(define-map scenario-plans
  { scenario-id: uint }
  {
    name: (string-ascii 150),
    description: (string-ascii 300),
    total-revenue: uint,
    total-expenditure: uint,
    net-balance: int,
    probability: uint
  })

(define-map budget-proposals
  { proposal-id: uint }
  {
    fiscal-year: uint,
    total-revenue: uint,
    total-spending: uint,
    reserve-fund: uint,
    approval-status: (string-ascii 50)
  })

(define-data-var next-scenario-id uint u0)
(define-data-var next-proposal-id uint u0)

(define-public (record-revenue-projection (year uint) (source (string-ascii 100)) (baseline uint) (growth uint))
  (begin
    (asserts! (is-eq tx-sender (var-get admin)) (err u101))
    (map-set revenue-projections
      { year: year, revenue-source: source }
      {
        baseline-amount: baseline,
        projected-growth: growth,
        actual-amount: u0,
        variance: 0
      })
    (ok true)))

(define-public (record-expenditure-trend (year uint) (category (string-ascii 100)) (planned uint) (historical uint))
  (begin
    (asserts! (is-eq tx-sender (var-get admin)) (err u101))
    (asserts! (> planned u0) (err u102))
    (map-set expenditure-trends
      { year: year, category: category }
      {
        planned-amount: planned,
        historical-avg: historical,
        inflation-adjusted: planned,
        status: "ACTIVE"
      })
    (ok true)))

(define-public (create-scenario-plan (name (string-ascii 150)) (description (string-ascii 300)) (revenue uint) (spending uint) (probability uint))
  (let ((scenario-id (var-get next-scenario-id)))
    (begin
      (asserts! (is-eq tx-sender (var-get admin)) (err u101))
      (asserts! (<= probability u100) (err u103))
      (asserts! (>= revenue spending) (err u104))
      (map-set scenario-plans
        { scenario-id: scenario-id }
        {
          name: name,
          description: description,
          total-revenue: revenue,
          total-expenditure: spending,
          net-balance: (- (to-int revenue) (to-int spending)),
          probability: probability
        })
      (var-set next-scenario-id (+ scenario-id u1))
      (ok scenario-id))))

(define-public (submit-budget-proposal (year uint) (revenue uint) (spending uint) (reserve uint))
  (let ((proposal-id (var-get next-proposal-id)))
    (begin
      (asserts! (is-eq tx-sender (var-get admin)) (err u101))
      (asserts! (>= (+ spending reserve) revenue) (err u105))
      (map-set budget-proposals
        { proposal-id: proposal-id }
        {
          fiscal-year: year,
          total-revenue: revenue,
          total-spending: spending,
          reserve-fund: reserve,
          approval-status: "PENDING"
        })
      (var-set next-proposal-id (+ proposal-id u1))
      (ok proposal-id))))

(define-public (update-actual-revenue (year uint) (source (string-ascii 100)) (actual uint))
  (begin
    (asserts! (is-eq tx-sender (var-get admin)) (err u101))
    (match (map-get? revenue-projections { year: year, revenue-source: source })
      projection (begin
        (let ((projected-with-growth (+ (get baseline-amount projection) (get projected-growth projection))))
          (let ((var-amount (- (to-int actual) (to-int projected-with-growth))))
            (map-set revenue-projections
              { year: year, revenue-source: source }
              (merge projection { actual-amount: actual, variance: var-amount }))
            (ok true))))
      (err u106))))

(define-read-only (get-revenue-projection (year uint) (source (string-ascii 100)))
  (map-get? revenue-projections { year: year, revenue-source: source }))

(define-read-only (get-expenditure-trend (year uint) (category (string-ascii 100)))
  (map-get? expenditure-trends { year: year, category: category }))

(define-read-only (get-scenario-plan (scenario-id uint))
  (map-get? scenario-plans { scenario-id: scenario-id }))

(define-read-only (get-budget-proposal (proposal-id uint))
  (map-get? budget-proposals { proposal-id: proposal-id }))

