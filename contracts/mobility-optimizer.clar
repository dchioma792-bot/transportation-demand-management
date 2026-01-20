(define-map trip-reduction-strategies
  { strategy-id: uint }
  {
    organization: principal,
    strategy-name: (string-ascii 100),
    baseline-trips: uint,
    target-reduction-percent: uint,
    status: (string-ascii 20)
  }
)

(define-map alternative-mode-campaigns
  { campaign-id: uint }
  {
    strategy-id: uint,
    mode-type: (string-ascii 50),
    campaign-name: (string-ascii 100),
    participants: uint,
    adoption-rate: uint
  }
)

(define-map incentive-programs
  { program-id: uint }
  {
    strategy-id: uint,
    incentive-type: (string-ascii 50),
    reward-value: uint,
    eligibility-criteria: (string-ascii 150),
    active: bool
  }
)

(define-map impact-measurements
  { measurement-id: uint }
  {
    strategy-id: uint,
    measurement-date: uint,
    trips-reduced: uint,
    emissions-avoided: uint,
    cost-savings: uint
  }
)

(define-data-var strategy-counter uint u0)
(define-data-var campaign-counter uint u0)
(define-data-var program-counter uint u0)
(define-data-var measurement-counter uint u0)

(define-public (create-trip-reduction-strategy (name (string-ascii 100)) (baseline uint) (target-percent uint))
  (let ((strategy-id (+ (var-get strategy-counter) u1)))
    (if (and (> baseline u0) (<= target-percent u100))
      (begin
        (map-insert trip-reduction-strategies
          { strategy-id: strategy-id }
          {
            organization: tx-sender,
            strategy-name: name,
            baseline-trips: baseline,
            target-reduction-percent: target-percent,
            status: "active"
          }
        )
        (var-set strategy-counter strategy-id)
        (ok strategy-id)
      )
      (err ERR_INVALID_STRATEGY_PARAMS)
    )
  )
)

(define-public (launch-alternative-mode-campaign (strategy-id uint) (mode-type (string-ascii 50)) (campaign-name (string-ascii 100)) (participants uint))
  (let ((campaign-id (+ (var-get campaign-counter) u1)))
    (match (map-get? trip-reduction-strategies { strategy-id: strategy-id })
      strategy (begin
        (map-insert alternative-mode-campaigns
          { campaign-id: campaign-id }
          {
            strategy-id: strategy-id,
            mode-type: mode-type,
            campaign-name: campaign-name,
            participants: participants,
            adoption-rate: u0
          }
        )
        (var-set campaign-counter campaign-id)
        (ok campaign-id)
      )
      (err ERR_STRATEGY_NOT_FOUND)
    )
  )
)

(define-public (update-campaign-adoption (campaign-id uint) (adoption-rate uint))
  (if (<= adoption-rate u100)
    (match (map-get? alternative-mode-campaigns { campaign-id: campaign-id })
      campaign (begin
        (map-set alternative-mode-campaigns
          { campaign-id: campaign-id }
          (merge campaign { adoption-rate: adoption-rate })
        )
        (ok true)
      )
      (err ERR_CAMPAIGN_NOT_FOUND)
    )
    (err ERR_INVALID_ADOPTION_RATE)
  )
)

(define-public (create-incentive-program (strategy-id uint) (incentive-type (string-ascii 50)) (reward uint) (criteria (string-ascii 150)))
  (let ((program-id (+ (var-get program-counter) u1)))
    (match (map-get? trip-reduction-strategies { strategy-id: strategy-id })
      strategy (begin
        (map-insert incentive-programs
          { program-id: program-id }
          {
            strategy-id: strategy-id,
            incentive-type: incentive-type,
            reward-value: reward,
            eligibility-criteria: criteria,
            active: true
          }
        )
        (var-set program-counter program-id)
        (ok program-id)
      )
      (err ERR_STRATEGY_NOT_FOUND)
    )
  )
)

(define-public (toggle-program-status (program-id uint) (active bool))
  (match (map-get? incentive-programs { program-id: program-id })
    program (begin
      (map-set incentive-programs
        { program-id: program-id }
        (merge program { active: active })
      )
      (ok true)
    )
    (err ERR_PROGRAM_NOT_FOUND)
  )
)

(define-public (record-impact-measurement (strategy-id uint) (trips-reduced uint) (emissions-avoided uint) (cost-savings uint))
  (let ((measurement-id (+ (var-get measurement-counter) u1)))
    (match (map-get? trip-reduction-strategies { strategy-id: strategy-id })
      strategy (begin
        (map-insert impact-measurements
          { measurement-id: measurement-id }
          {
            strategy-id: strategy-id,
            measurement-date: u0,
            trips-reduced: trips-reduced,
            emissions-avoided: emissions-avoided,
            cost-savings: cost-savings
          }
        )
        (var-set measurement-counter measurement-id)
        (ok measurement-id)
      )
      (err ERR_STRATEGY_NOT_FOUND)
    )
  )
)

(define-public (update-strategy-status (strategy-id uint) (new-status (string-ascii 20)))
  (match (map-get? trip-reduction-strategies { strategy-id: strategy-id })
    strategy (begin
      (map-set trip-reduction-strategies
        { strategy-id: strategy-id }
        (merge strategy { status: new-status })
      )
      (ok true)
    )
    (err ERR_STRATEGY_NOT_FOUND)
  )
)

(define-read-only (get-strategy (strategy-id uint))
  (map-get? trip-reduction-strategies { strategy-id: strategy-id })
)

(define-read-only (get-campaign (campaign-id uint))
  (map-get? alternative-mode-campaigns { campaign-id: campaign-id })
)

(define-read-only (get-program (program-id uint))
  (map-get? incentive-programs { program-id: program-id })
)

(define-read-only (get-measurement (measurement-id uint))
  (map-get? impact-measurements { measurement-id: measurement-id })
)

(define-constant ERR_STRATEGY_NOT_FOUND (err u1))
(define-constant ERR_CAMPAIGN_NOT_FOUND (err u2))
(define-constant ERR_PROGRAM_NOT_FOUND (err u3))
(define-constant ERR_INVALID_STRATEGY_PARAMS (err u4))
(define-constant ERR_INVALID_ADOPTION_RATE (err u5))
