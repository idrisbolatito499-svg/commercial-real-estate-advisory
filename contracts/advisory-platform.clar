
(define-constant ANALYSIS_FEE u10000)
(define-constant MAX_PROPERTIES_PER_PORTFOLIO u100)
(define-constant STRATEGY_REVIEW_INTERVAL u52)

(define-data-var advisor-id-nonce uint u0)
(define-data-var portfolio-id-nonce uint u0)
(define-data-var deal-id-nonce uint u0)
(define-data-var active-advisors uint u0)

(define-map advisors
  { id: uint }
  {
    principal: principal,
    name: (string-ascii 64),
    expertise: (string-ascii 256),
    rating: uint,
    deals-closed: uint
  }
)

(define-map portfolios
  { id: uint }
  {
    owner: principal,
    advisor: principal,
    property-count: uint,
    total-value: uint,
    last-analysis-date: uint
  }
)

(define-map properties
  { id: uint }
  {
    portfolio-id: uint,
    address: (string-ascii 128),
    property-type: (string-ascii 32),
    acquisition-price: uint,
    current-value: uint,
    rental-income: uint
  }
)

(define-map transaction-deals
  { id: uint }
  {
    portfolio-id: uint,
    deal-type: (string-ascii 32),
    target-price: uint,
    status: (string-ascii 32),
    created-at: uint
  }
)

(define-map market-analysis
  { portfolio-id: uint, analysis-date: uint }
  {
    market-trend: (string-ascii 32),
    recommended-action: (string-ascii 64),
    confidence-score: uint
  }
)

(define-public (register-advisor (name (string-ascii 64)) (expertise (string-ascii 256)))
  (let ((advisor-id (var-get advisor-id-nonce)))
    (map-insert advisors
      { id: advisor-id }
      {
        principal: tx-sender,
        name: name,
        expertise: expertise,
        rating: u0,
        deals-closed: u0
      }
    )
    (var-set advisor-id-nonce (+ advisor-id u1))
    (var-set active-advisors (+ (var-get active-advisors) u1))
    (ok advisor-id)
  )
)

(define-public (create-portfolio (advisor-id uint) (owner principal))
  (match (map-get? advisors { id: advisor-id })
    advisor-data
      (if (is-eq (get principal advisor-data) tx-sender)
        (let ((portfolio-id (var-get portfolio-id-nonce)))
          (map-insert portfolios
            { id: portfolio-id }
            {
              owner: owner,
              advisor: tx-sender,
              property-count: u0,
              total-value: u0,
              last-analysis-date: u0
            }
          )
          (var-set portfolio-id-nonce (+ portfolio-id u1))
          (ok portfolio-id)
        )
        (err u1)
      )
    (err u2)
  )
)

(define-public (add-property (portfolio-id uint) (address (string-ascii 128)) (property-type (string-ascii 32)) (acquisition-price uint) (current-value uint) (rental-income uint))
  (match (map-get? portfolios { id: portfolio-id })
    portfolio-data
      (if (and (is-eq (get advisor portfolio-data) tx-sender) (< (get property-count portfolio-data) MAX_PROPERTIES_PER_PORTFOLIO))
        (let ((property-id (var-get deal-id-nonce)))
          (map-insert properties
            { id: property-id }
            {
              portfolio-id: portfolio-id,
              address: address,
              property-type: property-type,
              acquisition-price: acquisition-price,
              current-value: current-value,
              rental-income: rental-income
            }
          )
          (map-set portfolios
            { id: portfolio-id }
            (merge portfolio-data
              {
                property-count: (+ (get property-count portfolio-data) u1),
                total-value: (+ (get total-value portfolio-data) current-value)
              }
            )
          )
          (var-set deal-id-nonce (+ property-id u1))
          (ok property-id)
        )
        (err u3)
      )
    (err u4)
  )
)

(define-public (propose-transaction (portfolio-id uint) (deal-type (string-ascii 32)) (target-price uint))
  (match (map-get? portfolios { id: portfolio-id })
    portfolio-data
      (if (is-eq (get advisor portfolio-data) tx-sender)
        (let ((deal-id (var-get deal-id-nonce)))
          (map-insert transaction-deals
            { id: deal-id }
            {
              portfolio-id: portfolio-id,
              deal-type: deal-type,
              target-price: target-price,
              status: "proposed",
              created-at: u0
            }
          )
          (var-set deal-id-nonce (+ deal-id u1))
          (ok deal-id)
        )
        (err u5)
      )
    (err u6)
  )
)

(define-public (execute-deal (deal-id uint))
  (match (map-get? transaction-deals { id: deal-id })
    deal-data
      (begin
        (map-set transaction-deals
          { id: deal-id }
          (merge deal-data { status: "completed" })
        )
        (ok true)
      )
    (err u7)
  )
)

(define-public (submit-market-analysis (portfolio-id uint) (market-trend (string-ascii 32)) (recommended-action (string-ascii 64)) (confidence-score uint))
  (match (map-get? portfolios { id: portfolio-id })
    portfolio-data
      (if (is-eq (get advisor portfolio-data) tx-sender)
        (begin
          (map-insert market-analysis
            { portfolio-id: portfolio-id, analysis-date: u0 }
            {
              market-trend: market-trend,
              recommended-action: recommended-action,
              confidence-score: confidence-score
            }
          )
          (map-set portfolios
            { id: portfolio-id }
            (merge portfolio-data { last-analysis-date: u0 })
          )
          (ok true)
        )
        (err u8)
      )
    (err u9)
  )
)

(define-public (get-portfolio (portfolio-id uint))
  (match (map-get? portfolios { id: portfolio-id })
    portfolio-data (ok portfolio-data)
    (err u10)
  )
)

(define-read-only (get-total-advisors) (var-get active-advisors))

