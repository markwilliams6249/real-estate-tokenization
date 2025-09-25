;; Property Shares - Real Estate Tokenization Platform
;; Fractional ownership of real estate properties through tokenization

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u7001))
(define-constant ERR_PROPERTY_NOT_FOUND (err u7002))
(define-constant ERR_INSUFFICIENT_SHARES (err u7003))
(define-constant ERR_INVALID_PRICE (err u7004))
(define-constant ERR_PROPERTY_ALREADY_EXISTS (err u7005))
(define-constant ERR_INVALID_PARAMETERS (err u7006))
(define-constant ERR_NOT_ENOUGH_PAYMENT (err u7007))
(define-constant ERR_RENTAL_DISTRIBUTION_FAILED (err u7008))

;; Property status
(define-constant STATUS_ACTIVE u1)
(define-constant STATUS_SOLD u2)
(define-constant STATUS_MAINTENANCE u3)

;; Data Variables
(define-data-var property-counter uint u0)
(define-data-var total-properties-value uint u0)
(define-data-var total-rental-distributed uint u0)

;; Property registry
(define-map properties
  { property-id: uint }
  {
    owner: principal,
    property-address: (string-ascii 256),
    total-shares: uint,
    available-shares: uint,
    share-price: uint,
    property-value: uint,
    rental-yield: uint,
    status: uint,
    created-at: uint,
    metadata-uri: (string-ascii 512)
  }
)

;; Share ownership tracking
(define-map share-ownership
  { property-id: uint, owner: principal }
  { shares-owned: uint, purchase-price: uint, purchase-date: uint }
)

;; Property shareholders list
(define-map property-shareholders
  { property-id: uint }
  { shareholders: (list 100 principal) }
)

;; Rental income tracking
(define-map rental-income
  { property-id: uint, period: uint }
  {
    total-income: uint,
    distributed: bool,
    distribution-date: uint,
    income-per-share: uint
  }
)

;; User property portfolio
(define-map user-portfolio
  { user: principal }
  { property-ids: (list 50 uint), total-investment: uint }
)

;; Read-only functions
(define-read-only (get-property (property-id uint))
  (map-get? properties { property-id: property-id })
)

(define-read-only (get-share-ownership (property-id uint) (owner principal))
  (map-get? share-ownership { property-id: property-id, owner: owner })
)

(define-read-only (get-user-portfolio (user principal))
  (default-to { property-ids: (list), total-investment: u0 }
    (map-get? user-portfolio { user: user })
  )
)

(define-read-only (calculate-ownership-percentage (property-id uint) (owner principal))
  (let (
    (property-data (unwrap! (get-property property-id) (err u0)))
    (ownership-data (get-share-ownership property-id owner))
  )
    (match ownership-data
      data (ok (/ (* (get shares-owned data) u10000) (get total-shares property-data)))
      (ok u0)
    )
  )
)

;; Public functions
(define-public (tokenize-property
  (property-address (string-ascii 256))
  (total-shares uint)
  (share-price uint)
  (property-value uint)
  (rental-yield uint)
  (metadata-uri (string-ascii 512)))
  (let ((property-id (+ (var-get property-counter) u1)))
    (asserts! (> total-shares u0) ERR_INVALID_PARAMETERS)
    (asserts! (> share-price u0) ERR_INVALID_PRICE)
    (asserts! (> property-value u0) ERR_INVALID_PARAMETERS)
    
    (map-set properties
      { property-id: property-id }
      {
        owner: tx-sender,
        property-address: property-address,
        total-shares: total-shares,
        available-shares: total-shares,
        share-price: share-price,
        property-value: property-value,
        rental-yield: rental-yield,
        status: STATUS_ACTIVE,
        created-at: burn-block-height,
        metadata-uri: metadata-uri
      }
    )
    
    (var-set property-counter property-id)
    (var-set total-properties-value (+ (var-get total-properties-value) property-value))
    (ok property-id)
  )
)

(define-public (buy-property-shares (property-id uint) (shares-to-buy uint))
  (let (
    (property-data (unwrap! (get-property property-id) ERR_PROPERTY_NOT_FOUND))
    (total-cost (* shares-to-buy (get share-price property-data)))
    (current-ownership (default-to { shares-owned: u0, purchase-price: u0, purchase-date: u0 }
      (get-share-ownership property-id tx-sender)))
  )
    (asserts! (>= (get available-shares property-data) shares-to-buy) ERR_INSUFFICIENT_SHARES)
    (asserts! (is-eq (get status property-data) STATUS_ACTIVE) ERR_INVALID_PARAMETERS)
    
    ;; Transfer payment to property owner
    (try! (stx-transfer? total-cost tx-sender (get owner property-data)))
    
    ;; Update property availability
    (map-set properties
      { property-id: property-id }
      (merge property-data {
        available-shares: (- (get available-shares property-data) shares-to-buy)
      })
    )
    
    ;; Update or create ownership record
    (map-set share-ownership
      { property-id: property-id, owner: tx-sender }
      {
        shares-owned: (+ (get shares-owned current-ownership) shares-to-buy),
        purchase-price: (+ (get purchase-price current-ownership) total-cost),
        purchase-date: burn-block-height
      }
    )
    
    ;; Update user portfolio
    (let ((current-portfolio (get-user-portfolio tx-sender)))
      (map-set user-portfolio
        { user: tx-sender }
        {
          property-ids: (unwrap! (as-max-len? (append (get property-ids current-portfolio) property-id) u50) ERR_INVALID_PARAMETERS),
          total-investment: (+ (get total-investment current-portfolio) total-cost)
        }
      )
    )
    
    (ok shares-to-buy)
  )
)

(define-public (distribute-rental-income (property-id uint) (total-income uint) (period uint))
  (let (
    (property-data (unwrap! (get-property property-id) ERR_PROPERTY_NOT_FOUND))
    (income-per-share (/ total-income (get total-shares property-data)))
  )
    (asserts! (is-eq tx-sender (get owner property-data)) ERR_NOT_AUTHORIZED)
    (asserts! (> total-income u0) ERR_INVALID_PARAMETERS)
    
    (map-set rental-income
      { property-id: property-id, period: period }
      {
        total-income: total-income,
        distributed: false,
        distribution-date: burn-block-height,
        income-per-share: income-per-share
      }
    )
    
    (var-set total-rental-distributed (+ (var-get total-rental-distributed) total-income))
    (ok total-income)
  )
)

(define-public (claim-rental-income (property-id uint) (period uint))
  (let (
    (rental-data (unwrap! (map-get? rental-income { property-id: property-id, period: period }) ERR_PROPERTY_NOT_FOUND))
    (ownership-data (unwrap! (get-share-ownership property-id tx-sender) ERR_NOT_AUTHORIZED))
    (claimable-amount (* (get shares-owned ownership-data) (get income-per-share rental-data)))
  )
    (asserts! (not (get distributed rental-data)) ERR_RENTAL_DISTRIBUTION_FAILED)
    (asserts! (> claimable-amount u0) ERR_INSUFFICIENT_SHARES)
    
    ;; Transfer rental income to shareholder
    (try! (stx-transfer? claimable-amount (as-contract tx-sender) tx-sender))
    
    (ok claimable-amount)
  )
)

(define-public (sell-property-shares (property-id uint) (shares-to-sell uint) (asking-price uint))
  (let (
    (ownership-data (unwrap! (get-share-ownership property-id tx-sender) ERR_NOT_AUTHORIZED))
    (property-data (unwrap! (get-property property-id) ERR_PROPERTY_NOT_FOUND))
  )
    (asserts! (>= (get shares-owned ownership-data) shares-to-sell) ERR_INSUFFICIENT_SHARES)
    (asserts! (> asking-price u0) ERR_INVALID_PRICE)
    
    ;; Update ownership record
    (map-set share-ownership
      { property-id: property-id, owner: tx-sender }
      (merge ownership-data {
        shares-owned: (- (get shares-owned ownership-data) shares-to-sell)
      })
    )
    
    ;; Update property availability
    (map-set properties
      { property-id: property-id }
      (merge property-data {
        available-shares: (+ (get available-shares property-data) shares-to-sell)
      })
    )
    
    (ok shares-to-sell)
  )
)

(define-public (update-property-status (property-id uint) (new-status uint))
  (let ((property-data (unwrap! (get-property property-id) ERR_PROPERTY_NOT_FOUND)))
    (asserts! (is-eq tx-sender (get owner property-data)) ERR_NOT_AUTHORIZED)
    (asserts! (<= new-status STATUS_MAINTENANCE) ERR_INVALID_PARAMETERS)
    
    (map-set properties
      { property-id: property-id }
      (merge property-data { status: new-status })
    )
    (ok new-status)
  )
)
