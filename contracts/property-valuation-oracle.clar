(define-constant ERR_UNAUTHORIZED_APPRAISER (err u400))
(define-constant ERR_INVALID_VALUATION (err u401))
(define-constant ERR_APPRAISER_ALREADY_EXISTS (err u402))
(define-constant ERR_APPRAISER_NOT_FOUND (err u403))
(define-constant ERR_VALUATION_TOO_RECENT (err u404))
(define-constant ERR_PROPERTY_NOT_FOUND (err u101))
(define-constant ERR_UNAUTHORIZED (err u100))

(define-map authorized-appraisers
  { property-id: uint, appraiser: principal }
  { authorized-by: principal, authorized-block: uint, is-active: bool }
)

(define-map property-valuations
  { property-id: uint, valuation-id: uint }
  { 
    appraised-value: uint,
    appraiser: principal,
    appraisal-block: uint,
    market-adjustment: int,
    is-current: bool
  }
)

(define-data-var next-valuation-id uint u1)

(define-public (authorize-appraiser (property-id uint) (appraiser principal))
  (let ((property (unwrap! (contract-call? .Rent-to-Own-Smart-Contract get-property property-id) ERR_PROPERTY_NOT_FOUND)))
    (asserts! (is-eq tx-sender (get landlord property)) ERR_UNAUTHORIZED)
    (asserts! (is-none (map-get? authorized-appraisers { property-id: property-id, appraiser: appraiser })) ERR_APPRAISER_ALREADY_EXISTS)
    
    (map-set authorized-appraisers
      { property-id: property-id, appraiser: appraiser }
      { authorized-by: tx-sender, authorized-block: stacks-block-height, is-active: true }
    )
    (ok true)
  )
)

(define-public (revoke-appraiser (property-id uint) (appraiser principal))
  (let ((property (unwrap! (contract-call? .Rent-to-Own-Smart-Contract get-property property-id) ERR_PROPERTY_NOT_FOUND)))
    (asserts! (is-eq tx-sender (get landlord property)) ERR_UNAUTHORIZED)
    (let ((authorization (unwrap! (map-get? authorized-appraisers { property-id: property-id, appraiser: appraiser }) ERR_APPRAISER_NOT_FOUND)))
      (map-set authorized-appraisers
        { property-id: property-id, appraiser: appraiser }
        (merge authorization { is-active: false })
      )
      (ok true)
    )
  )
)

(define-public (submit-property-valuation (property-id uint) (new-value uint))
  (let (
    (property (unwrap! (contract-call? .Rent-to-Own-Smart-Contract get-property property-id) ERR_PROPERTY_NOT_FOUND))
    (authorization (unwrap! (map-get? authorized-appraisers { property-id: property-id, appraiser: tx-sender }) ERR_UNAUTHORIZED_APPRAISER))
    (valuation-id (var-get next-valuation-id))
    (current-value (get property-value property))
    (adjustment (- (to-int new-value) (to-int current-value)))
    (min-interval u720)
  )
    (asserts! (get is-active authorization) ERR_UNAUTHORIZED_APPRAISER)
    (asserts! (> new-value u0) ERR_INVALID_VALUATION)
    
    (map-set property-valuations
      { property-id: property-id, valuation-id: valuation-id }
      {
        appraised-value: new-value,
        appraiser: tx-sender,
        appraisal-block: stacks-block-height,
        market-adjustment: adjustment,
        is-current: true
      }
    )
    
    (var-set next-valuation-id (+ valuation-id u1))
    (ok { valuation-id: valuation-id, adjustment: adjustment })
  )
)

(define-read-only (get-current-valuation (property-id uint))
  (get-latest-valuation property-id)
)

(define-read-only (get-valuation-details (property-id uint) (valuation-id uint))
  (map-get? property-valuations { property-id: property-id, valuation-id: valuation-id })
)

(define-read-only (calculate-adjusted-ownership-threshold (property-id uint))
  (match (get-latest-valuation property-id)
    current-val (ok (get appraised-value current-val))
    (let ((property (unwrap! (contract-call? .Rent-to-Own-Smart-Contract get-property property-id) ERR_PROPERTY_NOT_FOUND)))
      (ok (get ownership-threshold property)))
  )
)

(define-private (get-latest-valuation (property-id uint))
  (let ((current-id (- (var-get next-valuation-id) u1)))
    (if (> current-id u0)
      (map-get? property-valuations { property-id: property-id, valuation-id: current-id })
      none
    )
  )
)

(define-read-only (is-authorized-appraiser (property-id uint) (appraiser principal))
  (match (map-get? authorized-appraisers { property-id: property-id, appraiser: appraiser })
    auth (get is-active auth)
    false
  )
)

(define-read-only (get-valuation-count)
  (ok (- (var-get next-valuation-id) u1))
)
