(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_PROPERTY_NOT_FOUND (err u101))
(define-constant ERR_INVALID_AMOUNT (err u103))
(define-constant ERR_INSURANCE_NOT_FOUND (err u600))
(define-constant ERR_ALREADY_INSURED (err u601))
(define-constant ERR_CLAIM_NOT_FOUND (err u602))
(define-constant ERR_CLAIM_ALREADY_PROCESSED (err u603))
(define-constant ERR_INSUFFICIENT_INSURANCE_POOL (err u604))
(define-constant ERR_CLAIM_LIMIT_EXCEEDED (err u605))

(define-map insurance-policies
  { property-id: uint, tenant: principal }
  { premium-paid: uint, coverage-months: uint, start-block: uint, is-active: bool }
)

(define-map insurance-pool
  { property-id: uint }
  { total-premiums: uint, total-claims-paid: uint, available-balance: uint }
)

(define-map insurance-claims
  { property-id: uint, tenant: principal, claim-id: uint }
  { requested-amount: uint, claim-block: uint, is-approved: bool, is-processed: bool }
)

(define-data-var next-claim-id uint u1)

(define-public (purchase-insurance (property-id uint) (coverage-months uint))
  (let (
    (property (unwrap! (contract-call? .Rent-to-Own-Smart-Contract get-property property-id) ERR_PROPERTY_NOT_FOUND))
    (monthly-rent (get monthly-rent property))
    (premium-amount (/ (* monthly-rent coverage-months) u10))
  )
    (asserts! (is-eq (some tx-sender) (get tenant property)) ERR_UNAUTHORIZED)
    (asserts! (> coverage-months u0) ERR_INVALID_AMOUNT)
    (asserts! (is-none (map-get? insurance-policies { property-id: property-id, tenant: tx-sender })) ERR_ALREADY_INSURED)
    
    (try! (stx-transfer? premium-amount tx-sender (as-contract tx-sender)))
    
    (map-set insurance-policies
      { property-id: property-id, tenant: tx-sender }
      { premium-paid: premium-amount, coverage-months: coverage-months, start-block: stacks-block-height, is-active: true }
    )
    
    (let ((current-pool (default-to { total-premiums: u0, total-claims-paid: u0, available-balance: u0 }
                         (map-get? insurance-pool { property-id: property-id }))))
      (map-set insurance-pool
        { property-id: property-id }
        { 
          total-premiums: (+ (get total-premiums current-pool) premium-amount),
          total-claims-paid: (get total-claims-paid current-pool),
          available-balance: (+ (get available-balance current-pool) premium-amount)
        }
      )
    )
    (ok premium-amount)
  )
)

(define-public (file-insurance-claim (property-id uint))
  (let (
    (property (unwrap! (contract-call? .Rent-to-Own-Smart-Contract get-property property-id) ERR_PROPERTY_NOT_FOUND))
    (policy (unwrap! (map-get? insurance-policies { property-id: property-id, tenant: tx-sender }) ERR_INSURANCE_NOT_FOUND))
    (claim-id (var-get next-claim-id))
    (monthly-rent (get monthly-rent property))
  )
    (asserts! (is-eq (some tx-sender) (get tenant property)) ERR_UNAUTHORIZED)
    (asserts! (get is-active policy) ERR_INSURANCE_NOT_FOUND)
    
    (map-set insurance-claims
      { property-id: property-id, tenant: tx-sender, claim-id: claim-id }
      { requested-amount: monthly-rent, claim-block: stacks-block-height, is-approved: false, is-processed: false }
    )
    
    (var-set next-claim-id (+ claim-id u1))
    (ok claim-id)
  )
)

(define-public (process-claim (property-id uint) (tenant principal) (claim-id uint) (approve bool))
  (let (
    (property (unwrap! (contract-call? .Rent-to-Own-Smart-Contract get-property property-id) ERR_PROPERTY_NOT_FOUND))
    (claim (unwrap! (map-get? insurance-claims { property-id: property-id, tenant: tenant, claim-id: claim-id }) ERR_CLAIM_NOT_FOUND))
    (pool (unwrap! (map-get? insurance-pool { property-id: property-id }) ERR_INSUFFICIENT_INSURANCE_POOL))
  )
    (asserts! (is-eq tx-sender (get landlord property)) ERR_UNAUTHORIZED)
    (asserts! (not (get is-processed claim)) ERR_CLAIM_ALREADY_PROCESSED)
    
    (if approve
      (begin
        (asserts! (>= (get available-balance pool) (get requested-amount claim)) ERR_INSUFFICIENT_INSURANCE_POOL)
        (try! (as-contract (stx-transfer? (get requested-amount claim) tx-sender (get landlord property))))
        
        (map-set insurance-pool
          { property-id: property-id }
          {
            total-premiums: (get total-premiums pool),
            total-claims-paid: (+ (get total-claims-paid pool) (get requested-amount claim)),
            available-balance: (- (get available-balance pool) (get requested-amount claim))
          }
        )
      )
      false
    )
    
    (map-set insurance-claims
      { property-id: property-id, tenant: tenant, claim-id: claim-id }
      (merge claim { is-approved: approve, is-processed: true })
    )
    (ok true)
  )
)

(define-read-only (get-insurance-policy (property-id uint) (tenant principal))
  (map-get? insurance-policies { property-id: property-id, tenant: tenant })
)

(define-read-only (get-insurance-pool-status (property-id uint))
  (map-get? insurance-pool { property-id: property-id })
)

(define-read-only (get-claim-details (property-id uint) (tenant principal) (claim-id uint))
  (map-get? insurance-claims { property-id: property-id, tenant: tenant, claim-id: claim-id })
)
