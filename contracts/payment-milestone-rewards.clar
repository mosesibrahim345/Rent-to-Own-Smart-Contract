(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_PROPERTY_NOT_FOUND (err u101))
(define-constant ERR_INVALID_AMOUNT (err u103))
(define-constant ERR_MILESTONE_NOT_FOUND (err u500))
(define-constant ERR_MILESTONE_ALREADY_CLAIMED (err u501))
(define-constant ERR_MILESTONE_NOT_REACHED (err u502))
(define-constant ERR_INSUFFICIENT_REWARD_POOL (err u503))

(define-map reward-pools
  { property-id: uint }
  { total-deposited: uint, total-claimed: uint, is-active: bool }
)

(define-map milestones
  { property-id: uint, milestone-percentage: uint }
  { reward-amount: uint, description: (string-ascii 50) }
)

(define-map claimed-milestones
  { property-id: uint, tenant: principal, milestone-percentage: uint }
  { claimed-block: uint, reward-received: uint }
)

(define-public (create-reward-pool (property-id uint) (deposit-amount uint))
  (let ((property (unwrap! (contract-call? .Rent-to-Own-Smart-Contract get-property property-id) ERR_PROPERTY_NOT_FOUND)))
    (asserts! (is-eq tx-sender (get landlord property)) ERR_UNAUTHORIZED)
    (asserts! (> deposit-amount u0) ERR_INVALID_AMOUNT)
    
    (try! (stx-transfer? deposit-amount tx-sender (as-contract tx-sender)))
    
    (let ((current-pool (default-to { total-deposited: u0, total-claimed: u0, is-active: true } 
                         (map-get? reward-pools { property-id: property-id }))))
      (map-set reward-pools
        { property-id: property-id }
        { 
          total-deposited: (+ (get total-deposited current-pool) deposit-amount),
          total-claimed: (get total-claimed current-pool),
          is-active: true
        }
      )
    )
    (ok true)
  )
)

(define-public (set-milestone (property-id uint) (milestone-percentage uint) (reward-amount uint) (description (string-ascii 50)))
  (let ((property (unwrap! (contract-call? .Rent-to-Own-Smart-Contract get-property property-id) ERR_PROPERTY_NOT_FOUND)))
    (asserts! (is-eq tx-sender (get landlord property)) ERR_UNAUTHORIZED)
    (asserts! (and (> milestone-percentage u0) (<= milestone-percentage u100)) ERR_INVALID_AMOUNT)
    (asserts! (> reward-amount u0) ERR_INVALID_AMOUNT)
    
    (map-set milestones
      { property-id: property-id, milestone-percentage: milestone-percentage }
      { reward-amount: reward-amount, description: description }
    )
    (ok true)
  )
)

(define-public (claim-milestone-reward (property-id uint) (milestone-percentage uint))
  (let (
    (property (unwrap! (contract-call? .Rent-to-Own-Smart-Contract get-property property-id) ERR_PROPERTY_NOT_FOUND))
    (milestone (unwrap! (map-get? milestones { property-id: property-id, milestone-percentage: milestone-percentage }) ERR_MILESTONE_NOT_FOUND))
    (pool (unwrap! (map-get? reward-pools { property-id: property-id }) ERR_INSUFFICIENT_REWARD_POOL))
    (progress-result (unwrap! (contract-call? .Rent-to-Own-Smart-Contract get-ownership-progress property-id) ERR_PROPERTY_NOT_FOUND))
    (current-progress (get progress-percentage progress-result))
    (reward-amount (get reward-amount milestone))
  )
    (asserts! (is-eq (some tx-sender) (get tenant property)) ERR_UNAUTHORIZED)
    (asserts! (get is-active pool) ERR_INSUFFICIENT_REWARD_POOL)
    (asserts! (>= current-progress milestone-percentage) ERR_MILESTONE_NOT_REACHED)
    (asserts! (is-none (map-get? claimed-milestones { property-id: property-id, tenant: tx-sender, milestone-percentage: milestone-percentage })) ERR_MILESTONE_ALREADY_CLAIMED)
    (asserts! (>= (- (get total-deposited pool) (get total-claimed pool)) reward-amount) ERR_INSUFFICIENT_REWARD_POOL)
    
    (try! (as-contract (stx-transfer? reward-amount tx-sender tx-sender)))
    
    (map-set claimed-milestones
      { property-id: property-id, tenant: tx-sender, milestone-percentage: milestone-percentage }
      { claimed-block: stacks-block-height, reward-received: reward-amount }
    )
    
    (map-set reward-pools
      { property-id: property-id }
      (merge pool { total-claimed: (+ (get total-claimed pool) reward-amount) })
    )
    (ok reward-amount)
  )
)

(define-read-only (get-reward-pool (property-id uint))
  (map-get? reward-pools { property-id: property-id })
)

(define-read-only (get-milestone-details (property-id uint) (milestone-percentage uint))
  (map-get? milestones { property-id: property-id, milestone-percentage: milestone-percentage })
)

(define-read-only (has-claimed-milestone (property-id uint) (tenant principal) (milestone-percentage uint))
  (is-some (map-get? claimed-milestones { property-id: property-id, tenant: tenant, milestone-percentage: milestone-percentage }))
)
