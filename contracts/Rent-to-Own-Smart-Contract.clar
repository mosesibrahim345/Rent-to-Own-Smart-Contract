(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_PROPERTY_NOT_FOUND (err u101))
(define-constant ERR_PROPERTY_ALREADY_EXISTS (err u102))
(define-constant ERR_INVALID_AMOUNT (err u103))
(define-constant ERR_PAYMENT_OVERDUE (err u104))
(define-constant ERR_INSUFFICIENT_PAYMENT (err u105))
(define-constant ERR_PROPERTY_NOT_ACTIVE (err u106))
(define-constant ERR_ALREADY_OWNER (err u107))
(define-constant ERR_NOT_TENANT (err u108))

(define-constant ERR_ESCROW_NOT_FOUND (err u200))
(define-constant ERR_ESCROW_ALREADY_EXISTS (err u201))
(define-constant ERR_ESCROW_INSUFFICIENT_FUNDS (err u202))
(define-constant ERR_ESCROW_NOT_OVERDUE (err u203))
(define-map properties
  { property-id: uint }
  {
    landlord: principal,
    tenant: (optional principal),
    monthly-rent: uint,
    ownership-percentage: uint,
    total-paid: uint,
    ownership-threshold: uint,
    last-payment-block: uint,
    payment-due-interval: uint,
    is-active: bool,
    property-value: uint
  }
)

(define-map tenant-payments
  { property-id: uint, tenant: principal, payment-id: uint }
  {
    amount: uint,
    ownership-contribution: uint,
    payment-block: uint,
    is-rent: bool
  }
)

(define-data-var next-property-id uint u1)
(define-data-var next-payment-id uint u1)

(define-public (create-property 
  (monthly-rent uint)
  (ownership-percentage uint)
  (ownership-threshold uint)
  (payment-due-interval uint)
  (property-value uint))
  (let ((property-id (var-get next-property-id)))
    (asserts! (> monthly-rent u0) ERR_INVALID_AMOUNT)
    (asserts! (and (> ownership-percentage u0) (<= ownership-percentage u100)) ERR_INVALID_AMOUNT)
    (asserts! (> ownership-threshold u0) ERR_INVALID_AMOUNT)
    (asserts! (> payment-due-interval u0) ERR_INVALID_AMOUNT)
    (asserts! (> property-value u0) ERR_INVALID_AMOUNT)
    (asserts! (is-none (map-get? properties { property-id: property-id })) ERR_PROPERTY_ALREADY_EXISTS)
    
    (map-set properties
      { property-id: property-id }
      {
        landlord: tx-sender,
        tenant: none,
        monthly-rent: monthly-rent,
        ownership-percentage: ownership-percentage,
        total-paid: u0,
        ownership-threshold: ownership-threshold,
        last-payment-block: u0,
        payment-due-interval: payment-due-interval,
        is-active: true,
        property-value: property-value
      }
    )
    
    (var-set next-property-id (+ property-id u1))
    (ok property-id)
  )
)

(define-public (register-as-tenant (property-id uint))
  (let ((property (unwrap! (map-get? properties { property-id: property-id }) ERR_PROPERTY_NOT_FOUND)))
    (asserts! (get is-active property) ERR_PROPERTY_NOT_ACTIVE)
    (asserts! (is-none (get tenant property)) ERR_UNAUTHORIZED)
    
    (map-set properties
      { property-id: property-id }
      (merge property { tenant: (some tx-sender) })
    )
    (ok true)
  )
)

(define-public (pay-rent (property-id uint))
  (let (
    (property (unwrap! (map-get? properties { property-id: property-id }) ERR_PROPERTY_NOT_FOUND))
    (payment-id (var-get next-payment-id))
    (current-block stacks-block-height)
    (monthly-rent (get monthly-rent property))
    (ownership-contribution (/ (* monthly-rent (get ownership-percentage property)) u100))
  )
    (asserts! (get is-active property) ERR_PROPERTY_NOT_ACTIVE)
    (asserts! (is-eq (some tx-sender) (get tenant property)) ERR_NOT_TENANT)
    (asserts! (> monthly-rent u0) ERR_INVALID_AMOUNT)
    
    (let ((last-payment (get last-payment-block property)))
      (asserts! 
        (or 
          (is-eq last-payment u0)
          (>= current-block (+ last-payment (get payment-due-interval property)))
        ) 
        ERR_PAYMENT_OVERDUE
      )
    )
    
    (try! (stx-transfer? monthly-rent tx-sender (get landlord property)))
    
    (map-set tenant-payments
      { property-id: property-id, tenant: tx-sender, payment-id: payment-id }
      {
        amount: monthly-rent,
        ownership-contribution: ownership-contribution,
        payment-block: current-block,
        is-rent: true
      }
    )
    
    (let ((new-total-paid (+ (get total-paid property) ownership-contribution)))
      (map-set properties
        { property-id: property-id }
        (merge property {
          total-paid: new-total-paid,
          last-payment-block: current-block
        })
      )
      
      (var-set next-payment-id (+ payment-id u1))
      
      (if (>= new-total-paid (get ownership-threshold property))
        (begin
          (map-set properties
            { property-id: property-id }
            (merge property {
              landlord: tx-sender,
              tenant: none,
              is-active: false,
              total-paid: new-total-paid,
              last-payment-block: current-block
            })
          )
          (ok { payment-successful: true, ownership-transferred: true })
        )
        (ok { payment-successful: true, ownership-transferred: false })
      )
    )
  )
)

(define-public (make-additional-payment (property-id uint) (amount uint))
  (let (
    (property (unwrap! (map-get? properties { property-id: property-id }) ERR_PROPERTY_NOT_FOUND))
    (payment-id (var-get next-payment-id))
    (current-block stacks-block-height)
  )
    (asserts! (get is-active property) ERR_PROPERTY_NOT_ACTIVE)
    (asserts! (is-eq (some tx-sender) (get tenant property)) ERR_NOT_TENANT)
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    
    (try! (stx-transfer? amount tx-sender (get landlord property)))
    
    (map-set tenant-payments
      { property-id: property-id, tenant: tx-sender, payment-id: payment-id }
      {
        amount: amount,
        ownership-contribution: amount,
        payment-block: current-block,
        is-rent: false
      }
    )
    
    (let ((new-total-paid (+ (get total-paid property) amount)))
      (map-set properties
        { property-id: property-id }
        (merge property { total-paid: new-total-paid })
      )
      
      (var-set next-payment-id (+ payment-id u1))
      
      (if (>= new-total-paid (get ownership-threshold property))
        (begin
          (map-set properties
            { property-id: property-id }
            (merge property {
              landlord: tx-sender,
              tenant: none,
              is-active: false,
              total-paid: new-total-paid
            })
          )
          (ok { payment-successful: true, ownership-transferred: true })
        )
        (ok { payment-successful: true, ownership-transferred: false })
      )
    )
  )
)

(define-public (terminate-contract (property-id uint))
  (let ((property (unwrap! (map-get? properties { property-id: property-id }) ERR_PROPERTY_NOT_FOUND)))
    (asserts! (is-eq tx-sender (get landlord property)) ERR_UNAUTHORIZED)
    (asserts! (get is-active property) ERR_PROPERTY_NOT_ACTIVE)
    
    (map-set properties
      { property-id: property-id }
      (merge property {
        tenant: none,
        is-active: false
      })
    )
    (ok true)
  )
)

(define-read-only (get-property (property-id uint))
  (map-get? properties { property-id: property-id })
)

(define-read-only (get-payment-details (property-id uint) (tenant principal) (payment-id uint))
  (map-get? tenant-payments { property-id: property-id, tenant: tenant, payment-id: payment-id })
)

(define-read-only (get-ownership-progress (property-id uint))
  (let ((property (unwrap! (map-get? properties { property-id: property-id }) ERR_PROPERTY_NOT_FOUND)))
    (ok {
      total-paid: (get total-paid property),
      ownership-threshold: (get ownership-threshold property),
      progress-percentage: (/ (* (get total-paid property) u100) (get ownership-threshold property)),
      remaining-amount: (- (get ownership-threshold property) (get total-paid property))
    })
  )
)

(define-read-only (is-payment-due (property-id uint))
  (let ((property (unwrap! (map-get? properties { property-id: property-id }) ERR_PROPERTY_NOT_FOUND)))
    (let ((last-payment (get last-payment-block property)))
      (ok (or 
        (is-eq last-payment u0)
        (>= stacks-block-height (+ last-payment (get payment-due-interval property)))
      ))
    )
  )
)

(define-read-only (get-next-payment-due (property-id uint))
  (let ((property (unwrap! (map-get? properties { property-id: property-id }) ERR_PROPERTY_NOT_FOUND)))
    (let ((last-payment (get last-payment-block property)))
      (if (is-eq last-payment u0)
        (ok stacks-block-height)
        (ok (+ last-payment (get payment-due-interval property)))
      )
    )
  )
)

(define-read-only (get-contract-stats)
  (ok {
    total-properties: (- (var-get next-property-id) u1),
    total-payments: (- (var-get next-payment-id) u1)
  })
)


(define-map rent-escrow
  { property-id: uint, tenant: principal }
  {
    escrowed-amount: uint,
    deposit-block: uint,
    penalty-rate: uint,
    is-active: bool
  }
)

(define-public (deposit-rent-escrow (property-id uint) (penalty-rate uint))
  (let (
    (property (unwrap! (map-get? properties { property-id: property-id }) ERR_PROPERTY_NOT_FOUND))
    (monthly-rent (get monthly-rent property))
    (current-block stacks-block-height)
  )
    (asserts! (get is-active property) ERR_PROPERTY_NOT_ACTIVE)
    (asserts! (is-eq (some tx-sender) (get tenant property)) ERR_NOT_TENANT)
    (asserts! (> penalty-rate u0) ERR_INVALID_AMOUNT)
    (asserts! (is-none (map-get? rent-escrow { property-id: property-id, tenant: tx-sender })) ERR_ESCROW_ALREADY_EXISTS)
    
    (try! (stx-transfer? monthly-rent tx-sender (as-contract tx-sender)))
    
    (map-set rent-escrow
      { property-id: property-id, tenant: tx-sender }
      {
        escrowed-amount: monthly-rent,
        deposit-block: current-block,
        penalty-rate: penalty-rate,
        is-active: true
      }
    )
    (ok true)
  )
)

(define-public (release-escrow-rent (property-id uint) (tenant principal))
  (let (
    (property (unwrap! (map-get? properties { property-id: property-id }) ERR_PROPERTY_NOT_FOUND))
    (escrow (unwrap! (map-get? rent-escrow { property-id: property-id, tenant: tenant }) ERR_ESCROW_NOT_FOUND))
    (current-block stacks-block-height)
    (blocks-late (- current-block (+ (get deposit-block escrow) (get payment-due-interval property))))
    (penalty-amount (if (> blocks-late u0) (/ (* (get escrowed-amount escrow) (get penalty-rate escrow) blocks-late) u10000) u0))
    (final-amount (- (get escrowed-amount escrow) penalty-amount))
  )
    (asserts! (is-eq tx-sender (get landlord property)) ERR_UNAUTHORIZED)
    (asserts! (get is-active escrow) ERR_ESCROW_NOT_FOUND)
    (asserts! (>= current-block (+ (get deposit-block escrow) (get payment-due-interval property))) ERR_ESCROW_NOT_OVERDUE)
    
    (try! (as-contract (stx-transfer? final-amount tx-sender (get landlord property))))
    
    (if (> penalty-amount u0)
      (begin
        (try! (as-contract (stx-transfer? penalty-amount tx-sender tenant)))
        true
      )
      true
    ) 
    
    (map-set rent-escrow
      { property-id: property-id, tenant: tenant }
      (merge escrow { is-active: false })
    )
    
    (let ((ownership-contribution (/ (* final-amount (get ownership-percentage property)) u100)))
      (map-set properties
        { property-id: property-id }
        (merge property {
          total-paid: (+ (get total-paid property) ownership-contribution),
          last-payment-block: current-block
        })
      )
    )
    (ok { amount-released: final-amount, penalty-deducted: penalty-amount })
  )
)

(define-read-only (get-escrow-details (property-id uint) (tenant principal))
  (map-get? rent-escrow { property-id: property-id, tenant: tenant })
)

(define-read-only (calculate-escrow-penalty (property-id uint) (tenant principal))
  (let (
    (property (unwrap! (map-get? properties { property-id: property-id }) ERR_PROPERTY_NOT_FOUND))
    (escrow (unwrap! (map-get? rent-escrow { property-id: property-id, tenant: tenant }) ERR_ESCROW_NOT_FOUND))
    (current-block stacks-block-height)
    (blocks-late (- current-block (+ (get deposit-block escrow) (get payment-due-interval property))))
    (penalty-amount (if (> blocks-late u0) (/ (* (get escrowed-amount escrow) (get penalty-rate escrow) blocks-late) u10000) u0))
  )
    (ok {
      blocks-late: blocks-late,
      penalty-amount: penalty-amount,
      remaining-amount: (- (get escrowed-amount escrow) penalty-amount)
    })
  )
)
