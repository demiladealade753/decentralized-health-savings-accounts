;; =============================================================================
;; CRYPTO HSA - DECENTRALIZED HEALTH SAVINGS ACCOUNTS PLATFORM
;; =============================================================================
;; Manage HSA contributions and tax benefits
;; Integrate with DeFi protocols for higher yields
;; Automate medical expense reimbursements
;; Verify qualified medical expenses
;; Provide crypto-native healthcare savings

;; =============================================================================
;; ERROR CODES
;; =============================================================================

(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_INVALID_AMOUNT (err u101))
(define-constant ERR_CONTRIBUTION_LIMIT_EXCEEDED (err u102))
(define-constant ERR_INSUFFICIENT_BALANCE (err u103))
(define-constant ERR_INVALID_EXPENSE (err u104))
(define-constant ERR_NON_QUALIFIED_EXPENSE (err u105))
(define-constant ERR_ALREADY_REIMBURSED (err u106))
(define-constant ERR_ACCOUNT_NOT_FOUND (err u107))
(define-constant ERR_AGE_RESTRICTION (err u108))
(define-constant ERR_INVALID_TAX_YEAR (err u109))
(define-constant ERR_DEFI_PROTOCOL_ERROR (err u110))
(define-constant ERR_YIELD_FARMING_ERROR (err u111))

;; =============================================================================
;; CONSTANTS
;; =============================================================================

(define-constant CONTRACT_OWNER tx-sender)
(define-constant INDIVIDUAL_CONTRIBUTION_LIMIT_2024 u4300000000) ;; $4,300 in microSTX
(define-constant FAMILY_CONTRIBUTION_LIMIT_2024 u8550000000) ;; $8,550 in microSTX
(define-constant CATCH_UP_CONTRIBUTION_LIMIT u1000000000) ;; $1,000 additional for 55+
(define-constant MINIMUM_AGE_FOR_CATCH_UP u55)
(define-constant BLOCKS_PER_YEAR u52560) ;; Approximate blocks per year
(define-constant PENALTY_RATE_NON_QUALIFIED u2000) ;; 20% penalty for non-qualified distributions
(define-constant PRECISION u10000) ;; 100.00% = 10000
(define-constant MAX_YIELD_PROTOCOLS u10) ;; Maximum number of DeFi protocols

;; =============================================================================
;; DATA STRUCTURES
;; =============================================================================

;; HSA Account Information
(define-map hsa-accounts
  { account-holder: principal }
  {
    account-type: (string-ascii 16), ;; "Individual" or "Family"
    age: uint,
    contribution-limit: uint, ;; Annual contribution limit
    total-contributed-current-year: uint, ;; Current year contributions
    total-contributed-lifetime: uint, ;; Lifetime contributions
    current-balance: uint, ;; Current account balance
    defi-balance: uint, ;; Amount deployed in DeFi protocols
    total-withdrawals: uint, ;; Lifetime withdrawals
    qualified-withdrawals: uint, ;; Qualified medical expense withdrawals
    tax-year: uint, ;; Current tax year (block height based)
    created-at: uint, ;; Account creation block height
    last-contribution-date: uint, ;; Last contribution block height
    active: bool
  }
)

;; Medical expense claims
(define-map medical-expenses
  { expense-id: uint }
  {
    account-holder: principal,
    provider: (string-ascii 128), ;; Healthcare provider name
    expense-type: (string-ascii 64), ;; Type of medical expense
    amount: uint, ;; Expense amount
    expense-date: uint, ;; Date of service (block height)
    submitted-date: uint, ;; Date submitted for reimbursement
    verified: bool, ;; Whether expense is verified as qualified
    reimbursed: bool, ;; Whether reimbursement has been paid
    reimbursement-date: (optional uint), ;; Date of reimbursement
    documentation: (string-ascii 256), ;; IPFS hash or reference to documentation
    icd-code: (optional (string-ascii 16)), ;; ICD-10 diagnosis code
    cpt-code: (optional (string-ascii 16)) ;; CPT procedure code
  }
)

;; Qualified medical expense categories
(define-map qualified-expense-categories
  { category: (string-ascii 64) }
  {
    description: (string-ascii 256),
    requires-prescription: bool, ;; Whether prescription is required
    age-restricted: bool, ;; Whether there are age restrictions
    active: bool ;; Whether category is currently recognized
  }
)

;; DeFi protocol integration
(define-map defi-protocols
  { protocol-id: uint }
  {
    name: (string-ascii 64),
    contract-address: principal,
    apy: uint, ;; Annual percentage yield (basis points)
    risk-level: uint, ;; Risk level 1-5 (1=lowest risk)
    total-deposited: uint, ;; Total HSA funds in this protocol
    last-yield-update: uint, ;; Last yield calculation update
    active: bool
  }
)

;; HSA contribution history
(define-map contribution-history
  { account-holder: principal, contribution-id: uint }
  {
    amount: uint,
    contribution-type: (string-ascii 32), ;; "Employee", "Employer", "Catch-up"
    tax-year: uint,
    contribution-date: uint,
    employer: (optional principal) ;; If employer contribution
  }
)

;; Tax reporting data
(define-map tax-reporting
  { account-holder: principal, tax-year: uint }
  {
    total-contributions: uint,
    employer-contributions: uint,
    total-distributions: uint,
    qualified-distributions: uint,
    non-qualified-distributions: uint,
    penalties-owed: uint,
    form-8889-data: (string-ascii 512) ;; JSON data for Form 8889
  }
)

;; Yield farming positions
(define-map yield-positions
  { account-holder: principal, protocol-id: uint }
  {
    deposited-amount: uint,
    earned-yield: uint,
    deposit-date: uint,
    last-compound-date: uint,
    auto-compound: bool
  }
)

;; =============================================================================
;; DATA VARIABLES
;; =============================================================================

(define-data-var next-expense-id uint u1)
(define-data-var next-protocol-id uint u1)
(define-data-var next-contribution-id uint u1)
(define-data-var total-hsa-accounts uint u0)
(define-data-var total-hsa-balance uint u0)
(define-data-var total-defi-deployed uint u0)
(define-data-var total-yield-earned uint u0)
(define-data-var platform-fee-rate uint u50) ;; 0.5% platform fee
(define-data-var emergency-withdrawal-enabled bool true)
(define-data-var compliance-officer (optional principal) none)

;; =============================================================================
;; PRIVATE FUNCTIONS
;; =============================================================================

;; Calculate current tax year based on block height
(define-private (get-current-tax-year)
  (/ stacks-block-height BLOCKS_PER_YEAR)
)

;; Calculate age-appropriate contribution limit
(define-private (calculate-contribution-limit (age uint) (account-type (string-ascii 16)))
  (let (
    (base-limit (if (is-eq account-type "Family")
                   FAMILY_CONTRIBUTION_LIMIT_2024
                   INDIVIDUAL_CONTRIBUTION_LIMIT_2024))
    (catch-up (if (>= age MINIMUM_AGE_FOR_CATCH_UP)
                 CATCH_UP_CONTRIBUTION_LIMIT
                 u0))
  )
    (+ base-limit catch-up)
  )
)

;; Validate qualified medical expense
(define-private (is-qualified-expense (expense-type (string-ascii 64)))
  (match (map-get? qualified-expense-categories { category: expense-type })
    category
    (get active category)
    false
  )
)

;; Calculate penalty for non-qualified withdrawal
(define-private (calculate-penalty (amount uint) (age uint))
  (if (< age u65) ;; No penalty after age 65
    (/ (* amount PENALTY_RATE_NON_QUALIFIED) PRECISION)
    u0
  )
)

;; Update DeFi protocol yield
(define-private (update-protocol-yield (protocol-id uint) (new-apy uint))
  (match (map-get? defi-protocols { protocol-id: protocol-id })
    protocol
    (begin
      (map-set defi-protocols
        { protocol-id: protocol-id }
        (merge protocol {
          apy: new-apy,
          last-yield-update: stacks-block-height
        })
      )
      (ok true)
    )
    ERR_DEFI_PROTOCOL_ERROR
  )
)

;; Deploy funds to highest yielding protocol
(define-private (deploy-to-defi (account-holder principal) (amount uint))
  ;; Simplified implementation - would integrate with actual DeFi protocols
  (match (map-get? hsa-accounts { account-holder: account-holder })
    account
    (begin
      (map-set hsa-accounts
        { account-holder: account-holder }
        (merge account {
          defi-balance: (+ (get defi-balance account) amount),
          current-balance: (- (get current-balance account) amount)
        })
      )
      (var-set total-defi-deployed (+ (var-get total-defi-deployed) amount))
      (ok amount)
    )
    ERR_ACCOUNT_NOT_FOUND
  )
)

;; =============================================================================
;; PUBLIC FUNCTIONS - ADMIN
;; =============================================================================

;; Initialize qualified expense categories
(define-public (add-qualified-expense-category
  (category (string-ascii 64))
  (description (string-ascii 256))
  (requires-prescription bool)
  (age-restricted bool)
)
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    
    (map-set qualified-expense-categories
      { category: category }
      {
        description: description,
        requires-prescription: requires-prescription,
        age-restricted: age-restricted,
        active: true
      }
    )
    
    (ok true)
  )
)

;; Add DeFi protocol for yield farming
(define-public (add-defi-protocol
  (name (string-ascii 64))
  (contract-address principal)
  (initial-apy uint)
  (risk-level uint)
)
  (let (
    (protocol-id (var-get next-protocol-id))
  )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (and (>= risk-level u1) (<= risk-level u5)) ERR_INVALID_AMOUNT)
    
    (map-set defi-protocols
      { protocol-id: protocol-id }
      {
        name: name,
        contract-address: contract-address,
        apy: initial-apy,
        risk-level: risk-level,
        total-deposited: u0,
        last-yield-update: stacks-block-height,
        active: true
      }
    )
    
    (var-set next-protocol-id (+ protocol-id u1))
    (ok protocol-id)
  )
)

;; Set compliance officer
(define-public (set-compliance-officer (officer principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (var-set compliance-officer (some officer))
    (ok true)
  )
)

;; =============================================================================
;; PUBLIC FUNCTIONS - HSA MANAGEMENT
;; =============================================================================

;; Open HSA account
(define-public (open-hsa-account (account-type (string-ascii 16)) (age uint))
  (let (
    (contribution-limit (calculate-contribution-limit age account-type))
  )
    (asserts! (is-none (map-get? hsa-accounts { account-holder: tx-sender })) ERR_ACCOUNT_NOT_FOUND)
    (asserts! (or (is-eq account-type "Individual") (is-eq account-type "Family")) ERR_INVALID_AMOUNT)
    (asserts! (> age u18) ERR_AGE_RESTRICTION)
    
    (map-set hsa-accounts
      { account-holder: tx-sender }
      {
        account-type: account-type,
        age: age,
        contribution-limit: contribution-limit,
        total-contributed-current-year: u0,
        total-contributed-lifetime: u0,
        current-balance: u0,
        defi-balance: u0,
        total-withdrawals: u0,
        qualified-withdrawals: u0,
        tax-year: (get-current-tax-year),
        created-at: stacks-block-height,
        last-contribution-date: u0,
        active: true
      }
    )
    
    (var-set total-hsa-accounts (+ (var-get total-hsa-accounts) u1))
    (ok true)
  )
)

;; Make HSA contribution
(define-public (contribute (amount uint) (contribution-type (string-ascii 32)))
  (let (
    (account (unwrap! (map-get? hsa-accounts { account-holder: tx-sender }) ERR_ACCOUNT_NOT_FOUND))
    (current-tax-year (get-current-tax-year))
    (contribution-id (var-get next-contribution-id))
  )
    (asserts! (get active account) ERR_ACCOUNT_NOT_FOUND)
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (asserts! (<= (+ (get total-contributed-current-year account) amount)
                 (get contribution-limit account)) ERR_CONTRIBUTION_LIMIT_EXCEEDED)
    
    ;; Transfer contribution to contract
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    ;; Update account
    (map-set hsa-accounts
      { account-holder: tx-sender }
      (merge account {
        total-contributed-current-year: (+ (get total-contributed-current-year account) amount),
        total-contributed-lifetime: (+ (get total-contributed-lifetime account) amount),
        current-balance: (+ (get current-balance account) amount),
        last-contribution-date: stacks-block-height
      })
    )
    
    ;; Record contribution history
    (map-set contribution-history
      { account-holder: tx-sender, contribution-id: contribution-id }
      {
        amount: amount,
        contribution-type: contribution-type,
        tax-year: current-tax-year,
        contribution-date: stacks-block-height,
        employer: none
      }
    )
    
    ;; Update global statistics
    (var-set total-hsa-balance (+ (var-get total-hsa-balance) amount))
    (var-set next-contribution-id (+ contribution-id u1))
    
    ;; Auto-deploy to DeFi if balance is significant
    (if (> (get current-balance account) u5000000000) ;; $5,000 threshold
      (begin
        (try! (deploy-to-defi tx-sender (/ amount u2))) ;; Deploy 50% to DeFi
        true
      )
      true
    )
    
    (ok amount)
  )
)

;; Submit medical expense for reimbursement
(define-public (submit-medical-expense
  (provider (string-ascii 128))
  (expense-type (string-ascii 64))
  (amount uint)
  (expense-date uint)
  (documentation (string-ascii 256))
  (icd-code (optional (string-ascii 16)))
  (cpt-code (optional (string-ascii 16)))
)
  (let (
    (expense-id (var-get next-expense-id))
    (account (unwrap! (map-get? hsa-accounts { account-holder: tx-sender }) ERR_ACCOUNT_NOT_FOUND))
  )
    (asserts! (get active account) ERR_ACCOUNT_NOT_FOUND)
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (asserts! (is-qualified-expense expense-type) ERR_NON_QUALIFIED_EXPENSE)
    
    (map-set medical-expenses
      { expense-id: expense-id }
      {
        account-holder: tx-sender,
        provider: provider,
        expense-type: expense-type,
        amount: amount,
        expense-date: expense-date,
        submitted-date: stacks-block-height,
        verified: false,
        reimbursed: false,
        reimbursement-date: none,
        documentation: documentation,
        icd-code: icd-code,
        cpt-code: cpt-code
      }
    )
    
    (var-set next-expense-id (+ expense-id u1))
    (ok expense-id)
  )
)

;; Process reimbursement for verified medical expense
(define-public (process-reimbursement (expense-id uint))
  (let (
    (expense (unwrap! (map-get? medical-expenses { expense-id: expense-id }) ERR_INVALID_EXPENSE))
    (account (unwrap! (map-get? hsa-accounts { account-holder: (get account-holder expense) }) ERR_ACCOUNT_NOT_FOUND))
    (reimbursement-amount (get amount expense))
    (total-available (+ (get current-balance account) (get defi-balance account)))
  )
    (asserts! (get verified expense) ERR_NON_QUALIFIED_EXPENSE)
    (asserts! (not (get reimbursed expense)) ERR_ALREADY_REIMBURSED)
    (asserts! (>= total-available reimbursement-amount) ERR_INSUFFICIENT_BALANCE)
    
    ;; Withdraw from DeFi if needed
    (if (< (get current-balance account) reimbursement-amount)
      (let ((withdraw-from-defi (- reimbursement-amount (get current-balance account))))
        (map-set hsa-accounts
          { account-holder: (get account-holder expense) }
          (merge account {
            current-balance: (+ (get current-balance account) withdraw-from-defi),
            defi-balance: (- (get defi-balance account) withdraw-from-defi)
          })
        )
      )
      true
    )
    
    ;; Transfer reimbursement
    (try! (as-contract (stx-transfer? reimbursement-amount tx-sender (get account-holder expense))))
    
    ;; Update expense record
    (map-set medical-expenses
      { expense-id: expense-id }
      (merge expense {
        reimbursed: true,
        reimbursement-date: (some stacks-block-height)
      })
    )
    
    ;; Update account
    (let ((updated-account (unwrap! (map-get? hsa-accounts { account-holder: (get account-holder expense) }) ERR_ACCOUNT_NOT_FOUND)))
      (map-set hsa-accounts
        { account-holder: (get account-holder expense) }
        (merge updated-account {
          current-balance: (- (get current-balance updated-account) reimbursement-amount),
          total-withdrawals: (+ (get total-withdrawals updated-account) reimbursement-amount),
          qualified-withdrawals: (+ (get qualified-withdrawals updated-account) reimbursement-amount)
        })
      )
    )
    
    ;; Update global statistics
    (var-set total-hsa-balance (- (var-get total-hsa-balance) reimbursement-amount))
    
    (ok reimbursement-amount)
  )
)

;; Verify medical expense (compliance officer only)
(define-public (verify-medical-expense (expense-id uint))
  (let (
    (expense (unwrap! (map-get? medical-expenses { expense-id: expense-id }) ERR_INVALID_EXPENSE))
  )
    (asserts! (or (is-eq tx-sender CONTRACT_OWNER)
                 (is-eq (some tx-sender) (var-get compliance-officer))) ERR_UNAUTHORIZED)
    
    (map-set medical-expenses
      { expense-id: expense-id }
      (merge expense { verified: true })
    )
    
    (ok true)
  )
)

;; =============================================================================
;; READ-ONLY FUNCTIONS
;; =============================================================================

;; Get HSA account information
(define-read-only (get-hsa-account (account-holder principal))
  (map-get? hsa-accounts { account-holder: account-holder })
)

;; Get medical expense information
(define-read-only (get-medical-expense (expense-id uint))
  (map-get? medical-expenses { expense-id: expense-id })
)

;; Get qualified expense category information
(define-read-only (get-expense-category (category (string-ascii 64)))
  (map-get? qualified-expense-categories { category: category })
)

;; Get DeFi protocol information
(define-read-only (get-defi-protocol (protocol-id uint))
  (map-get? defi-protocols { protocol-id: protocol-id })
)

;; Calculate total account value including DeFi positions
(define-read-only (get-total-account-value (account-holder principal))
  (match (map-get? hsa-accounts { account-holder: account-holder })
    account
    (ok (+ (get current-balance account) (get defi-balance account)))
    ERR_ACCOUNT_NOT_FOUND
  )
)

;; Get tax reporting data
(define-read-only (get-tax-reporting (account-holder principal) (tax-year uint))
  (map-get? tax-reporting { account-holder: account-holder, tax-year: tax-year })
)

;; Get platform statistics
(define-read-only (get-platform-stats)
  (ok {
    total-accounts: (var-get total-hsa-accounts),
    total-balance: (var-get total-hsa-balance),
    total-defi-deployed: (var-get total-defi-deployed),
    total-yield-earned: (var-get total-yield-earned),
    next-expense-id: (var-get next-expense-id)
  })
)

;; Calculate potential tax savings
(define-read-only (calculate-tax-savings (contribution-amount uint) (tax-bracket uint))
  (ok (/ (* contribution-amount tax-bracket) PRECISION))
)
