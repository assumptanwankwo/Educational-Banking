;; EduLoan Manager - Decentralized Education Financing Smart Contract
;; A comprehensive blockchain-based platform for managing educational loans throughout their complete lifecycle.
;; This contract facilitates loan origination, institutional approval workflows, automated disbursement,
;; structured repayment tracking, and default management for educational financing.

;; CONSTANTS AND ERROR DEFINITIONS

;; Contract Configuration Constants
(define-constant contract-administrator tx-sender)
(define-constant maximum-loan-duration-months u240) ;; 20 years max
(define-constant minimum-loan-amount u1000000) ;; 1000 STX minimum (in microSTX)
(define-constant maximum-interest-rate-basis-points u15000) ;; 150% max annual rate
(define-constant maximum-loans-per-borrower u10)
(define-constant loan-application-fee u50000) ;; 50 STX application fee
(define-constant maximum-credit-score u850)
(define-constant minimum-credit-score u300)
(define-constant maximum-institutional-loan-limit u1000000000000) ;; Maximum loan limit for institutions
(define-constant maximum-discount-rate u10000) ;; 100% max discount rate

;; Error Code Definitions
(define-constant ERR-UNAUTHORIZED-ACCESS (err u1001))
(define-constant ERR-LOAN-NOT-FOUND (err u1002))
(define-constant ERR-INVALID-LOAN-AMOUNT (err u1003))
(define-constant ERR-LOAN-ALREADY-EXISTS (err u1004))
(define-constant ERR-LOAN-NOT-APPROVED-FOR-DISBURSEMENT (err u1005))
(define-constant ERR-LOAN-ALREADY-DISBURSED (err u1006))
(define-constant ERR-INSUFFICIENT-PAYMENT-AMOUNT (err u1007))
(define-constant ERR-LOAN-FULLY-REPAID (err u1008))
(define-constant ERR-INVALID-LOAN-STATUS (err u1009))
(define-constant ERR-FUND-TRANSFER-FAILED (err u1010))
(define-constant ERR-MAXIMUM-LOANS-EXCEEDED (err u1011))
(define-constant ERR-INVALID-INTEREST-RATE (err u1012))
(define-constant ERR-INVALID-DURATION (err u1013))
(define-constant ERR-INSUFFICIENT-APPLICATION-FEE (err u1014))
(define-constant ERR-LIST-OPERATION-FAILED (err u1015))
(define-constant ERR-INVALID-CREDIT-SCORE (err u1016))
(define-constant ERR-INVALID-INSTITUTION-PARAMS (err u1017))
(define-constant ERR-INVALID-WITHDRAWAL-AMOUNT (err u1018))

;; STATE VARIABLES

;; Global Contract State
(define-data-var current-loan-identifier uint u1)
(define-data-var total-active-loans uint u0)
(define-data-var cumulative-disbursed-amount uint u0)
(define-data-var total-collected-fees uint u0)
(define-data-var contract-operational-status bool true)

;; DATA STRUCTURES AND STORAGE MAPS

;; Primary Loan Records Storage
(define-map educational-loan-records
  { loan-identifier: uint }
  {
    primary-borrower: principal,
    requested-loan-amount: uint,
    approved-loan-amount: uint,
    annual-interest-rate-basis-points: uint,
    loan-term-months: uint,
    current-loan-status: (string-ascii 35),
    application-submitted-block: uint,
    loan-approval-block: (optional uint),
    funds-disbursement-block: (optional uint),
    total-amount-repaid: uint,
    calculated-monthly-payment: uint,
    educational-institution-name: (string-ascii 150),
    academic-program-title: (string-ascii 150),
    borrower-credit-score: uint,
    loan-purpose-category: (string-ascii 50)
  }
)

;; Borrower Portfolio Tracking
(define-map borrower-loan-portfolio
  { borrower-principal: principal }
  { 
    active-loan-identifiers: (list 10 uint),
    total-borrowed-amount: uint,
    borrower-registration-block: uint,
    borrower-credit-rating: uint
  }
)

;; Payment Transaction History
(define-map loan-payment-transactions
  { loan-identifier: uint, transaction-sequence-number: uint }
  {
    payment-amount: uint,
    payment-processed-block: uint,
    outstanding-balance-after-payment: uint,
    payment-type: (string-ascii 20)
  }
)

;; Institutional Partnership Registry
(define-map approved-educational-institutions
  { institution-identifier: (string-ascii 150) }
  {
    institution-approval-status: bool,
    partnership-established-block: uint,
    maximum-loan-limit: uint,
    institution-discount-rate: uint
  }
)

;; READ-ONLY QUERY FUNCTIONS

;; Retrieve comprehensive loan information by loan identifier
(define-read-only (get-educational-loan-details (loan-identifier uint))
  (map-get? educational-loan-records { loan-identifier: loan-identifier })
)

;; Get complete borrower portfolio including all active loans
(define-read-only (get-borrower-portfolio-summary (borrower-principal principal))
  (default-to 
    { 
      active-loan-identifiers: (list),
      total-borrowed-amount: u0,
      borrower-registration-block: u0,
      borrower-credit-rating: u0
    } 
    (map-get? borrower-loan-portfolio { borrower-principal: borrower-principal })
  )
)

;; Retrieve specific payment transaction details
(define-read-only (get-loan-payment-history (loan-identifier uint) (transaction-sequence-number uint))
  (map-get? loan-payment-transactions 
    { loan-identifier: loan-identifier, transaction-sequence-number: transaction-sequence-number }
  )
)

;; Get the next available loan identifier
(define-read-only (get-current-loan-identifier)
  (var-get current-loan-identifier)
)

;; Retrieve comprehensive platform operational statistics
(define-read-only (get-platform-statistics)
  {
    total-loans-originated: (- (var-get current-loan-identifier) u1),
    active-loans-count: (var-get total-active-loans),
    cumulative-disbursed-funds: (var-get cumulative-disbursed-amount),
    total-application-fees-collected: (var-get total-collected-fees),
    platform-operational-status: (var-get contract-operational-status)
  }
)

;; Calculate monthly payment using standard amortization formula
(define-read-only (calculate-monthly-payment-amount (principal-amount uint) (annual-rate-basis-points uint) (term-months uint))
  (let (
    (monthly-interest-rate (/ annual-rate-basis-points u120000)) ;; Convert to monthly decimal
    (payment-numerator (* principal-amount monthly-interest-rate))
    (rate-factor (+ u1 monthly-interest-rate))
    (payment-denominator (- u1 (pow rate-factor (- u0 term-months))))
  )
    (if (is-eq monthly-interest-rate u0)
        (/ principal-amount term-months)
        (/ payment-numerator payment-denominator)
    )
  )
)

;; Calculate remaining balance for a specific loan
(define-read-only (get-outstanding-loan-balance (loan-identifier uint))
  (match (get-educational-loan-details loan-identifier)
    loan-record
    (let (
      (approved-amount (get approved-loan-amount loan-record))
      (repaid-amount (get total-amount-repaid loan-record))
    )
      (ok (- approved-amount repaid-amount))
    )
    ERR-LOAN-NOT-FOUND
  )
)

;; Verify if educational institution is approved for loan partnerships
(define-read-only (check-institution-approval-status (institution-name (string-ascii 150)))
  (match (map-get? approved-educational-institutions { institution-identifier: institution-name })
    institution-data (ok (get institution-approval-status institution-data))
    (ok false)
  )
)

;; PRIVATE UTILITY FUNCTIONS

;; Add new loan to borrower's portfolio tracking
(define-private (register-loan-with-borrower (borrower-principal principal) (loan-identifier uint))
  (let (
    (current-portfolio (get-borrower-portfolio-summary borrower-principal))
    (current-loan-list (get active-loan-identifiers current-portfolio))
    (updated-loan-list (unwrap! (as-max-len? (append current-loan-list loan-identifier) u10) ERR-LIST-OPERATION-FAILED))
  )
    (map-set borrower-loan-portfolio
      { borrower-principal: borrower-principal }
      (merge current-portfolio { active-loan-identifiers: updated-loan-list })
    )
    (ok true)
  )
)

;; Comprehensive validation and sanitization of loan application parameters
(define-private (validate-and-sanitize-loan-params (amount uint) (rate uint) (duration uint))
  (begin
    (asserts! (>= amount minimum-loan-amount) ERR-INVALID-LOAN-AMOUNT)
    (asserts! (<= rate maximum-interest-rate-basis-points) ERR-INVALID-INTEREST-RATE)
    (asserts! (and (> duration u0) (<= duration maximum-loan-duration-months)) ERR-INVALID-DURATION)
    (ok {
      validated-amount: amount,
      validated-rate: rate,
      validated-duration: duration
    })
  )
)

;; Validate and sanitize credit score input
(define-private (validate-and-sanitize-credit-score (credit-score uint))
  (begin
    (asserts! (and (>= credit-score minimum-credit-score) (<= credit-score maximum-credit-score)) ERR-INVALID-CREDIT-SCORE)
    (ok credit-score)
  )
)

;; Validate and sanitize string inputs for non-empty content
(define-private (validate-and-sanitize-string (input-string (string-ascii 150)))
  (begin
    (asserts! (> (len input-string) u0) ERR-INVALID-LOAN-AMOUNT) ;; Reusing error for non-empty validation
    (ok input-string)
  )
)

;; Validate and sanitize institution parameters
(define-private (validate-and-sanitize-institution-params (max-loan-limit uint) (discount-rate uint))
  (begin
    (asserts! (and (> max-loan-limit u0) (<= max-loan-limit maximum-institutional-loan-limit)) ERR-INVALID-INSTITUTION-PARAMS)
    (asserts! (<= discount-rate maximum-discount-rate) ERR-INVALID-INSTITUTION-PARAMS)
    (ok {
      validated-max-limit: max-loan-limit,
      validated-discount-rate: discount-rate
    })
  )
)

;; Calculate total outstanding debt for borrower across all loans
(define-private (calculate-total-borrower-exposure (borrower-principal principal))
  (let (
    (borrower-portfolio (get-borrower-portfolio-summary borrower-principal))
    (loan-identifiers (get active-loan-identifiers borrower-portfolio))
  )
    (fold calculate-loan-balance loan-identifiers u0)
  )
)

;; Helper function to accumulate loan balances
(define-private (calculate-loan-balance (loan-identifier uint) (accumulator uint))
  (match (get-outstanding-loan-balance loan-identifier)
    ok-balance (+ accumulator ok-balance)
    err-value accumulator
  )
)

;; PUBLIC TRANSACTION FUNCTIONS

;; Loan Application and Origination
;; Submit new educational loan application with comprehensive borrower information
(define-public (submit-educational-loan-application
  (requested-amount uint) 
  (preferred-interest-rate uint) 
  (desired-term-months uint)
  (institution-name (string-ascii 150))
  (program-title (string-ascii 150))
  (loan-purpose (string-ascii 50))
  (declared-credit-score uint))
  (let (
    (new-loan-identifier (var-get current-loan-identifier))
    (current-borrower-portfolio (get-borrower-portfolio-summary tx-sender))
    (current-loan-count (len (get active-loan-identifiers current-borrower-portfolio)))
  )
    ;; Validate contract operational status first
    (asserts! (var-get contract-operational-status) ERR-UNAUTHORIZED-ACCESS)
    
    ;; Check borrower loan limit
    (asserts! (< current-loan-count maximum-loans-per-borrower) ERR-MAXIMUM-LOANS-EXCEEDED)
    
    ;; Perform all input validation upfront
    (asserts! (>= requested-amount minimum-loan-amount) ERR-INVALID-LOAN-AMOUNT)
    (asserts! (<= preferred-interest-rate maximum-interest-rate-basis-points) ERR-INVALID-INTEREST-RATE)
    (asserts! (and (> desired-term-months u0) (<= desired-term-months maximum-loan-duration-months)) ERR-INVALID-DURATION)
    (asserts! (and (>= declared-credit-score minimum-credit-score) (<= declared-credit-score maximum-credit-score)) ERR-INVALID-CREDIT-SCORE)
    (asserts! (> (len institution-name) u0) ERR-INVALID-LOAN-AMOUNT)
    (asserts! (> (len program-title) u0) ERR-INVALID-LOAN-AMOUNT)
    (asserts! (> (len loan-purpose) u0) ERR-INVALID-LOAN-AMOUNT)
    
    ;; Calculate monthly payment with validated inputs
    (let (
      (calculated-monthly-payment (calculate-monthly-payment-amount requested-amount preferred-interest-rate desired-term-months))
    )
      ;; Process application fee
      (match (stx-transfer? loan-application-fee tx-sender contract-administrator)
        fee-transfer-success
        (begin
          ;; Create comprehensive loan record with validated data
          (map-set educational-loan-records
            { loan-identifier: new-loan-identifier }
            {
              primary-borrower: tx-sender,
              requested-loan-amount: requested-amount,
              approved-loan-amount: u0,
              annual-interest-rate-basis-points: preferred-interest-rate,
              loan-term-months: desired-term-months,
              current-loan-status: "application-pending",
              application-submitted-block: stacks-block-height,
              loan-approval-block: none,
              funds-disbursement-block: none,
              total-amount-repaid: u0,
              calculated-monthly-payment: calculated-monthly-payment,
              educational-institution-name: institution-name,
              academic-program-title: program-title,
              borrower-credit-score: declared-credit-score,
              loan-purpose-category: loan-purpose
            }
          )
          
          ;; Register loan with borrower portfolio
          (try! (register-loan-with-borrower tx-sender new-loan-identifier))
          
          ;; Update global state
          (var-set current-loan-identifier (+ new-loan-identifier u1))
          (var-set total-collected-fees (+ (var-get total-collected-fees) loan-application-fee))
          
          (ok new-loan-identifier)
        )
        fee-transfer-error ERR-FUND-TRANSFER-FAILED
      )
    )
  )
)

;; Administrative Loan Approval Process
;; Administrative approval of educational loan with final terms
(define-public (approve-educational-loan (loan-identifier uint) (final-approved-amount uint) (final-interest-rate uint))
  (let (
    (existing-loan-record (unwrap! (get-educational-loan-details loan-identifier) ERR-LOAN-NOT-FOUND))
  )
    ;; Administrative authorization check
    (asserts! (is-eq tx-sender contract-administrator) ERR-UNAUTHORIZED-ACCESS)
    
    ;; Validate current loan status
    (asserts! (is-eq (get current-loan-status existing-loan-record) "application-pending") ERR-INVALID-LOAN-STATUS)
    
    ;; Validate approved parameters
    (asserts! (> final-approved-amount u0) ERR-INVALID-LOAN-AMOUNT)
    (asserts! (<= final-interest-rate maximum-interest-rate-basis-points) ERR-INVALID-INTEREST-RATE)
    
    ;; Calculate monthly payment after validation
    (let (
      (recalculated-monthly-payment (calculate-monthly-payment-amount 
                                     final-approved-amount 
                                     final-interest-rate 
                                     (get loan-term-months existing-loan-record)))
    )
      ;; Update loan record with approval details
      (map-set educational-loan-records
        { loan-identifier: loan-identifier }
        (merge existing-loan-record {
          approved-loan-amount: final-approved-amount,
          annual-interest-rate-basis-points: final-interest-rate,
          current-loan-status: "approved-pending-disbursement",
          loan-approval-block: (some stacks-block-height),
          calculated-monthly-payment: recalculated-monthly-payment
        })
      )
      
      (ok true)
    )
  )
)

;; Loan Fund Disbursement Process
;; Disburse approved loan funds to borrower account
(define-public (disburse-approved-loan-funds (loan-identifier uint))
  (let (
    (loan-record (unwrap! (get-educational-loan-details loan-identifier) ERR-LOAN-NOT-FOUND))
    (disbursement-amount (get approved-loan-amount loan-record))
    (loan-beneficiary (get primary-borrower loan-record))
  )
    ;; Administrative authorization
    (asserts! (is-eq tx-sender contract-administrator) ERR-UNAUTHORIZED-ACCESS)
    
    ;; Validate loan status for disbursement
    (asserts! (is-eq (get current-loan-status loan-record) "approved-pending-disbursement") ERR-LOAN-NOT-APPROVED-FOR-DISBURSEMENT)
    
    ;; Execute fund transfer to borrower
    (match (stx-transfer? disbursement-amount (as-contract tx-sender) loan-beneficiary)
      transfer-successful
      (begin
        ;; Update loan status to active
        (map-set educational-loan-records
          { loan-identifier: loan-identifier }
          (merge loan-record {
            current-loan-status: "active-repayment-required",
            funds-disbursement-block: (some stacks-block-height)
          })
        )
        
        ;; Update platform statistics
        (var-set total-active-loans (+ (var-get total-active-loans) u1))
        (var-set cumulative-disbursed-amount (+ (var-get cumulative-disbursed-amount) disbursement-amount))
        
        (ok true)
      )
      transfer-failed ERR-FUND-TRANSFER-FAILED
    )
  )
)

;; Loan Repayment Processing
;; Process borrower loan repayment with balance tracking
(define-public (process-loan-repayment (loan-identifier uint) (payment-amount uint))
  (let (
    (loan-record (unwrap! (get-educational-loan-details loan-identifier) ERR-LOAN-NOT-FOUND))
    (loan-holder (get primary-borrower loan-record))
    (current-outstanding-balance (get total-amount-repaid loan-record))
    (approved-loan-total (get approved-loan-amount loan-record))
    (remaining-loan-balance (- approved-loan-total current-outstanding-balance))
  )
    ;; Borrower authorization verification
    (asserts! (is-eq tx-sender loan-holder) ERR-UNAUTHORIZED-ACCESS)
    
    ;; Validate loan status for payments
    (asserts! (is-eq (get current-loan-status loan-record) "active-repayment-required") ERR-INVALID-LOAN-STATUS)
    
    ;; Validate payment parameters
    (asserts! (> payment-amount u0) ERR-INSUFFICIENT-PAYMENT-AMOUNT)
    (asserts! (<= payment-amount remaining-loan-balance) ERR-INSUFFICIENT-PAYMENT-AMOUNT)
    
    ;; Process payment transfer
    (match (stx-transfer? payment-amount tx-sender contract-administrator)
      payment-successful
      (let (
        (updated-repaid-amount (+ current-outstanding-balance payment-amount))
        (new-outstanding-balance (- approved-loan-total updated-repaid-amount))
        (updated-loan-status (if (is-eq new-outstanding-balance u0) "fully-repaid" "active-repayment-required"))
      )
        ;; Update loan repayment status
        (map-set educational-loan-records
          { loan-identifier: loan-identifier }
          (merge loan-record {
            total-amount-repaid: updated-repaid-amount,
            current-loan-status: updated-loan-status
          })
        )
        
        ;; Decrement active loans if fully repaid
        (if (is-eq updated-loan-status "fully-repaid")
            (var-set total-active-loans (- (var-get total-active-loans) u1))
            true
        )
        
        (ok {
          processed-payment-amount: payment-amount,
          remaining-outstanding-balance: new-outstanding-balance,
          loan-completely-satisfied: (is-eq new-outstanding-balance u0)
        })
      )
      payment-failed ERR-FUND-TRANSFER-FAILED
    )
  )
)

;; Administrative Default Management
;; Administrative function to declare loan in default status
(define-public (declare-loan-default (loan-identifier uint))
  (let (
    (loan-record (unwrap! (get-educational-loan-details loan-identifier) ERR-LOAN-NOT-FOUND))
  )
    (asserts! (is-eq tx-sender contract-administrator) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (is-eq (get current-loan-status loan-record) "active-repayment-required") ERR-INVALID-LOAN-STATUS)
    
    (map-set educational-loan-records
      { loan-identifier: loan-identifier }
      (merge loan-record { current-loan-status: "defaulted-collection-required" })
    )
    
    ;; Update active loan count
    (var-set total-active-loans (- (var-get total-active-loans) u1))
    
    (ok true)
  )
)

;; Educational Institution Management
;; Register approved educational institution for loan partnerships
(define-public (register-educational-institution 
  (institution-name (string-ascii 150)) 
  (maximum-loan-limit uint)
  (discount-rate uint))
  (begin
    (asserts! (is-eq tx-sender contract-administrator) ERR-UNAUTHORIZED-ACCESS)
    
    ;; Validate inputs upfront
    (asserts! (> (len institution-name) u0) ERR-INVALID-INSTITUTION-PARAMS)
    (asserts! (and (> maximum-loan-limit u0) (<= maximum-loan-limit maximum-institutional-loan-limit)) ERR-INVALID-INSTITUTION-PARAMS)
    (asserts! (<= discount-rate maximum-discount-rate) ERR-INVALID-INSTITUTION-PARAMS)
    
    (map-set approved-educational-institutions
      { institution-identifier: institution-name }
      {
        institution-approval-status: true,
        partnership-established-block: stacks-block-height,
        maximum-loan-limit: maximum-loan-limit,
        institution-discount-rate: discount-rate
      }
    )
    
    (ok true)
  )
)

;; Administrative Contract Management
;; Administrative control over contract operational status
(define-public (update-contract-operational-status (new-operational-status bool))
  (begin
    (asserts! (is-eq tx-sender contract-administrator) ERR-UNAUTHORIZED-ACCESS)
    (var-set contract-operational-status new-operational-status)
    (ok true)
  )
)

;; Emergency Fund Recovery
;; Emergency administrative withdrawal of contract funds
(define-public (emergency-fund-withdrawal (withdrawal-amount uint))
  (begin
    (asserts! (is-eq tx-sender contract-administrator) ERR-UNAUTHORIZED-ACCESS)
    
    ;; Validate withdrawal amount
    (asserts! (> withdrawal-amount u0) ERR-INVALID-WITHDRAWAL-AMOUNT)
    
    (match (stx-transfer? withdrawal-amount (as-contract tx-sender) contract-administrator)
      withdrawal-successful (ok true)
      withdrawal-failed ERR-FUND-TRANSFER-FAILED
    )
  )
)

;; COMPREHENSIVE REPORTING FUNCTIONS

;; Generate detailed loan report with all relevant information
(define-read-only (generate-comprehensive-loan-report (loan-identifier uint))
  (match (get-educational-loan-details loan-identifier)
    loan-record
    (ok {
      loan-identifier: loan-identifier,
      borrower-account: (get primary-borrower loan-record),
      requested-amount: (get requested-loan-amount loan-record),
      approved-amount: (get approved-loan-amount loan-record),
      current-status: (get current-loan-status loan-record),
      repaid-amount: (get total-amount-repaid loan-record),
      outstanding-balance: (- (get approved-loan-amount loan-record) (get total-amount-repaid loan-record)),
      monthly-payment-due: (get calculated-monthly-payment loan-record),
      educational-institution: (get educational-institution-name loan-record),
      academic-program: (get academic-program-title loan-record),
      interest-rate-percentage: (get annual-interest-rate-basis-points loan-record),
      loan-term-months: (get loan-term-months loan-record)
    })
    ERR-LOAN-NOT-FOUND
  )
)