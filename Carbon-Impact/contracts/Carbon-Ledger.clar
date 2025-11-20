;; EcoCredit Protocol - Decentralized Carbon Offset & Land Restoration Token System
;; A blockchain-based ecosystem token that incentivizes environmental restoration
;; through verified carbon sequestration projects. Landowners and restoration
;; practitioners earn tokenized credits for measurable ecological impact including
;; reforestation, soil regeneration, wetland restoration, and biodiversity enhancement.
;; Features milestone-based verification, GPS-tracked project locations, and 
;; transferable carbon offset credits.

;; ERROR CONSTANTS
(define-constant ERROR-UNAUTHORIZED-ACCESS (err u100))
(define-constant ERROR-INVALID-PROJECT-OWNER (err u101))
(define-constant ERROR-INSUFFICIENT-TOKEN-BALANCE (err u102))
(define-constant ERROR-PROJECT-DOES-NOT-EXIST (err u103))
(define-constant ERROR-DUPLICATE-PROJECT-REGISTRATION (err u104))
(define-constant ERROR-INVALID-AMOUNT-SPECIFIED (err u105))
(define-constant ERROR-PROJECT-NOT-VERIFIED (err u106))
(define-constant ERROR-PROJECT-ALREADY-VERIFIED (err u107))
(define-constant ERROR-INVALID-GPS-COORDINATES (err u108))
(define-constant ERROR-TOKEN-TRANSFER-FAILED (err u109))
(define-constant ERROR-MILESTONE-DOES-NOT-EXIST (err u110))
(define-constant ERROR-MILESTONE-ALREADY-COMPLETED (err u111))
(define-constant ERROR-INVALID-VERIFIER-STATUS (err u112))
(define-constant ERROR-INVALID-PRINCIPAL (err u113))
(define-constant ERROR-INVALID-STRING-INPUT (err u114))

;; PROTOCOL CONFIGURATION CONSTANTS
(define-constant CONTRACT-DEPLOYER-ADDRESS tx-sender)
(define-constant ECOCREDIT-TOKEN-NAME "EcoCredit Restoration Token")
(define-constant ECOCREDIT-TOKEN-SYMBOL "ECRT")
(define-constant TOKEN-DECIMALS u6)
(define-constant GPS-LATITUDE-MINIMUM -90000000)
(define-constant GPS-LATITUDE-MAXIMUM 90000000)
(define-constant GPS-LONGITUDE-MINIMUM -180000000)
(define-constant GPS-LONGITUDE-MAXIMUM 180000000)

;; STATE VARIABLES
(define-data-var total-token-supply uint u0)
(define-data-var total-projects-registered uint u0)

;; DATA MAPS - TOKEN MANAGEMENT
(define-map token-balances-by-address principal uint)

(define-map transfer-allowances-map 
  {token-owner-address: principal, spender-address: principal} 
  uint
)

;; DATA MAPS - PROJECT MANAGEMENT
(define-map restoration-projects-registry
  uint
  {
    project-owner-address: principal,
    project-location-description: (string-utf8 256),
    restoration-area-in-hectares: uint,
    restoration-type-description: (string-ascii 64),
    is-verified-by-authority: bool,
    total-tokens-earned: uint,
    carbon-offset-tons-estimated: uint,
    location-gps-latitude: int,
    location-gps-longitude: int,
    block-height-at-registration: uint
  }
)

(define-map project-milestones-registry
  {project-id-reference: uint, milestone-sequence-number: uint}
  {
    milestone-description-text: (string-utf8 256),
    milestone-reward-tokens: uint,
    is-milestone-completed: bool,
    verifier-principal-address: (optional principal),
    block-height-at-completion: (optional uint)
  }
)

(define-map environmental-verifiers-registry principal bool)

;; PRIVATE HELPER FUNCTIONS - BALANCE OPERATIONS
(define-private (get-token-balance-for-address (wallet-principal principal))
  (default-to u0 (map-get? token-balances-by-address wallet-principal))
)

(define-private (get-transfer-allowance-amount 
    (owner-principal principal) 
    (spender-principal principal))
  (default-to u0 
    (map-get? transfer-allowances-map 
      {token-owner-address: owner-principal, spender-address: spender-principal}
    )
  )
)

;; PRIVATE HELPER FUNCTIONS - VALIDATION
(define-private (is-valid-gps-latitude (latitude-value int))
  (and 
    (>= latitude-value GPS-LATITUDE-MINIMUM) 
    (<= latitude-value GPS-LATITUDE-MAXIMUM)
  )
)

(define-private (is-valid-gps-longitude (longitude-value int))
  (and 
    (>= longitude-value GPS-LONGITUDE-MINIMUM) 
    (<= longitude-value GPS-LONGITUDE-MAXIMUM)
  )
)

(define-private (is-amount-greater-than-zero (amount-to-validate uint))
  (> amount-to-validate u0)
)

(define-private (is-caller-contract-deployer)
  (is-eq tx-sender CONTRACT-DEPLOYER-ADDRESS)
)

(define-private (is-address-authorized-verifier (address-to-check principal))
  (default-to false (map-get? environmental-verifiers-registry address-to-check))
)

(define-private (does-caller-have-verification-authority)
  (or 
    (is-caller-contract-deployer) 
    (is-address-authorized-verifier tx-sender)
  )
)

(define-private (is-valid-principal-address (principal-to-validate principal))
  (not (is-eq principal-to-validate CONTRACT-DEPLOYER-ADDRESS))
)

(define-private (is-string-not-empty (string-to-validate (string-utf8 256)))
  (> (len string-to-validate) u0)
)

(define-private (is-ascii-string-not-empty (string-to-validate (string-ascii 64)))
  (> (len string-to-validate) u0)
)

;; PUBLIC READ-ONLY FUNCTIONS - TOKEN INFORMATION
(define-read-only (get-token-name)
  (ok ECOCREDIT-TOKEN-NAME)
)

(define-read-only (get-token-symbol)
  (ok ECOCREDIT-TOKEN-SYMBOL)
)

(define-read-only (get-token-decimals)
  (ok TOKEN-DECIMALS)
)

(define-read-only (get-total-token-supply)
  (ok (var-get total-token-supply))
)

(define-read-only (get-balance-of-address (account-address principal))
  (ok (get-token-balance-for-address account-address))
)

(define-read-only (get-allowance-for-spender 
    (owner-address principal) 
    (spender-address principal))
  (ok (get-transfer-allowance-amount owner-address spender-address))
)

;; PUBLIC READ-ONLY FUNCTIONS - PROJECT INFORMATION
(define-read-only (get-project-details-by-id (project-id-number uint))
  (ok (map-get? restoration-projects-registry project-id-number))
)

(define-read-only (get-milestone-details-by-id 
    (project-id-number uint) 
    (milestone-number uint))
  (ok 
    (map-get? project-milestones-registry 
      {project-id-reference: project-id-number, milestone-sequence-number: milestone-number}
    )
  )
)

(define-read-only (is-address-verified-authority (address-to-check principal))
  (ok (is-address-authorized-verifier address-to-check))
)

(define-read-only (get-total-projects-count)
  (ok (var-get total-projects-registered))
)

;; PUBLIC FUNCTIONS - CORE TOKEN OPERATIONS
(define-public (transfer-tokens 
    (amount-to-transfer uint) 
    (sender-principal principal) 
    (recipient-principal principal) 
    (memo-buffer (optional (buff 34))))
  (let
    (
      (sender-current-balance (get-token-balance-for-address sender-principal))
      (recipient-current-balance (get-token-balance-for-address recipient-principal))
    )
    (asserts! (is-eq tx-sender sender-principal) ERROR-INVALID-PROJECT-OWNER)
    (asserts! (is-amount-greater-than-zero amount-to-transfer) ERROR-INVALID-AMOUNT-SPECIFIED)
    (asserts! (>= sender-current-balance amount-to-transfer) ERROR-INSUFFICIENT-TOKEN-BALANCE)
    (asserts! (not (is-eq recipient-principal sender-principal)) ERROR-INVALID-PRINCIPAL)
    
    (map-set token-balances-by-address 
      sender-principal 
      (- sender-current-balance amount-to-transfer)
    )
    (map-set token-balances-by-address 
      recipient-principal 
      (+ recipient-current-balance amount-to-transfer)
    )
    
    (print {
      event-type: "token-transfer-completed",
      from-address: sender-principal,
      to-address: recipient-principal,
      amount-transferred: amount-to-transfer,
      transaction-memo: memo-buffer,
      block-height: stacks-block-height
    })
    (ok true)
  )
)

(define-public (approve-token-allowance 
    (spender-principal principal) 
    (allowance-amount uint))
  (begin
    (asserts! (is-amount-greater-than-zero allowance-amount) ERROR-INVALID-AMOUNT-SPECIFIED)
    (asserts! (not (is-eq spender-principal tx-sender)) ERROR-INVALID-PRINCIPAL)
    
    (map-set transfer-allowances-map 
      {token-owner-address: tx-sender, spender-address: spender-principal} 
      allowance-amount
    )
    
    (print {
      event-type: "allowance-approved",
      owner-address: tx-sender,
      spender-address: spender-principal,
      approved-amount: allowance-amount,
      block-height: stacks-block-height
    })
    (ok true)
  )
)

(define-public (transfer-tokens-from 
    (amount-to-transfer uint) 
    (owner-principal principal) 
    (recipient-principal principal) 
    (memo-buffer (optional (buff 34))))
  (let
    (
      (current-allowance-amount (get-transfer-allowance-amount owner-principal tx-sender))
      (owner-balance (get-token-balance-for-address owner-principal))
      (recipient-balance (get-token-balance-for-address recipient-principal))
    )
    (asserts! (is-amount-greater-than-zero amount-to-transfer) ERROR-INVALID-AMOUNT-SPECIFIED)
    (asserts! (>= current-allowance-amount amount-to-transfer) ERROR-INSUFFICIENT-TOKEN-BALANCE)
    (asserts! (>= owner-balance amount-to-transfer) ERROR-INSUFFICIENT-TOKEN-BALANCE)
    (asserts! (not (is-eq recipient-principal owner-principal)) ERROR-INVALID-PRINCIPAL)
    
    (map-set transfer-allowances-map 
      {token-owner-address: owner-principal, spender-address: tx-sender} 
      (- current-allowance-amount amount-to-transfer)
    )
    (map-set token-balances-by-address 
      owner-principal 
      (- owner-balance amount-to-transfer)
    )
    (map-set token-balances-by-address 
      recipient-principal 
      (+ recipient-balance amount-to-transfer)
    )
    
    (print {
      event-type: "delegated-transfer-completed",
      token-owner: owner-principal,
      authorized-spender: tx-sender,
      final-recipient: recipient-principal,
      amount-transferred: amount-to-transfer,
      transaction-memo: memo-buffer,
      block-height: stacks-block-height
    })
    (ok true)
  )
)

;; PUBLIC FUNCTIONS - PROJECT REGISTRATION & MANAGEMENT
(define-public (register-new-restoration-project
    (location-description (string-utf8 256))
    (area-in-hectares uint)
    (restoration-type (string-ascii 64))
    (gps-latitude-coordinate int)
    (gps-longitude-coordinate int)
  )
  (let
    (
      (next-project-id (+ (var-get total-projects-registered) u1))
    )
    (asserts! (is-amount-greater-than-zero area-in-hectares) ERROR-INVALID-AMOUNT-SPECIFIED)
    (asserts! (is-valid-gps-latitude gps-latitude-coordinate) ERROR-INVALID-GPS-COORDINATES)
    (asserts! (is-valid-gps-longitude gps-longitude-coordinate) ERROR-INVALID-GPS-COORDINATES)
    (asserts! (is-string-not-empty location-description) ERROR-INVALID-STRING-INPUT)
    (asserts! (is-ascii-string-not-empty restoration-type) ERROR-INVALID-STRING-INPUT)
    
    (map-set restoration-projects-registry next-project-id {
      project-owner-address: tx-sender,
      project-location-description: location-description,
      restoration-area-in-hectares: area-in-hectares,
      restoration-type-description: restoration-type,
      is-verified-by-authority: false,
      total-tokens-earned: u0,
      carbon-offset-tons-estimated: u0,
      location-gps-latitude: gps-latitude-coordinate,
      location-gps-longitude: gps-longitude-coordinate,
      block-height-at-registration: stacks-block-height
    })
    
    (var-set total-projects-registered next-project-id)
    
    (print {
      event-type: "restoration-project-registered",
      project-id: next-project-id,
      owner-address: tx-sender,
      location: location-description,
      area-hectares: area-in-hectares,
      restoration-type: restoration-type,
      block-height: stacks-block-height
    })
    (ok next-project-id)
  )
)

(define-public (verify-project-and-set-carbon-offset 
    (project-id-number uint) 
    (estimated-carbon-tons uint))
  (let
    (
      (project-details (unwrap! 
        (map-get? restoration-projects-registry project-id-number) 
        ERROR-PROJECT-DOES-NOT-EXIST
      ))
    )
    (asserts! (does-caller-have-verification-authority) ERROR-UNAUTHORIZED-ACCESS)
    (asserts! (is-eq (get is-verified-by-authority project-details) false) ERROR-PROJECT-ALREADY-VERIFIED)
    (asserts! (is-amount-greater-than-zero estimated-carbon-tons) ERROR-INVALID-AMOUNT-SPECIFIED)
    
    (map-set restoration-projects-registry project-id-number 
      (merge project-details {
        is-verified-by-authority: true,
        carbon-offset-tons-estimated: estimated-carbon-tons
      })
    )
    
    (print {
      event-type: "project-verification-completed",
      project-id: project-id-number,
      verifier-address: tx-sender,
      carbon-offset-tons: estimated-carbon-tons,
      block-height: stacks-block-height
    })
    (ok true)
  )
)

;; PUBLIC FUNCTIONS - TOKEN MINTING
(define-public (mint-tokens-for-project 
    (project-id-number uint) 
    (tokens-to-mint uint))
  (let
    (
      (project-details (unwrap! 
        (map-get? restoration-projects-registry project-id-number) 
        ERROR-PROJECT-DOES-NOT-EXIST
      ))
      (project-owner (get project-owner-address project-details))
      (owner-current-balance (get-token-balance-for-address project-owner))
      (project-current-rewards (get total-tokens-earned project-details))
    )
    (asserts! (is-caller-contract-deployer) ERROR-UNAUTHORIZED-ACCESS)
    (asserts! (get is-verified-by-authority project-details) ERROR-PROJECT-NOT-VERIFIED)
    (asserts! (is-amount-greater-than-zero tokens-to-mint) ERROR-INVALID-AMOUNT-SPECIFIED)
    
    (map-set token-balances-by-address 
      project-owner 
      (+ owner-current-balance tokens-to-mint)
    )
    (var-set total-token-supply 
      (+ (var-get total-token-supply) tokens-to-mint)
    )
    
    (map-set restoration-projects-registry project-id-number 
      (merge project-details {
        total-tokens-earned: (+ project-current-rewards tokens-to-mint)
      })
    )
    
    (print {
      event-type: "tokens-minted-for-verified-project",
      project-id: project-id-number,
      beneficiary-address: project-owner,
      tokens-minted: tokens-to-mint,
      new-total-supply: (var-get total-token-supply),
      block-height: stacks-block-height
    })
    (ok true)
  )
)

;; PUBLIC FUNCTIONS - MILESTONE MANAGEMENT
(define-public (create-milestone-for-project
    (project-id-number uint)
    (milestone-number uint)
    (description-text (string-utf8 256))
    (reward-token-amount uint)
  )
  (let
    (
      (project-details (unwrap! 
        (map-get? restoration-projects-registry project-id-number) 
        ERROR-PROJECT-DOES-NOT-EXIST
      ))
    )
    (asserts! (is-eq tx-sender (get project-owner-address project-details)) ERROR-INVALID-PROJECT-OWNER)
    (asserts! (is-amount-greater-than-zero reward-token-amount) ERROR-INVALID-AMOUNT-SPECIFIED)
    (asserts! (> milestone-number u0) ERROR-INVALID-AMOUNT-SPECIFIED)
    (asserts! (is-string-not-empty description-text) ERROR-INVALID-STRING-INPUT)
    
    (map-set project-milestones-registry 
      {project-id-reference: project-id-number, milestone-sequence-number: milestone-number} 
      {
        milestone-description-text: description-text,
        milestone-reward-tokens: reward-token-amount,
        is-milestone-completed: false,
        verifier-principal-address: none,
        block-height-at-completion: none
      }
    )
    
    (print {
      event-type: "milestone-created-for-project",
      project-id: project-id-number,
      milestone-id: milestone-number,
      reward-tokens: reward-token-amount,
      block-height: stacks-block-height
    })
    (ok true)
  )
)

(define-public (verify-and-complete-milestone 
    (project-id-number uint) 
    (milestone-number uint))
  (let
    (
      (project-details (unwrap! 
        (map-get? restoration-projects-registry project-id-number) 
        ERROR-PROJECT-DOES-NOT-EXIST
      ))
      (milestone-details (unwrap! 
        (map-get? project-milestones-registry 
          {project-id-reference: project-id-number, milestone-sequence-number: milestone-number}
        ) 
        ERROR-MILESTONE-DOES-NOT-EXIST
      ))
    )
    (asserts! (does-caller-have-verification-authority) ERROR-UNAUTHORIZED-ACCESS)
    (asserts! (is-eq (get is-milestone-completed milestone-details) false) ERROR-MILESTONE-ALREADY-COMPLETED)
    (asserts! (get is-verified-by-authority project-details) ERROR-PROJECT-NOT-VERIFIED)
    (asserts! (> milestone-number u0) ERROR-INVALID-AMOUNT-SPECIFIED)
    
    (map-set project-milestones-registry 
      {project-id-reference: project-id-number, milestone-sequence-number: milestone-number}
      (merge milestone-details {
        is-milestone-completed: true,
        verifier-principal-address: (some tx-sender),
        block-height-at-completion: (some stacks-block-height)
      })
    )
    
    (try! (mint-tokens-for-project 
      project-id-number 
      (get milestone-reward-tokens milestone-details)
    ))
    
    (print {
      event-type: "milestone-verified-tokens-awarded",
      project-id: project-id-number,
      milestone-id: milestone-number,
      verifier-address: tx-sender,
      tokens-awarded: (get milestone-reward-tokens milestone-details),
      block-height: stacks-block-height
    })
    (ok true)
  )
)

;; PUBLIC FUNCTIONS - VERIFIER ADMINISTRATION
(define-public (add-authorized-verifier (verifier-address principal))
  (begin
    (asserts! (is-caller-contract-deployer) ERROR-UNAUTHORIZED-ACCESS)
    (asserts! (not (is-eq verifier-address CONTRACT-DEPLOYER-ADDRESS)) ERROR-INVALID-PRINCIPAL)
    
    (map-set environmental-verifiers-registry verifier-address true)
    
    (print {
      event-type: "verifier-authorization-granted",
      verifier-address: verifier-address,
      authorized-by: tx-sender,
      block-height: stacks-block-height
    })
    (ok true)
  )
)

(define-public (remove-authorized-verifier (verifier-address principal))
  (begin
    (asserts! (is-caller-contract-deployer) ERROR-UNAUTHORIZED-ACCESS)
    (asserts! 
      (is-some (map-get? environmental-verifiers-registry verifier-address)) 
      ERROR-INVALID-VERIFIER-STATUS
    )
    
    (map-set environmental-verifiers-registry verifier-address false)
    
    (print {
      event-type: "verifier-authorization-revoked",
      verifier-address: verifier-address,
      revoked-by: tx-sender,
      block-height: stacks-block-height
    })
    (ok true)
  )
)