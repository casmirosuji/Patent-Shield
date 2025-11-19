;; Decentralized IP Protection Registry Smart Contract
;; A comprehensive blockchain-based intellectual property management system

;; ERROR CONSTANTS
(define-constant ERR-UNAUTHORIZED-ACCESS (err u100))
(define-constant ERR-INTELLECTUAL-PROPERTY-NOT-FOUND (err u101))
(define-constant ERR-INTELLECTUAL-PROPERTY-ALREADY-EXISTS (err u102))
(define-constant ERR-INVALID-INPUT-PARAMETERS (err u103))
(define-constant ERR-INSUFFICIENT-PAYMENT-AMOUNT (err u104))
(define-constant ERR-INTELLECTUAL-PROPERTY-EXPIRED (err u105))
(define-constant ERR-INVALID-LICENSE-TERMS (err u106))
(define-constant ERR-PAYMENT-TRANSFER-FAILED (err u107))
(define-constant ERR-INTELLECTUAL-PROPERTY-SUSPENDED (err u108))
(define-constant ERR-DUPLICATE-REGISTRATION-ATTEMPT (err u109))

;; CONTRACT CONFIGURATION CONSTANTS

(define-constant CONTRACT-ADMINISTRATOR tx-sender)
(define-constant INTELLECTUAL-PROPERTY-REGISTRATION-FEE u1000000) ;; 1 STX in microSTX
(define-constant MINIMUM-LICENSE-DURATION u1000) ;; ~1 week in blocks
(define-constant MAXIMUM-ROYALTY-PERCENTAGE u10000) ;; 100% in basis points
(define-constant RENEWAL-FEE-DISCOUNT-RATE u2) ;; 50% discount for renewals

;; INTELLECTUAL PROPERTY TYPE CONSTANTS

(define-constant INTELLECTUAL-PROPERTY-TYPE-PATENT u1)
(define-constant INTELLECTUAL-PROPERTY-TYPE-TRADEMARK u2)
(define-constant INTELLECTUAL-PROPERTY-TYPE-COPYRIGHT u3)
(define-constant INTELLECTUAL-PROPERTY-TYPE-TRADE-SECRET u4)

;; INTELLECTUAL PROPERTY STATUS CONSTANTS

(define-constant INTELLECTUAL-PROPERTY-STATUS-ACTIVE u1)
(define-constant INTELLECTUAL-PROPERTY-STATUS-EXPIRED u2)
(define-constant INTELLECTUAL-PROPERTY-STATUS-SUSPENDED u3)
(define-constant INTELLECTUAL-PROPERTY-STATUS-PENDING u4)

;; LICENSE TYPE CONSTANTS

(define-constant LICENSE-TYPE-EXCLUSIVE u1)
(define-constant LICENSE-TYPE-NON-EXCLUSIVE u2)

;; EXPIRATION DURATION CONSTANTS (in blocks)

(define-constant PATENT-EXPIRATION-DURATION u1051200) ;; ~20 years
(define-constant TRADEMARK-EXPIRATION-DURATION u525600) ;; ~10 years
(define-constant COPYRIGHT-EXPIRATION-DURATION u3679200) ;; ~70 years
(define-constant TRADE-SECRET-EXPIRATION-DURATION u99999999) ;; Indefinite

;; CONTRACT STATE VARIABLES
(define-data-var next-intellectual-property-identifier uint u1)
(define-data-var total-contract-balance uint u0)
(define-data-var total-registered-intellectual-properties uint u0)
(define-data-var contract-is-paused bool false)
(define-data-var next-transfer-sequence-number uint u1)

;; CORE DATA STRUCTURES
;; Primary intellectual property registry
(define-map intellectual-property-registry
  { intellectual-property-id: uint }
  {
    current-owner: principal,
    intellectual-property-type: uint,
    intellectual-property-title: (string-ascii 256),
    intellectual-property-description: (string-ascii 1024),
    creation-block-height: uint,
    expiration-block-height: uint,
    current-status: uint,
    registration-block-height: uint,
    content-hash: (buff 32),
    last-updated-block: uint
  }
)

;; Ownership transfer history tracking
(define-map intellectual-property-ownership-history
  { intellectual-property-id: uint, transfer-sequence-number: uint }
  {
    previous-owner-address: principal,
    new-owner-address: principal,
    transfer-block-height: uint,
    transfer-identifier: uint
  }
)

;; License management system
(define-map intellectual-property-license-registry
  { intellectual-property-id: uint, licensee-address: principal }
  {
    license-type-classification: uint,
    license-start-block-height: uint,
    license-end-block-height: uint,
    royalty-rate-basis-points: uint,
    license-is-currently-active: bool,
    license-creation-block: uint
  }
)

;; Owner intellectual property count tracking
(define-map principal-intellectual-property-count
  { owner-address: principal }
  { total-intellectual-properties-owned: uint }
)

;; Renewal history tracking
(define-map intellectual-property-renewal-records
  { intellectual-property-id: uint, renewal-sequence-number: uint }
  {
    renewal-block-height: uint,
    new-expiration-block-height: uint,
    renewal-fee-amount: uint,
    renewal-processed-by: principal
  }
)

;; Content hash uniqueness tracking
(define-map content-hash-registry
  { content-hash: (buff 32) }
  { intellectual-property-id: uint, registered-by: principal }
)

;; READ-ONLY QUERY FUNCTIONS
;; Retrieve complete details of a specific intellectual property
(define-read-only (get-intellectual-property-details (ip-id uint))
  (map-get? intellectual-property-registry { intellectual-property-id: ip-id })
)

;; Get the current owner of a specific intellectual property
(define-read-only (get-intellectual-property-current-owner (ip-id uint))
  (match (map-get? intellectual-property-registry { intellectual-property-id: ip-id })
    ip-data (ok (get current-owner ip-data))
    ERR-INTELLECTUAL-PROPERTY-NOT-FOUND
  )
)

;; Get the next available intellectual property identifier
(define-read-only (get-next-intellectual-property-identifier)
  (var-get next-intellectual-property-identifier)
)

;; Get the total balance held by the contract
(define-read-only (get-total-contract-balance)
  (var-get total-contract-balance)
)

;; Get the total number of intellectual properties owned by a principal
(define-read-only (get-principal-intellectual-property-count (owner-principal principal))
  (default-to u0 (get total-intellectual-properties-owned 
    (map-get? principal-intellectual-property-count { owner-address: owner-principal })))
)

;; Get license details for a specific intellectual property and licensee
(define-read-only (get-intellectual-property-license-details (ip-id uint) (licensee-principal principal))
  (map-get? intellectual-property-license-registry 
    { intellectual-property-id: ip-id, licensee-address: licensee-principal })
)

;; Check if an intellectual property is currently active and not expired
(define-read-only (check-intellectual-property-is-currently-active (ip-id uint))
  (match (map-get? intellectual-property-registry { intellectual-property-id: ip-id })
    ip-data (and 
              (is-eq (get current-status ip-data) INTELLECTUAL-PROPERTY-STATUS-ACTIVE)
              (> (get expiration-block-height ip-data) stacks-block-height)
            )
    false
  )
)

;; Calculate the renewal fee for a specific intellectual property
(define-read-only (calculate-intellectual-property-renewal-fee (ip-id uint))
  (match (map-get? intellectual-property-registry { intellectual-property-id: ip-id })
    ip-data (ok (/ INTELLECTUAL-PROPERTY-REGISTRATION-FEE RENEWAL-FEE-DISCOUNT-RATE))
    ERR-INTELLECTUAL-PROPERTY-NOT-FOUND
  )
)

;; Get ownership transfer history for a specific intellectual property
(define-read-only (get-intellectual-property-ownership-history (ip-id uint) (transfer-seq-num uint))
  (map-get? intellectual-property-ownership-history 
    { intellectual-property-id: ip-id, transfer-sequence-number: transfer-seq-num })
)

;; Get the total number of registered intellectual properties
(define-read-only (get-total-registered-intellectual-properties)
  (var-get total-registered-intellectual-properties)
)

;; Check if a content hash is already registered
(define-read-only (check-content-hash-uniqueness (hash-value (buff 32)))
  (is-some (map-get? content-hash-registry { content-hash: hash-value }))
)

;; Check if the contract is currently paused
(define-read-only (get-contract-pause-status)
  (var-get contract-is-paused)
)

;; INTERNAL UTILITY FUNCTIONS
;; Update the intellectual property count for a principal
(define-private (update-principal-intellectual-property-count (owner-principal principal) (should-increment bool))
  (let ((current-count (get-principal-intellectual-property-count owner-principal)))
    (if should-increment
      (map-set principal-intellectual-property-count 
        { owner-address: owner-principal }
        { total-intellectual-properties-owned: (+ current-count u1) })
      (map-set principal-intellectual-property-count 
        { owner-address: owner-principal }
        { total-intellectual-properties-owned: (if (> current-count u0) (- current-count u1) u0) })
    )
  )
)

;; Validate that the intellectual property type is supported
(define-private (validate-intellectual-property-type (ip-type uint))
  (or (is-eq ip-type INTELLECTUAL-PROPERTY-TYPE-PATENT)
      (is-eq ip-type INTELLECTUAL-PROPERTY-TYPE-TRADEMARK)
      (is-eq ip-type INTELLECTUAL-PROPERTY-TYPE-COPYRIGHT)
      (is-eq ip-type INTELLECTUAL-PROPERTY-TYPE-TRADE-SECRET))
)

;; Calculate expiration date based on intellectual property type
(define-private (calculate-intellectual-property-expiration-date (ip-type uint))
  (if (is-eq ip-type INTELLECTUAL-PROPERTY-TYPE-PATENT)
    (+ stacks-block-height PATENT-EXPIRATION-DURATION)
    (if (is-eq ip-type INTELLECTUAL-PROPERTY-TYPE-TRADEMARK)
      (+ stacks-block-height TRADEMARK-EXPIRATION-DURATION)
      (if (is-eq ip-type INTELLECTUAL-PROPERTY-TYPE-COPYRIGHT)
        (+ stacks-block-height COPYRIGHT-EXPIRATION-DURATION)
        (if (is-eq ip-type INTELLECTUAL-PROPERTY-TYPE-TRADE-SECRET)
          (+ stacks-block-height TRADE-SECRET-EXPIRATION-DURATION)
          u0
        )
      )
    )
  )
)

;; Validate license parameters
(define-private (validate-license-parameters (license-type uint) (duration uint) (royalty-rate uint))
  (and
    (or (is-eq license-type LICENSE-TYPE-EXCLUSIVE) (is-eq license-type LICENSE-TYPE-NON-EXCLUSIVE))
    (>= duration MINIMUM-LICENSE-DURATION)
    (<= royalty-rate MAXIMUM-ROYALTY-PERCENTAGE)
  )
)

;; Record ownership transfer in history
(define-private (record-ownership-transfer-history 
  (ip-id uint) 
  (previous-owner principal) 
  (new-owner principal)
  (transfer-seq-num uint))
  (map-set intellectual-property-ownership-history
    { intellectual-property-id: ip-id, transfer-sequence-number: transfer-seq-num }
    {
      previous-owner-address: previous-owner,
      new-owner-address: new-owner,
      transfer-block-height: stacks-block-height,
      transfer-identifier: transfer-seq-num
    }
  )
)

;; Validate intellectual property ID parameter
(define-private (validate-intellectual-property-id (ip-id uint))
  (and (> ip-id u0) 
       (< ip-id (var-get next-intellectual-property-identifier)))
)

;; Validate principal parameter (not contract address)
(define-private (validate-principal-parameter (principal-param principal))
  (not (is-eq principal-param (as-contract tx-sender)))
)

;; CORE BUSINESS LOGIC FUNCTIONS
;; Register a new intellectual property with the registry
(define-public (register-new-intellectual-property 
  (ip-type uint)
  (ip-title (string-ascii 256))
  (ip-description (string-ascii 1024))
  (hash-value (buff 32))
)
  (let (
    (new-ip-id (var-get next-intellectual-property-identifier))
    (calculated-expiration-block (calculate-intellectual-property-expiration-date ip-type))
  )
    ;; Input validation
    (asserts! (not (var-get contract-is-paused)) ERR-INTELLECTUAL-PROPERTY-SUSPENDED)
    (asserts! (validate-intellectual-property-type ip-type) ERR-INVALID-INPUT-PARAMETERS)
    (asserts! (> (len ip-title) u0) ERR-INVALID-INPUT-PARAMETERS)
    (asserts! (> (len ip-description) u0) ERR-INVALID-INPUT-PARAMETERS)
    (asserts! (> calculated-expiration-block stacks-block-height) ERR-INVALID-INPUT-PARAMETERS)
    (asserts! (not (check-content-hash-uniqueness hash-value)) ERR-DUPLICATE-REGISTRATION-ATTEMPT)
    
    ;; Process payment
    (try! (stx-transfer? INTELLECTUAL-PROPERTY-REGISTRATION-FEE tx-sender (as-contract tx-sender)))
    (var-set total-contract-balance 
      (+ (var-get total-contract-balance) INTELLECTUAL-PROPERTY-REGISTRATION-FEE))
    
    ;; Register intellectual property
    (map-set intellectual-property-registry 
      { intellectual-property-id: new-ip-id }
      {
        current-owner: tx-sender,
        intellectual-property-type: ip-type,
        intellectual-property-title: ip-title,
        intellectual-property-description: ip-description,
        creation-block-height: stacks-block-height,
        expiration-block-height: calculated-expiration-block,
        current-status: INTELLECTUAL-PROPERTY-STATUS-ACTIVE,
        registration-block-height: stacks-block-height,
        content-hash: hash-value,
        last-updated-block: stacks-block-height
      }
    )
    
    ;; Register content hash
    (map-set content-hash-registry
      { content-hash: hash-value }
      { intellectual-property-id: new-ip-id, registered-by: tx-sender }
    )
    
    ;; Update counters and state
    (update-principal-intellectual-property-count tx-sender true)
    (var-set next-intellectual-property-identifier (+ new-ip-id u1))
    (var-set total-registered-intellectual-properties 
      (+ (var-get total-registered-intellectual-properties) u1))
    
    ;; Emit registration event
    (print {
      event-type: "intellectual-property-registered",
      intellectual-property-id: new-ip-id,
      owner-address: tx-sender,
      intellectual-property-type: ip-type,
      intellectual-property-title: ip-title,
      registration-block: stacks-block-height
    })
    
    (ok new-ip-id)
  )
)

;; Transfer ownership of an intellectual property to a new owner
(define-public (transfer-intellectual-property-ownership 
  (ip-id uint) 
  (new-owner-principal principal)
)
  (let (
    (ip-data (unwrap! (map-get? intellectual-property-registry 
      { intellectual-property-id: ip-id }) ERR-INTELLECTUAL-PROPERTY-NOT-FOUND))
    (current-owner-principal (get current-owner ip-data))
    (transfer-seq-num (var-get next-transfer-sequence-number))
  )
    ;; Authorization and validation
    (asserts! (not (var-get contract-is-paused)) ERR-INTELLECTUAL-PROPERTY-SUSPENDED)
    (asserts! (validate-intellectual-property-id ip-id) ERR-INVALID-INPUT-PARAMETERS)
    (asserts! (validate-principal-parameter new-owner-principal) ERR-INVALID-INPUT-PARAMETERS)
    (asserts! (is-eq tx-sender current-owner-principal) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (not (is-eq tx-sender new-owner-principal)) ERR-INVALID-INPUT-PARAMETERS)
    (asserts! (check-intellectual-property-is-currently-active ip-id) ERR-INTELLECTUAL-PROPERTY-EXPIRED)
    
    ;; Update intellectual property ownership
    (map-set intellectual-property-registry 
      { intellectual-property-id: ip-id }
      (merge ip-data { 
        current-owner: new-owner-principal,
        last-updated-block: stacks-block-height
      })
    )
    
    ;; Record transfer history
    (record-ownership-transfer-history 
      ip-id 
      current-owner-principal 
      new-owner-principal 
      transfer-seq-num)
    
    ;; Update counters
    (update-principal-intellectual-property-count current-owner-principal false)
    (update-principal-intellectual-property-count new-owner-principal true)
    (var-set next-transfer-sequence-number (+ transfer-seq-num u1))
    
    ;; Emit transfer event
    (print {
      event-type: "intellectual-property-ownership-transferred",
      intellectual-property-id: ip-id,
      previous-owner-address: current-owner-principal,
      new-owner-address: new-owner-principal,
      transfer-block: stacks-block-height
    })
    
    (ok true)
  )
)

;; Grant a license for an intellectual property
(define-public (grant-intellectual-property-license 
  (ip-id uint)
  (licensee-principal principal)
  (license-type uint)
  (license-duration uint)
  (royalty-rate-basis-points uint)
)
  (let (
    (ip-data (unwrap! (map-get? intellectual-property-registry 
      { intellectual-property-id: ip-id }) ERR-INTELLECTUAL-PROPERTY-NOT-FOUND))
    (owner-principal (get current-owner ip-data))
    (validated-ip-id ip-id)
    (validated-licensee-principal licensee-principal)
  )
    ;; Authorization and validation
    (asserts! (not (var-get contract-is-paused)) ERR-INTELLECTUAL-PROPERTY-SUSPENDED)
    (asserts! (validate-intellectual-property-id validated-ip-id) ERR-INVALID-INPUT-PARAMETERS)
    (asserts! (validate-principal-parameter validated-licensee-principal) ERR-INVALID-INPUT-PARAMETERS)
    (asserts! (is-eq tx-sender owner-principal) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (not (is-eq tx-sender validated-licensee-principal)) ERR-INVALID-INPUT-PARAMETERS)
    (asserts! (check-intellectual-property-is-currently-active validated-ip-id) ERR-INTELLECTUAL-PROPERTY-EXPIRED)
    (asserts! (validate-license-parameters license-type license-duration royalty-rate-basis-points) ERR-INVALID-LICENSE-TERMS)
    
    ;; Grant license
    (map-set intellectual-property-license-registry
      { intellectual-property-id: validated-ip-id, licensee-address: validated-licensee-principal }
      {
        license-type-classification: license-type,
        license-start-block-height: stacks-block-height,
        license-end-block-height: (+ stacks-block-height license-duration),
        royalty-rate-basis-points: royalty-rate-basis-points,
        license-is-currently-active: true,
        license-creation-block: stacks-block-height
      }
    )
    
    ;; Emit license event
    (print {
      event-type: "intellectual-property-license-granted",
      intellectual-property-id: validated-ip-id,
      owner-address: owner-principal,
      licensee-address: validated-licensee-principal,
      license-type: license-type,
      royalty-rate: royalty-rate-basis-points,
      license-duration: license-duration
    })
    
    (ok true)
  )
)

;; Revoke a previously granted license
(define-public (revoke-intellectual-property-license 
  (ip-id uint) 
  (licensee-principal principal)
)
  (let (
    (ip-data (unwrap! (map-get? intellectual-property-registry 
      { intellectual-property-id: ip-id }) ERR-INTELLECTUAL-PROPERTY-NOT-FOUND))
    (owner-principal (get current-owner ip-data))
    (validated-ip-id ip-id)
    (validated-licensee-principal licensee-principal)
    (license-data (unwrap! (map-get? intellectual-property-license-registry 
      { intellectual-property-id: validated-ip-id, licensee-address: validated-licensee-principal }) ERR-INVALID-LICENSE-TERMS))
  )
    ;; Authorization and validation
    (asserts! (not (var-get contract-is-paused)) ERR-INTELLECTUAL-PROPERTY-SUSPENDED)
    (asserts! (validate-intellectual-property-id validated-ip-id) ERR-INVALID-INPUT-PARAMETERS)
    (asserts! (validate-principal-parameter validated-licensee-principal) ERR-INVALID-INPUT-PARAMETERS)
    (asserts! (is-eq tx-sender owner-principal) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (get license-is-currently-active license-data) ERR-INVALID-LICENSE-TERMS)
    
    ;; Revoke license
    (map-set intellectual-property-license-registry
      { intellectual-property-id: validated-ip-id, licensee-address: validated-licensee-principal }
      (merge license-data { license-is-currently-active: false })
    )
    
    ;; Emit revocation event
    (print {
      event-type: "intellectual-property-license-revoked",
      intellectual-property-id: validated-ip-id,
      owner-address: owner-principal,
      licensee-address: validated-licensee-principal,
      revocation-block: stacks-block-height
    })
    
    (ok true)
  )
)

;; Renew an intellectual property registration
(define-public (renew-intellectual-property-registration (ip-id uint))
  (let (
    (validated-ip-id ip-id)
    (ip-data (unwrap! (map-get? intellectual-property-registry 
      { intellectual-property-id: validated-ip-id }) ERR-INTELLECTUAL-PROPERTY-NOT-FOUND))
    (owner-principal (get current-owner ip-data))
    (renewal-fee-amount (unwrap! (calculate-intellectual-property-renewal-fee validated-ip-id) ERR-INTELLECTUAL-PROPERTY-NOT-FOUND))
    (validated-renewal-fee renewal-fee-amount)
    (new-expiration-block (calculate-intellectual-property-expiration-date (get intellectual-property-type ip-data)))
    (renewal-seq-num (get-principal-intellectual-property-count owner-principal))
  )
    ;; Authorization and validation
    (asserts! (not (var-get contract-is-paused)) ERR-INTELLECTUAL-PROPERTY-SUSPENDED)
    (asserts! (validate-intellectual-property-id validated-ip-id) ERR-INVALID-INPUT-PARAMETERS)
    (asserts! (is-eq tx-sender owner-principal) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (is-eq (get current-status ip-data) INTELLECTUAL-PROPERTY-STATUS-ACTIVE) ERR-INTELLECTUAL-PROPERTY-EXPIRED)
    
    ;; Process renewal payment
    (try! (stx-transfer? validated-renewal-fee tx-sender (as-contract tx-sender)))
    (var-set total-contract-balance 
      (+ (var-get total-contract-balance) validated-renewal-fee))
    
    ;; Update intellectual property expiration
    (map-set intellectual-property-registry 
      { intellectual-property-id: validated-ip-id }
      (merge ip-data { 
        expiration-block-height: new-expiration-block,
        last-updated-block: stacks-block-height
      })
    )
    
    ;; Record renewal history
    (map-set intellectual-property-renewal-records
      { intellectual-property-id: validated-ip-id, renewal-sequence-number: renewal-seq-num }
      {
        renewal-block-height: stacks-block-height,
        new-expiration-block-height: new-expiration-block,
        renewal-fee-amount: validated-renewal-fee,
        renewal-processed-by: tx-sender
      }
    )
    
    ;; Emit renewal event
    (print {
      event-type: "intellectual-property-renewed",
      intellectual-property-id: validated-ip-id,
      owner-address: owner-principal,
      new-expiration-block: new-expiration-block,
      renewal-fee: validated-renewal-fee
    })
    
    (ok true)
  )
)

;; ADMINISTRATIVE FUNCTIONS
;; Update the status of an intellectual property (admin only)
(define-public (update-intellectual-property-status 
  (ip-id uint) 
  (new-status uint)
)
  (let (
    (validated-ip-id ip-id)
    (ip-data (unwrap! (map-get? intellectual-property-registry 
      { intellectual-property-id: validated-ip-id }) ERR-INTELLECTUAL-PROPERTY-NOT-FOUND))
  )
    (asserts! (is-eq tx-sender CONTRACT-ADMINISTRATOR) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (validate-intellectual-property-id validated-ip-id) ERR-INVALID-INPUT-PARAMETERS)
    (asserts! (or (is-eq new-status INTELLECTUAL-PROPERTY-STATUS-ACTIVE) 
                  (is-eq new-status INTELLECTUAL-PROPERTY-STATUS-EXPIRED) 
                  (is-eq new-status INTELLECTUAL-PROPERTY-STATUS-SUSPENDED)
                  (is-eq new-status INTELLECTUAL-PROPERTY-STATUS-PENDING)) ERR-INVALID-INPUT-PARAMETERS)
    
    ;; Update status
    (map-set intellectual-property-registry 
      { intellectual-property-id: validated-ip-id }
      (merge ip-data { 
        current-status: new-status,
        last-updated-block: stacks-block-height
      })
    )
    
    ;; Emit status update event
    (print {
      event-type: "intellectual-property-status-updated",
      intellectual-property-id: validated-ip-id,
      new-status: new-status,
      updated-by: tx-sender
    })
    
    (ok true)
  )
)

;; Withdraw accumulated fees from the contract (admin only)
(define-public (withdraw-contract-fees (withdrawal-amount uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-ADMINISTRATOR) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (> withdrawal-amount u0) ERR-INVALID-INPUT-PARAMETERS)
    (asserts! (<= withdrawal-amount (var-get total-contract-balance)) ERR-INSUFFICIENT-PAYMENT-AMOUNT)
    
    (try! (as-contract (stx-transfer? withdrawal-amount tx-sender CONTRACT-ADMINISTRATOR)))
    (var-set total-contract-balance 
      (- (var-get total-contract-balance) withdrawal-amount))
    
    (print {
      event-type: "contract-fees-withdrawn",
      amount: withdrawal-amount,
      withdrawn-by: tx-sender
    })
    
    (ok true)
  )
)

;; Toggle the contract pause status (admin only)
(define-public (toggle-contract-pause-status)
  (let ((current-pause-status (var-get contract-is-paused)))
    (asserts! (is-eq tx-sender CONTRACT-ADMINISTRATOR) ERR-UNAUTHORIZED-ACCESS)
    
    (var-set contract-is-paused (not current-pause-status))
    
    (print {
      event-type: "contract-pause-status-changed",
      new-pause-status: (not current-pause-status),
      changed-by: tx-sender
    })
    
    (ok (not current-pause-status))
  )
)

;; Emergency suspend an intellectual property (admin only)
(define-public (emergency-suspend-intellectual-property (ip-id uint))
  (let (
    (validated-ip-id ip-id)
    (ip-data (unwrap! (map-get? intellectual-property-registry 
      { intellectual-property-id: validated-ip-id }) ERR-INTELLECTUAL-PROPERTY-NOT-FOUND))
  )
    (asserts! (is-eq tx-sender CONTRACT-ADMINISTRATOR) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (validate-intellectual-property-id validated-ip-id) ERR-INVALID-INPUT-PARAMETERS)
    
    (map-set intellectual-property-registry 
      { intellectual-property-id: validated-ip-id }
      (merge ip-data { 
        current-status: INTELLECTUAL-PROPERTY-STATUS-SUSPENDED,
        last-updated-block: stacks-block-height
      })
    )
    
    (print {
      event-type: "intellectual-property-emergency-suspended",
      intellectual-property-id: validated-ip-id,
      suspended-by: tx-sender
    })
    
    (ok true)
  )
)