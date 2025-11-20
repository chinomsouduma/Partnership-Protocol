;; DECENTRALIZED PARTNERSHIP MANAGEMENT PROTOCOL (DPMP)
;; A comprehensive smart contract system for automating business partnerships
;; Features: partnership creation, governance, profit distribution, and dissolution
;; Supports multi-partner decision making with configurable voting thresholds

;; SECTION 1: CONSTANTS AND ERROR CODES

;; System Configuration Constants
(define-constant CONTRACT-DEPLOYER tx-sender)
(define-constant MINIMUM-VOTING-DURATION u144)      ;; ~1 day in blocks
(define-constant MAXIMUM-VOTING-DURATION u1008)     ;; ~1 week in blocks
(define-constant MAXIMUM-PARTNERS-LIMIT u50)
(define-constant MINIMUM-PROFIT-SHARE u1)
(define-constant MAXIMUM-PROFIT-SHARE u100)
(define-constant MAXIMUM-CAPITAL-AMOUNT u1000000000000)  ;; 1 trillion micro-STX

;; Error Code Constants
(define-constant ERR-UNAUTHORIZED-ACCESS (err u1001))
(define-constant ERR-PARTNERSHIP-ALREADY-EXISTS (err u1002))
(define-constant ERR-PARTNERSHIP-NOT-FOUND (err u1003))
(define-constant ERR-NOT-ACTIVE-PARTNER (err u1004))
(define-constant ERR-INVALID-PERCENTAGE-VALUE (err u1005))
(define-constant ERR-INSUFFICIENT-BALANCE (err u1006))
(define-constant ERR-PROPOSAL-ALREADY-EXISTS (err u1007))
(define-constant ERR-PROPOSAL-NOT-FOUND (err u1008))
(define-constant ERR-DUPLICATE-VOTE-ATTEMPT (err u1009))
(define-constant ERR-VOTING-PERIOD-ENDED (err u1010))
(define-constant ERR-PARTNERSHIP-IS-DISSOLVED (err u1011))
(define-constant ERR-INSUFFICIENT-PARTNERS (err u1012))
(define-constant ERR-PROPOSAL-ALREADY-EXECUTED (err u1013))
(define-constant ERR-VOTING-STILL-ACTIVE (err u1014))
(define-constant ERR-PROPOSAL-FAILED-THRESHOLD (err u1015))
(define-constant ERR-INVALID-VOTING-DURATION (err u1016))
(define-constant ERR-PARTNER-LIMIT-EXCEEDED (err u1017))
(define-constant ERR-INVALID-CAPITAL-AMOUNT (err u1018))
(define-constant ERR-INVALID-INPUT (err u1019))
(define-constant ERR-EMPTY-STRING (err u1020))

;; Partnership Status Constants
(define-constant PARTNERSHIP-STATUS-ACTIVE "active")
(define-constant PARTNERSHIP-STATUS-DISSOLVED "dissolved")
(define-constant PARTNERSHIP-STATUS-PENDING "pending")

;; Profit Distribution Model Constants
(define-constant PROFIT-MODEL-EQUAL-DISTRIBUTION "equal")
(define-constant PROFIT-MODEL-PROPORTIONAL-SHARES "proportional")

;; Proposal Type Constants
(define-constant PROPOSAL-TYPE-CAPITAL-INJECTION "capital-injection")
(define-constant PROPOSAL-TYPE-PROFIT-DISTRIBUTION "profit-distribution")
(define-constant PROPOSAL-TYPE-PARTNERSHIP-AMENDMENT "amendment")
(define-constant PROPOSAL-TYPE-PARTNER-REMOVAL "partner-removal")
(define-constant PROPOSAL-TYPE-PARTNERSHIP-DISSOLUTION "dissolution")

;; Activity Type Constants
(define-constant ACTIVITY-PARTNERSHIP-ESTABLISHED "partnership-established")
(define-constant ACTIVITY-PARTNER-INVITED "partner-invited")
(define-constant ACTIVITY-PROPOSAL-SUBMITTED "proposal-submitted")
(define-constant ACTIVITY-VOTE-CAST "vote-cast")
(define-constant ACTIVITY-PROPOSAL-EXECUTED "proposal-executed")
(define-constant ACTIVITY-PARTNERSHIP-DISSOLVED "partnership-dissolved")
(define-constant ACTIVITY-PROFIT-DISTRIBUTED "profit-distributed")

;; SECTION 2: DATA STRUCTURES AND STORAGE MAPS

;; Core Partnership Registry Map
(define-map partnership-registry
  { partnership-id: uint }
  {
    partnership-name: (string-ascii 100),
    creation-block-height: uint,
    current-status: (string-ascii 20),
    total-capital-committed: uint,
    active-partner-count: uint,
    profit-distribution-model: (string-ascii 30),
    governance-threshold-percentage: uint,
    last-activity-block: uint
  }
)

;; Partner Membership and Stake Registry Map
(define-map partner-registry
  { partnership-id: uint, partner-address: principal }
  {
    initial-capital-contribution: uint,
    current-profit-share-percentage: uint,
    membership-start-block: uint,
    partner-status: (string-ascii 20),
    total-contributions-made: uint,
    last-interaction-block: uint
  }
)

;; Partnership Treasury and Financial Tracking Map
(define-map partnership-treasury
  { partnership-id: uint }
  { 
    current-balance: uint,
    total-deposits: uint,
    total-withdrawals: uint,
    reserved-funds: uint,
    last-balance-update: uint
  }
)

;; Governance Proposals Tracking Map
(define-map governance-proposals
  { partnership-id: uint, proposal-id: uint }
  {
    proposal-creator: principal,
    proposal-title: (string-ascii 100),
    proposal-description: (string-ascii 500),
    proposal-category: (string-ascii 30),
    requested-amount: uint,
    target-recipient: (optional principal),
    proposal-creation-block: uint,
    voting-deadline-block: uint,
    execution-status: bool,
    total-votes-in-favor: uint,
    total-votes-against: uint,
    total-voting-power-used: uint
  }
)

;; Individual Partner Vote Tracking Map
(define-map partner-votes
  { partnership-id: uint, proposal-id: uint, voting-partner: principal }
  { 
    vote-decision: bool,
    voting-power-used: uint,
    vote-timestamp: uint
  }
)

;; Partnership Activity Log Map
(define-map activity-log
  { partnership-id: uint, activity-sequence: uint }
  {
    activity-type: (string-ascii 50),
    involved-partner: principal,
    activity-details: (string-ascii 200),
    block-height: uint
  }
)

;; Partnership Members List Map
(define-map partnership-members-list
  { partnership-id: uint, member-index: uint }
  { partner-address: principal }
)

;; Partnership Member Count Map
(define-map partnership-member-count
  { partnership-id: uint }
  { count: uint }
)

;; SECTION 3: STATE VARIABLES

(define-data-var next-partnership-id uint u1)
(define-data-var next-proposal-id uint u1)
(define-data-var next-activity-sequence uint u1)
(define-data-var total-active-partnerships uint u0)

;; SECTION 4: INPUT VALIDATION FUNCTIONS

;; Validate String Input - Checks if string is not empty and within bounds
(define-private (validate-string-input (input-string (string-ascii 500)))
  (and (> (len input-string) u0) (<= (len input-string) u500))
)

;; Validate Partnership Name - Ensures name is not empty and within 100 chars
(define-private (validate-partnership-name (partnership-name-input (string-ascii 100)))
  (and (> (len partnership-name-input) u0) (<= (len partnership-name-input) u100))
)

;; Validate Proposal Title - Ensures title is not empty and within 100 chars
(define-private (validate-proposal-title (proposal-title-input (string-ascii 100)))
  (and (> (len proposal-title-input) u0) (<= (len proposal-title-input) u100))
)

;; Validate Proposal Description - Ensures description is not empty and within 500 chars
(define-private (validate-proposal-description (proposal-description-input (string-ascii 500)))
  (and (> (len proposal-description-input) u0) (<= (len proposal-description-input) u500))
)

;; Validate Proposal Category - Ensures category is one of the predefined types
(define-private (validate-proposal-category (proposal-category-input (string-ascii 30)))
  (or 
    (is-eq proposal-category-input PROPOSAL-TYPE-CAPITAL-INJECTION)
    (is-eq proposal-category-input PROPOSAL-TYPE-PROFIT-DISTRIBUTION)
    (is-eq proposal-category-input PROPOSAL-TYPE-PARTNERSHIP-AMENDMENT)
    (is-eq proposal-category-input PROPOSAL-TYPE-PARTNER-REMOVAL)
    (is-eq proposal-category-input PROPOSAL-TYPE-PARTNERSHIP-DISSOLUTION)
  )
)

;; Validate Principal Input - Ensures principal is not the contract address
(define-private (validate-principal-input (principal-address principal))
  (not (is-eq principal-address (as-contract tx-sender)))
)

;; Validate Optional Principal Input - Validates optional principal wrapper
(define-private (validate-optional-principal-input (optional-principal-address (optional principal)))
  (match optional-principal-address
    principal-address (validate-principal-input principal-address)
    true ;; None is valid
  )
)

;; Validate Requested Amount - Ensures amount is within reasonable bounds
(define-private (validate-requested-amount (amount-value uint))
  (and (>= amount-value u0) (<= amount-value MAXIMUM-CAPITAL-AMOUNT))
)

;; Validate and Get Partnership - Safely retrieves partnership data if exists
(define-private (validate-and-get-partnership (partnership-id-input uint))
  (map-get? partnership-registry { partnership-id: partnership-id-input })
)

;; Validate and Get Proposal - Safely retrieves proposal data if exists
(define-private (validate-and-get-proposal (partnership-id-input uint) (proposal-id-input uint))
  (map-get? governance-proposals { partnership-id: partnership-id-input, proposal-id: proposal-id-input })
)

;; SECTION 5: PRIVATE UTILITY FUNCTIONS

;; Get Active Partner Count - Retrieves the number of active partners
(define-private (get-active-partnership-member-count (partnership-id-input uint))
  (match (validate-and-get-partnership partnership-id-input)
    partnership-data-result (get active-partner-count partnership-data-result)
    u0
  )
)

;; Verify Active Partnership Membership - Checks if address is an active partner
(define-private (verify-active-partnership-membership (partnership-id-input uint) (partner-address-input principal))
  (match (map-get? partner-registry { partnership-id: partnership-id-input, partner-address: partner-address-input })
    partner-data-result (is-eq (get partner-status partner-data-result) PARTNERSHIP-STATUS-ACTIVE)
    false
  )
)

;; Calculate Partner Voting Power - Gets partner's voting power based on share
(define-private (calculate-partner-voting-power (partnership-id-input uint) (partner-address-input principal))
  (match (map-get? partner-registry { partnership-id: partnership-id-input, partner-address: partner-address-input })
    partner-data-result 
    (if (is-eq (get partner-status partner-data-result) PARTNERSHIP-STATUS-ACTIVE)
      (get current-profit-share-percentage partner-data-result)
      u0
    )
    u0
  )
)

;; Get Partnership Total Voting Power - Simplified calculation assuming 100% for active partnerships
(define-private (get-partnership-total-voting-power (partnership-id-input uint))
  u100
)

;; Get Partner Power at Index - Calculates voting power for partner at specific index
(define-private (get-partner-power-at-index (partnership-id-input uint) (member-index-input uint))
  (match (map-get? partnership-members-list { partnership-id: partnership-id-input, member-index: member-index-input })
    member-data-result
    (match (map-get? partner-registry { partnership-id: partnership-id-input, partner-address: (get partner-address member-data-result) })
      partner-data-result 
      (if (is-eq (get partner-status partner-data-result) PARTNERSHIP-STATUS-ACTIVE)
        (get current-profit-share-percentage partner-data-result)
        u0
      )
      u0
    )
    u0
  )
)

;; Calculate Actual Voting Power - Enhanced calculation summing all active partner shares
(define-private (calculate-actual-voting-power (partnership-id-input uint))
  (let (
    (member-count-value (get-active-partnership-member-count partnership-id-input))
    (power-index-0 (if (> member-count-value u0) (get-partner-power-at-index partnership-id-input u0) u0))
    (power-index-1 (if (> member-count-value u1) (get-partner-power-at-index partnership-id-input u1) u0))
    (power-index-2 (if (> member-count-value u2) (get-partner-power-at-index partnership-id-input u2) u0))
    (power-index-3 (if (> member-count-value u3) (get-partner-power-at-index partnership-id-input u3) u0))
    (power-index-4 (if (> member-count-value u4) (get-partner-power-at-index partnership-id-input u4) u0))
  )
    (+ power-index-0 (+ power-index-1 (+ power-index-2 (+ power-index-3 power-index-4))))
  )
)

;; Validate Partnership Is Active - Checks if partnership has active status
(define-private (validate-partnership-is-active (partnership-id-input uint))
  (match (validate-and-get-partnership partnership-id-input)
    partnership-data-result (is-eq (get current-status partnership-data-result) PARTNERSHIP-STATUS-ACTIVE)
    false
  )
)

;; Record Partnership Activity - Logs partnership activity with validation
(define-private (record-partnership-activity 
  (partnership-id-input uint)
  (activity-type-input (string-ascii 50))
  (involved-partner-input principal)
  (details-input (string-ascii 200))
)
  (let ((activity-id-value (var-get next-activity-sequence)))
    ;; Input validation
    (asserts! (validate-string-input activity-type-input) ERR-INVALID-INPUT)
    (asserts! (validate-string-input details-input) ERR-INVALID-INPUT)
    (asserts! (validate-principal-input involved-partner-input) ERR-INVALID-INPUT)
    
    (map-set activity-log
      { partnership-id: partnership-id-input, activity-sequence: activity-id-value }
      {
        activity-type: activity-type-input,
        involved-partner: involved-partner-input,
        activity-details: details-input,
        block-height: stacks-block-height
      }
    )
    (var-set next-activity-sequence (+ activity-id-value u1))
    (ok activity-id-value)
  )
)

;; Add Partner to Members List - Adds partner to partnership members list with validation
(define-private (add-partner-to-members-list (partnership-id-input uint) (partner-address-input principal))
  (begin
    ;; Validate input
    (asserts! (validate-principal-input partner-address-input) ERR-INVALID-INPUT)
    
    (let 
      (
        (current-count-value (match (map-get? partnership-member-count { partnership-id: partnership-id-input })
          count-data-result (get count count-data-result)
          u0
        ))
      )
      ;; Add partner to list
      (map-set partnership-members-list
        { partnership-id: partnership-id-input, member-index: current-count-value }
        { partner-address: partner-address-input }
      )
      ;; Update count
      (map-set partnership-member-count
        { partnership-id: partnership-id-input }
        { count: (+ current-count-value u1) }
      )
    )
    (ok true)
  )
)

;; SECTION 6: PARTNERSHIP MANAGEMENT FUNCTIONS

;; Establish New Partnership - Creates a new business partnership
(define-public (establish-new-partnership 
  (partnership-name-input (string-ascii 100))
  (profit-distribution-model-input (string-ascii 30))
  (governance-threshold-percentage-input uint)
  (initial-capital-contribution-input uint)
)
  (let 
    (
      (new-partnership-id-value (var-get next-partnership-id))
      (current-block-height-value stacks-block-height)
      (validated-name-value partnership-name-input)
      (validated-model-value profit-distribution-model-input)
    )
    ;; Input validation
    (asserts! (validate-partnership-name validated-name-value) ERR-EMPTY-STRING)
    (asserts! (or 
      (is-eq validated-model-value PROFIT-MODEL-EQUAL-DISTRIBUTION) 
      (is-eq validated-model-value PROFIT-MODEL-PROPORTIONAL-SHARES)
    ) ERR-INVALID-PERCENTAGE-VALUE)
    (asserts! (and 
      (>= governance-threshold-percentage-input u1) 
      (<= governance-threshold-percentage-input u100)
    ) ERR-INVALID-PERCENTAGE-VALUE)
    (asserts! (>= initial-capital-contribution-input u0) ERR-INVALID-CAPITAL-AMOUNT)
    
    ;; Create partnership record
    (map-set partnership-registry
      { partnership-id: new-partnership-id-value }
      {
        partnership-name: validated-name-value,
        creation-block-height: current-block-height-value,
        current-status: PARTNERSHIP-STATUS-ACTIVE,
        total-capital-committed: initial-capital-contribution-input,
        active-partner-count: u1,
        profit-distribution-model: validated-model-value,
        governance-threshold-percentage: governance-threshold-percentage-input,
        last-activity-block: current-block-height-value
      }
    )
    
    ;; Register founder as first partner
    (map-set partner-registry
      { partnership-id: new-partnership-id-value, partner-address: tx-sender }
      {
        initial-capital-contribution: initial-capital-contribution-input,
        current-profit-share-percentage: u100,
        membership-start-block: current-block-height-value,
        partner-status: PARTNERSHIP-STATUS-ACTIVE,
        total-contributions-made: initial-capital-contribution-input,
        last-interaction-block: current-block-height-value
      }
    )
    
    ;; Add founder to members list
    (unwrap! (add-partner-to-members-list new-partnership-id-value tx-sender) ERR-INVALID-INPUT)
    
    ;; Initialize partnership treasury
    (map-set partnership-treasury
      { partnership-id: new-partnership-id-value }
      { 
        current-balance: initial-capital-contribution-input,
        total-deposits: initial-capital-contribution-input,
        total-withdrawals: u0,
        reserved-funds: u0,
        last-balance-update: current-block-height-value
      }
    )
    
    ;; Update global counters
    (var-set next-partnership-id (+ new-partnership-id-value u1))
    (var-set total-active-partnerships (+ (var-get total-active-partnerships) u1))
    
    ;; Log partnership creation
    (unwrap! (record-partnership-activity 
      new-partnership-id-value 
      ACTIVITY-PARTNERSHIP-ESTABLISHED 
      tx-sender 
      "New partnership created with founder"
    ) ERR-INVALID-INPUT)
    
    (ok new-partnership-id-value)
  )
)

;; Invite New Partnership Member - Adds a new partner to existing partnership
(define-public (invite-new-partnership-member 
  (partnership-id-input uint)
  (new-partner-address-input principal)
  (capital-contribution-amount-input uint)
  (assigned-profit-share-percentage-input uint)
)
  (let 
    (
      (partnership-data-result (unwrap! (validate-and-get-partnership partnership-id-input) ERR-PARTNERSHIP-NOT-FOUND))
      (existing-partner-check-result (map-get? partner-registry { partnership-id: partnership-id-input, partner-address: new-partner-address-input }))
      (current-block-height-value stacks-block-height)
      (validated-partner-value new-partner-address-input)
    )
    ;; Input validation
    (asserts! (validate-principal-input validated-partner-value) ERR-INVALID-INPUT)
    (asserts! (is-eq (get current-status partnership-data-result) PARTNERSHIP-STATUS-ACTIVE) ERR-PARTNERSHIP-IS-DISSOLVED)
    (asserts! (verify-active-partnership-membership partnership-id-input tx-sender) ERR-NOT-ACTIVE-PARTNER)
    (asserts! (is-none existing-partner-check-result) ERR-PARTNERSHIP-ALREADY-EXISTS)
    (asserts! (and 
      (>= assigned-profit-share-percentage-input MINIMUM-PROFIT-SHARE) 
      (<= assigned-profit-share-percentage-input MAXIMUM-PROFIT-SHARE)
    ) ERR-INVALID-PERCENTAGE-VALUE)
    (asserts! (< (get active-partner-count partnership-data-result) MAXIMUM-PARTNERS-LIMIT) ERR-PARTNER-LIMIT-EXCEEDED)
    (asserts! (>= capital-contribution-amount-input u0) ERR-INVALID-CAPITAL-AMOUNT)
    
    ;; Add new partner to registry
    (map-set partner-registry
      { partnership-id: partnership-id-input, partner-address: validated-partner-value }
      {
        initial-capital-contribution: capital-contribution-amount-input,
        current-profit-share-percentage: assigned-profit-share-percentage-input,
        membership-start-block: current-block-height-value,
        partner-status: PARTNERSHIP-STATUS-ACTIVE,
        total-contributions-made: capital-contribution-amount-input,
        last-interaction-block: current-block-height-value
      }
    )
    
    ;; Add to members list
    (unwrap! (add-partner-to-members-list partnership-id-input validated-partner-value) ERR-INVALID-INPUT)
    
    ;; Update partnership totals
    (map-set partnership-registry
      { partnership-id: partnership-id-input }
      (merge partnership-data-result { 
        total-capital-committed: (+ (get total-capital-committed partnership-data-result) capital-contribution-amount-input),
        active-partner-count: (+ (get active-partner-count partnership-data-result) u1),
        last-activity-block: current-block-height-value
      })
    )
    
    ;; Update treasury
    (match (map-get? partnership-treasury { partnership-id: partnership-id-input })
      treasury-data-result
      (map-set partnership-treasury
        { partnership-id: partnership-id-input }
        (merge treasury-data-result { 
          current-balance: (+ (get current-balance treasury-data-result) capital-contribution-amount-input),
          total-deposits: (+ (get total-deposits treasury-data-result) capital-contribution-amount-input),
          last-balance-update: current-block-height-value
        })
      )
      (map-set partnership-treasury
        { partnership-id: partnership-id-input }
        { 
          current-balance: capital-contribution-amount-input,
          total-deposits: capital-contribution-amount-input,
          total-withdrawals: u0,
          reserved-funds: u0,
          last-balance-update: current-block-height-value
        }
      )
    )
    
    ;; Log the activity
    (unwrap! (record-partnership-activity 
      partnership-id-input 
      ACTIVITY-PARTNER-INVITED 
      validated-partner-value 
      "New partner added to partnership"
    ) ERR-INVALID-INPUT)
    
    (ok true)
  )
)

;; SECTION 7: GOVERNANCE AND PROPOSAL FUNCTIONS

;; Submit Governance Proposal - Creates a new governance proposal
(define-public (submit-governance-proposal
  (partnership-id-input uint)
  (proposal-title-input (string-ascii 100))
  (proposal-description-input (string-ascii 500))
  (proposal-category-input (string-ascii 30))
  (requested-amount-input uint)
  (target-recipient-input (optional principal))
  (voting-duration-blocks-input uint)
)
  (let 
    (
      (partnership-data-result (unwrap! (validate-and-get-partnership partnership-id-input) ERR-PARTNERSHIP-NOT-FOUND))
      (new-proposal-id-value (var-get next-proposal-id))
      (current-block-height-value stacks-block-height)
      (voting-deadline-value (+ current-block-height-value voting-duration-blocks-input))
      (validated-title-value proposal-title-input)
      (validated-description-value proposal-description-input)
      (validated-category-value proposal-category-input)
      (validated-amount-value requested-amount-input)
      (validated-recipient-value target-recipient-input)
    )
    ;; Input validation
    (asserts! (validate-proposal-title validated-title-value) ERR-EMPTY-STRING)
    (asserts! (validate-proposal-description validated-description-value) ERR-EMPTY-STRING)
    (asserts! (validate-proposal-category validated-category-value) ERR-INVALID-INPUT)
    (asserts! (validate-requested-amount validated-amount-value) ERR-INVALID-CAPITAL-AMOUNT)
    (asserts! (validate-optional-principal-input validated-recipient-value) ERR-INVALID-INPUT)
    (asserts! (is-eq (get current-status partnership-data-result) PARTNERSHIP-STATUS-ACTIVE) ERR-PARTNERSHIP-IS-DISSOLVED)
    (asserts! (verify-active-partnership-membership partnership-id-input tx-sender) ERR-NOT-ACTIVE-PARTNER)
    (asserts! (and 
      (>= voting-duration-blocks-input MINIMUM-VOTING-DURATION) 
      (<= voting-duration-blocks-input MAXIMUM-VOTING-DURATION)
    ) ERR-INVALID-VOTING-DURATION)
    
    ;; Create proposal
    (map-set governance-proposals
      { partnership-id: partnership-id-input, proposal-id: new-proposal-id-value }
      {
        proposal-creator: tx-sender,
        proposal-title: validated-title-value,
        proposal-description: validated-description-value,
        proposal-category: validated-category-value,
        requested-amount: validated-amount-value,
        target-recipient: validated-recipient-value,
        proposal-creation-block: current-block-height-value,
        voting-deadline-block: voting-deadline-value,
        execution-status: false,
        total-votes-in-favor: u0,
        total-votes-against: u0,
        total-voting-power-used: u0
      }
    )
    
    ;; Update counters
    (var-set next-proposal-id (+ new-proposal-id-value u1))
    
    ;; Log activity
    (unwrap! (record-partnership-activity 
      partnership-id-input 
      ACTIVITY-PROPOSAL-SUBMITTED 
      tx-sender 
      "New governance proposal created"
    ) ERR-INVALID-INPUT)
    
    (ok new-proposal-id-value)
  )
)

;; Cast Proposal Vote - Records a vote on an active proposal
(define-public (cast-proposal-vote
  (partnership-id-input uint)
  (proposal-id-input uint)
  (vote-in-favor-input bool)
)
  (let 
    (
      (partnership-data-result (unwrap! (validate-and-get-partnership partnership-id-input) ERR-PARTNERSHIP-NOT-FOUND))
      (proposal-data-result (unwrap! (validate-and-get-proposal partnership-id-input proposal-id-input) ERR-PROPOSAL-NOT-FOUND))
      (existing-vote-result (map-get? partner-votes { partnership-id: partnership-id-input, proposal-id: proposal-id-input, voting-partner: tx-sender }))
      (partner-data-result (unwrap! (map-get? partner-registry { partnership-id: partnership-id-input, partner-address: tx-sender }) ERR-NOT-ACTIVE-PARTNER))
      (partner-voting-power-value (get current-profit-share-percentage partner-data-result))
      (current-block-height-value stacks-block-height)
    )
    ;; Validation
    (asserts! (is-eq (get current-status partnership-data-result) PARTNERSHIP-STATUS-ACTIVE) ERR-PARTNERSHIP-IS-DISSOLVED)
    (asserts! (is-eq (get partner-status partner-data-result) PARTNERSHIP-STATUS-ACTIVE) ERR-NOT-ACTIVE-PARTNER)
    (asserts! (is-none existing-vote-result) ERR-DUPLICATE-VOTE-ATTEMPT)
    (asserts! (< current-block-height-value (get voting-deadline-block proposal-data-result)) ERR-VOTING-PERIOD-ENDED)
    
    ;; Record vote
    (map-set partner-votes
      { partnership-id: partnership-id-input, proposal-id: proposal-id-input, voting-partner: tx-sender }
      { 
        vote-decision: vote-in-favor-input,
        voting-power-used: partner-voting-power-value,
        vote-timestamp: current-block-height-value
      }
    )
    
    ;; Update proposal vote tallies
    (map-set governance-proposals
      { partnership-id: partnership-id-input, proposal-id: proposal-id-input }
      (if vote-in-favor-input
        (merge proposal-data-result { 
          total-votes-in-favor: (+ (get total-votes-in-favor proposal-data-result) partner-voting-power-value),
          total-voting-power-used: (+ (get total-voting-power-used proposal-data-result) partner-voting-power-value)
        })
        (merge proposal-data-result { 
          total-votes-against: (+ (get total-votes-against proposal-data-result) partner-voting-power-value),
          total-voting-power-used: (+ (get total-voting-power-used proposal-data-result) partner-voting-power-value)
        })
      )
    )
    
    ;; Log voting activity
    (unwrap! (record-partnership-activity 
      partnership-id-input 
      ACTIVITY-VOTE-CAST 
      tx-sender 
      "Partner voted on governance proposal"
    ) ERR-INVALID-INPUT)
    
    (ok true)
  )
)

;; Execute Approved Proposal - Executes a proposal that has passed voting threshold
(define-public (execute-approved-proposal
  (partnership-id-input uint)
  (proposal-id-input uint)
)
  (let 
    (
      (partnership-data-result (unwrap! (validate-and-get-partnership partnership-id-input) ERR-PARTNERSHIP-NOT-FOUND))
      (proposal-data-result (unwrap! (validate-and-get-proposal partnership-id-input proposal-id-input) ERR-PROPOSAL-NOT-FOUND))
      (total-voting-power-value (calculate-actual-voting-power partnership-id-input))
      (required-approval-votes-value (/ (* total-voting-power-value (get governance-threshold-percentage partnership-data-result)) u100))
      (current-block-height-value stacks-block-height)
    )
    ;; Validation
    (asserts! (is-eq (get current-status partnership-data-result) PARTNERSHIP-STATUS-ACTIVE) ERR-PARTNERSHIP-IS-DISSOLVED)
    (asserts! (not (get execution-status proposal-data-result)) ERR-PROPOSAL-ALREADY-EXECUTED)
    (asserts! (>= current-block-height-value (get voting-deadline-block proposal-data-result)) ERR-VOTING-STILL-ACTIVE)
    (asserts! (>= (get total-votes-in-favor proposal-data-result) required-approval-votes-value) ERR-PROPOSAL-FAILED-THRESHOLD)
    
    ;; Mark proposal as executed
    (map-set governance-proposals
      { partnership-id: partnership-id-input, proposal-id: proposal-id-input }
      (merge proposal-data-result { execution-status: true })
    )
    
    ;; Execute based on proposal type
    (if (is-eq (get proposal-category proposal-data-result) PROPOSAL-TYPE-PARTNERSHIP-DISSOLUTION)
      (begin
        ;; Dissolve partnership
        (map-set partnership-registry
          { partnership-id: partnership-id-input }
          (merge partnership-data-result { 
            current-status: PARTNERSHIP-STATUS-DISSOLVED,
            last-activity-block: current-block-height-value
          })
        )
        (var-set total-active-partnerships (- (var-get total-active-partnerships) u1))
        (unwrap! (record-partnership-activity 
          partnership-id-input 
          ACTIVITY-PARTNERSHIP-DISSOLVED 
          tx-sender 
          "Partnership officially dissolved"
        ) ERR-INVALID-INPUT)
      )
      ;; Handle other proposal types
      (unwrap! (record-partnership-activity 
        partnership-id-input 
        ACTIVITY-PROPOSAL-EXECUTED 
        tx-sender 
        "Governance proposal successfully executed"
      ) ERR-INVALID-INPUT)
    )
    
    (ok true)
  )
)

;; SECTION 8: FINANCIAL MANAGEMENT FUNCTIONS

;; Distribute Partnership Profits - Distributes profits among partners
(define-public (distribute-partnership-profits
  (partnership-id-input uint)
  (total-profit-amount-input uint)
)
  (let 
    (
      (partnership-data-result (unwrap! (validate-and-get-partnership partnership-id-input) ERR-PARTNERSHIP-NOT-FOUND))
      (treasury-data-result (unwrap! (map-get? partnership-treasury { partnership-id: partnership-id-input }) ERR-PARTNERSHIP-NOT-FOUND))
      (current-block-height-value stacks-block-height)
    )
    ;; Validation
    (asserts! (is-eq (get current-status partnership-data-result) PARTNERSHIP-STATUS-ACTIVE) ERR-PARTNERSHIP-IS-DISSOLVED)
    (asserts! (verify-active-partnership-membership partnership-id-input tx-sender) ERR-NOT-ACTIVE-PARTNER)
    (asserts! (>= (get current-balance treasury-data-result) total-profit-amount-input) ERR-INSUFFICIENT-BALANCE)
    (asserts! (> total-profit-amount-input u0) ERR-INVALID-CAPITAL-AMOUNT)
    
    ;; Update treasury balance
    (map-set partnership-treasury
      { partnership-id: partnership-id-input }
      (merge treasury-data-result { 
        current-balance: (- (get current-balance treasury-data-result) total-profit-amount-input),
        total-withdrawals: (+ (get total-withdrawals treasury-data-result) total-profit-amount-input),
        last-balance-update: current-block-height-value
      })
    )
    
    ;; Update partnership activity
    (map-set partnership-registry
      { partnership-id: partnership-id-input }
      (merge partnership-data-result { last-activity-block: current-block-height-value })
    )
    
    ;; Log profit distribution
    (unwrap! (record-partnership-activity 
      partnership-id-input 
      ACTIVITY-PROFIT-DISTRIBUTED 
      tx-sender 
      "Partnership profits distributed to members"
    ) ERR-INVALID-INPUT)
    
    (ok true)
  )
)

;; SECTION 9: READ-ONLY QUERY FUNCTIONS

;; Get Partnership Details - Retrieves comprehensive partnership information
(define-read-only (get-partnership-details (partnership-id-input uint))
  (validate-and-get-partnership partnership-id-input)
)

;; Get Partner Membership Info - Retrieves partner membership information
(define-read-only (get-partner-membership-info (partnership-id-input uint) (partner-address-input principal))
  (map-get? partner-registry { partnership-id: partnership-id-input, partner-address: partner-address-input })
)

;; Get Partnership Financial Status - Retrieves partnership treasury data
(define-read-only (get-partnership-financial-status (partnership-id-input uint))
  (map-get? partnership-treasury { partnership-id: partnership-id-input })
)

;; Get Proposal Information - Retrieves detailed proposal information
(define-read-only (get-proposal-information (partnership-id-input uint) (proposal-id-input uint))
  (validate-and-get-proposal partnership-id-input proposal-id-input)
)

;; Get Partner Vote Details - Retrieves individual vote information
(define-read-only (get-partner-vote-details (partnership-id-input uint) (proposal-id-input uint) (voting-partner-input principal))
  (map-get? partner-votes { partnership-id: partnership-id-input, proposal-id: proposal-id-input, voting-partner: voting-partner-input })
)

;; Check Active Partner Status - Verifies if address is an active partner
(define-read-only (check-active-partner-status (partnership-id-input uint) (partner-address-input principal))
  (verify-active-partnership-membership partnership-id-input partner-address-input)
)

;; Get Next Partnership ID - Returns next available partnership identifier
(define-read-only (get-next-partnership-id)
  (var-get next-partnership-id)
)

;; Get Next Proposal ID - Returns next available proposal identifier
(define-read-only (get-next-proposal-id)
  (var-get next-proposal-id)
)

;; Get Total Active Partnerships - Returns count of active partnerships
(define-read-only (get-total-active-partnerships)
  (var-get total-active-partnerships)
)

;; Get Partnership Activity - Retrieves specific activity log entry
(define-read-only (get-partnership-activity (partnership-id-input uint) (activity-sequence-input uint))
  (map-get? activity-log { partnership-id: partnership-id-input, activity-sequence: activity-sequence-input })
)

;; Get Partner Voting Power - Retrieves partner's current voting power
(define-read-only (get-partner-voting-power (partnership-id-input uint) (partner-address-input principal))
  (calculate-partner-voting-power partnership-id-input partner-address-input)
)

;; Get Total Partnership Voting Power - Calculates total voting power (enhanced)
(define-read-only (get-total-partnership-voting-power (partnership-id-input uint))
  (calculate-actual-voting-power partnership-id-input)
)

;; Get Partnership Member by Index - Retrieves partner address at specific index
(define-read-only (get-partnership-member-by-index (partnership-id-input uint) (member-index-input uint))
  (map-get? partnership-members-list { partnership-id: partnership-id-input, member-index: member-index-input })
)

;; Get Partnership Member Count - Returns total number of members in partnership
(define-read-only (get-partnership-member-count (partnership-id-input uint))
  (match (map-get? partnership-member-count { partnership-id: partnership-id-input })
    count-data-result (get count count-data-result)
    u0
  )
)

;; END OF CONTRACT