;; Decentralized Supplier Registry DAO (DSR-DAO) Smart Contract
;; A blockchain-based governance system for managing, verifying, and maintaining 
;; a trusted registry of suppliers through decentralized voting mechanisms.
;; Members can propose suppliers for verification, vote on proposals, and maintain
;; quality standards through collaborative governance.

;; CONSTANTS & ERROR DEFINITIONS
;; Contract governance
(define-constant contract-deployer tx-sender)

;; Error constants - validation and authorization
(define-constant ERR-UNAUTHORIZED-ACCESS (err u100))
(define-constant ERR-SUPPLIER-NOT-FOUND (err u101))
(define-constant ERR-SUPPLIER-ALREADY-EXISTS (err u102))
(define-constant ERR-INVALID-SUPPLIER-DATA (err u103))
(define-constant ERR-MEMBER-NOT-REGISTERED (err u104))
(define-constant ERR-MEMBER-ALREADY-EXISTS (err u105))
(define-constant ERR-INSUFFICIENT-VOTING-TOKENS (err u106))

;; Error constants - proposal management
(define-constant ERR-PROPOSAL-NOT-FOUND (err u200))
(define-constant ERR-PROPOSAL-ALREADY-VOTED (err u201))
(define-constant ERR-PROPOSAL-VOTING-ENDED (err u202))
(define-constant ERR-PROPOSAL-NOT-ACTIVE (err u203))
(define-constant ERR-PROPOSAL-ALREADY-EXECUTED (err u204))
(define-constant ERR-PROPOSAL-QUORUM-NOT-REACHED (err u205))

;; Error constants - parameter validation
(define-constant ERR-INVALID-RATING-VALUE (err u300))
(define-constant ERR-INVALID-STRING-LENGTH (err u301))
(define-constant ERR-INVALID-VOTING-POWER (err u302))
(define-constant ERR-INVALID-PROPOSAL-TYPE (err u303))
(define-constant ERR-INVALID-PRINCIPAL (err u304))

;; Governance parameters
(define-constant proposal-voting-duration u144) ;; ~24 hours (assuming 10-minute blocks)
(define-constant minimum-quorum-percentage u51) ;; 51% participation required
(define-constant minimum-voting-power-required u100) ;; Base voting power to participate
(define-constant maximum-supplier-rating u100) ;; Rating scale 1-100
(define-constant minimum-supplier-rating u1)
(define-constant initial-member-reputation u100)
(define-constant founder-voting-power u1000)

;; String length constraints
(define-constant max-supplier-name-length u50)
(define-constant max-category-name-length u30)
(define-constant max-proposal-description-length u500)
(define-constant max-proposal-type-length u20)

;; DATA STORAGE STRUCTURES
;; Global state variables
(define-data-var next-proposal-identifier uint u1)
(define-data-var dao-treasury-balance uint u0)
(define-data-var total-registered-members uint u1) ;; Start with 1 (deployer)

;; Supplier registry with comprehensive metadata
(define-map supplier-registry
    principal ;; supplier-address
    {
        business-name: (string-ascii 50),
        industry-category: (string-ascii 30),
        verification-status: bool,
        quality-rating: uint,
        registration-block: uint,
        last-updated-block: uint,
        total-rating-votes: uint
    }
)

;; DAO membership with governance rights
(define-map dao-membership-registry
    principal ;; member-address  
    {
        governance-tokens: uint,
        reputation-score: uint,
        registration-timestamp: uint,
        proposals-created: uint,
        votes-cast: uint,
        member-status: bool
    }
)

;; Governance proposal system
(define-map governance-proposals
    uint ;; proposal-identifier
    {
        proposal-creator: principal,
        action-type: (string-ascii 20),
        target-supplier-address: principal,
        proposed-supplier-info: {
            business-name: (string-ascii 50),
            industry-category: (string-ascii 30)
        },
        proposal-description: (string-ascii 500),
        supporting-votes: uint,
        opposing-votes: uint,
        voting-start-block: uint,
        voting-end-block: uint,
        execution-status: bool,
        approval-status: bool,
        total-participants: uint
    }
)

;; Individual vote tracking
(define-map member-vote-records
    {proposal-id: uint, voter-address: principal}
    {
        vote-decision: bool,
        voting-power-used: uint,
        vote-timestamp: uint
    }
)

;; UTILITY FUNCTIONS
;; Validate that a principal is not a zero address or invalid
(define-private (is-valid-principal (address principal))
    (not (is-eq address 'SP000000000000000000002Q6VF78))
)

;; READ-ONLY QUERY FUNCTIONS
(define-read-only (get-supplier-information (supplier-address principal))
    (map-get? supplier-registry supplier-address)
)

(define-read-only (get-member-profile (member-address principal))
    (map-get? dao-membership-registry member-address)
)

(define-read-only (get-proposal-details (proposal-identifier uint))
    (map-get? governance-proposals proposal-identifier)
)

(define-read-only (get-member-vote-record (proposal-identifier uint) (voter-address principal))
    (map-get? member-vote-records {proposal-id: proposal-identifier, voter-address: voter-address})
)

(define-read-only (get-current-proposal-counter)
    (var-get next-proposal-identifier)
)

(define-read-only (get-dao-treasury-amount)
    (var-get dao-treasury-balance)
)

(define-read-only (get-total-member-count)
    (var-get total-registered-members)
)

(define-read-only (check-supplier-verification-status (supplier-address principal))
    (match (map-get? supplier-registry supplier-address)
        supplier-info (get verification-status supplier-info)
        false
    )
)

(define-read-only (check-dao-membership-status (member-address principal))
    (match (map-get? dao-membership-registry member-address)
        member-info (get member-status member-info)
        false
    )
)

(define-read-only (calculate-required-quorum)
    (let ((total-members (var-get total-registered-members)))
        (/ (* total-members minimum-quorum-percentage) u100)
    )
)

(define-read-only (check-proposal-voting-eligibility (member-address principal))
    (match (map-get? dao-membership-registry member-address)
        member-data 
            (and 
                (get member-status member-data)
                (>= (get governance-tokens member-data) minimum-voting-power-required)
            )
        false
    )
)

(define-read-only (calculate-member-voting-power (member-address principal))
    (match (map-get? dao-membership-registry member-address)
        member-data (get governance-tokens member-data)
        u0
    )
)

;; MEMBERSHIP MANAGEMENT FUNCTIONS
(define-public (register-as-dao-member (initial-governance-tokens uint))
    (let ((registration-block stacks-block-height))
        ;; Validate input parameters
        (asserts! (> initial-governance-tokens u0) ERR-INVALID-VOTING-POWER)
        (asserts! (is-valid-principal tx-sender) ERR-INVALID-PRINCIPAL)
        (asserts! (is-none (map-get? dao-membership-registry tx-sender)) ERR-MEMBER-ALREADY-EXISTS)
        
        ;; Create membership record
        (map-set dao-membership-registry tx-sender {
            governance-tokens: initial-governance-tokens,
            reputation-score: initial-member-reputation,
            registration-timestamp: registration-block,
            proposals-created: u0,
            votes-cast: u0,
            member-status: true
        })
        
        ;; Update member counter
        (var-set total-registered-members (+ (var-get total-registered-members) u1))
        
        (ok true)
    )
)

(define-public (enhance-voting-power (additional-tokens uint))
    (let ((current-member-data (unwrap! (map-get? dao-membership-registry tx-sender) ERR-MEMBER-NOT-REGISTERED)))
        ;; Validate enhancement request
        (asserts! (> additional-tokens u0) ERR-INVALID-VOTING-POWER)
        (asserts! (is-valid-principal tx-sender) ERR-INVALID-PRINCIPAL)
        (asserts! (get member-status current-member-data) ERR-UNAUTHORIZED-ACCESS)
        
        ;; Update governance tokens
        (map-set dao-membership-registry tx-sender 
            (merge current-member-data {
                governance-tokens: (+ (get governance-tokens current-member-data) additional-tokens)
            })
        )
        
        (ok true)
    )
)

;; PROPOSAL CREATION FUNCTIONS  
(define-public (create-supplier-addition-proposal 
    (target-supplier-address principal)
    (business-name (string-ascii 50))
    (industry-category (string-ascii 30))
    (proposal-rationale (string-ascii 500)))
    (let (
        (proposer-profile (unwrap! (map-get? dao-membership-registry tx-sender) ERR-MEMBER-NOT-REGISTERED))
        (new-proposal-id (var-get next-proposal-identifier))
        (voting-start stacks-block-height)
        (voting-deadline (+ voting-start proposal-voting-duration))
    )
        ;; Validate proposer eligibility
        (asserts! (is-valid-principal tx-sender) ERR-INVALID-PRINCIPAL)
        (asserts! (is-valid-principal target-supplier-address) ERR-INVALID-PRINCIPAL)
        (asserts! (get member-status proposer-profile) ERR-UNAUTHORIZED-ACCESS)
        (asserts! (>= (get governance-tokens proposer-profile) minimum-voting-power-required) ERR-INSUFFICIENT-VOTING-TOKENS)
        
        ;; Validate proposal parameters
        (asserts! (is-none (map-get? supplier-registry target-supplier-address)) ERR-SUPPLIER-ALREADY-EXISTS)
        (asserts! (> (len business-name) u0) ERR-INVALID-STRING-LENGTH)
        (asserts! (<= (len business-name) max-supplier-name-length) ERR-INVALID-STRING-LENGTH)
        (asserts! (> (len industry-category) u0) ERR-INVALID-STRING-LENGTH)
        (asserts! (<= (len industry-category) max-category-name-length) ERR-INVALID-STRING-LENGTH)
        (asserts! (<= (len proposal-rationale) max-proposal-description-length) ERR-INVALID-STRING-LENGTH)
        
        ;; Create proposal record
        (map-set governance-proposals new-proposal-id {
            proposal-creator: tx-sender,
            action-type: "add-supplier",
            target-supplier-address: target-supplier-address,
            proposed-supplier-info: {
                business-name: business-name,
                industry-category: industry-category
            },
            proposal-description: proposal-rationale,
            supporting-votes: u0,
            opposing-votes: u0,
            voting-start-block: voting-start,
            voting-end-block: voting-deadline,
            execution-status: false,
            approval-status: false,
            total-participants: u0
        })
        
        ;; Update proposer statistics
        (map-set dao-membership-registry tx-sender 
            (merge proposer-profile {
                proposals-created: (+ (get proposals-created proposer-profile) u1)
            })
        )
        
        ;; Increment proposal counter
        (var-set next-proposal-identifier (+ new-proposal-id u1))
        
        (ok new-proposal-id)
    )
)

(define-public (create-supplier-removal-proposal 
    (target-supplier-address principal)
    (removal-justification (string-ascii 500)))
    (let (
        (proposer-profile (unwrap! (map-get? dao-membership-registry tx-sender) ERR-MEMBER-NOT-REGISTERED))
        (new-proposal-id (var-get next-proposal-identifier))
        (voting-start stacks-block-height)
        (voting-deadline (+ voting-start proposal-voting-duration))
    )
        ;; Validate proposer eligibility  
        (asserts! (is-valid-principal tx-sender) ERR-INVALID-PRINCIPAL)
        (asserts! (is-valid-principal target-supplier-address) ERR-INVALID-PRINCIPAL)
        (asserts! (get member-status proposer-profile) ERR-UNAUTHORIZED-ACCESS)
        (asserts! (>= (get governance-tokens proposer-profile) minimum-voting-power-required) ERR-INSUFFICIENT-VOTING-TOKENS)
        
        ;; Validate removal target exists
        (asserts! (is-some (map-get? supplier-registry target-supplier-address)) ERR-SUPPLIER-NOT-FOUND)
        (asserts! (<= (len removal-justification) max-proposal-description-length) ERR-INVALID-STRING-LENGTH)
        
        ;; Create removal proposal
        (map-set governance-proposals new-proposal-id {
            proposal-creator: tx-sender,
            action-type: "remove-supplier",
            target-supplier-address: target-supplier-address,
            proposed-supplier-info: {
                business-name: "",
                industry-category: ""
            },
            proposal-description: removal-justification,
            supporting-votes: u0,
            opposing-votes: u0,
            voting-start-block: voting-start,
            voting-end-block: voting-deadline,
            execution-status: false,
            approval-status: false,
            total-participants: u0
        })
        
        ;; Update proposer statistics
        (map-set dao-membership-registry tx-sender 
            (merge proposer-profile {
                proposals-created: (+ (get proposals-created proposer-profile) u1)
            })
        )
        
        ;; Increment proposal counter
        (var-set next-proposal-identifier (+ new-proposal-id u1))
        
        (ok new-proposal-id)
    )
)

;; VOTING MECHANISM FUNCTIONS
(define-public (cast-governance-vote (proposal-identifier uint) (vote-support bool))
    (let (
        (proposal-data (unwrap! (map-get? governance-proposals proposal-identifier) ERR-PROPOSAL-NOT-FOUND))
        (voter-profile (unwrap! (map-get? dao-membership-registry tx-sender) ERR-MEMBER-NOT-REGISTERED))
        (voter-power (get governance-tokens voter-profile))
        (current-block stacks-block-height)
    )
        ;; Validate voting eligibility and timing
        (asserts! (is-valid-principal tx-sender) ERR-INVALID-PRINCIPAL)
        (asserts! (get member-status voter-profile) ERR-UNAUTHORIZED-ACCESS)
        (asserts! (>= voter-power minimum-voting-power-required) ERR-INSUFFICIENT-VOTING-TOKENS)
        (asserts! (>= current-block (get voting-start-block proposal-data)) ERR-PROPOSAL-NOT-ACTIVE)
        (asserts! (<= current-block (get voting-end-block proposal-data)) ERR-PROPOSAL-VOTING-ENDED)
        
        ;; Prevent double voting
        (asserts! (is-none (map-get? member-vote-records 
            {proposal-id: proposal-identifier, voter-address: tx-sender})) ERR-PROPOSAL-ALREADY-VOTED)
        
        ;; Record individual vote
        (map-set member-vote-records 
            {proposal-id: proposal-identifier, voter-address: tx-sender}
            {
                vote-decision: vote-support,
                voting-power-used: voter-power,
                vote-timestamp: current-block
            }
        )
        
        ;; Update proposal vote tallies
        (if vote-support
            (map-set governance-proposals proposal-identifier 
                (merge proposal-data {
                    supporting-votes: (+ (get supporting-votes proposal-data) voter-power),
                    total-participants: (+ (get total-participants proposal-data) u1)
                })
            )
            (map-set governance-proposals proposal-identifier 
                (merge proposal-data {
                    opposing-votes: (+ (get opposing-votes proposal-data) voter-power),
                    total-participants: (+ (get total-participants proposal-data) u1)
                })
            )
        )
        
        ;; Update voter statistics
        (map-set dao-membership-registry tx-sender 
            (merge voter-profile {
                votes-cast: (+ (get votes-cast voter-profile) u1)
            })
        )
        
        (ok true)
    )
)

;; PROPOSAL EXECUTION FUNCTIONS
(define-public (execute-governance-proposal (proposal-identifier uint))
    (let (
        (proposal-data (unwrap! (map-get? governance-proposals proposal-identifier) ERR-PROPOSAL-NOT-FOUND))
        (total-votes (+ (get supporting-votes proposal-data) (get opposing-votes proposal-data)))
        (required-quorum (calculate-required-quorum))
        (proposal-passed (> (get supporting-votes proposal-data) (get opposing-votes proposal-data)))
    )
        ;; Validate execution conditions
        (asserts! (> stacks-block-height (get voting-end-block proposal-data)) ERR-PROPOSAL-NOT-ACTIVE)
        (asserts! (not (get execution-status proposal-data)) ERR-PROPOSAL-ALREADY-EXECUTED)
        (asserts! (>= (get total-participants proposal-data) required-quorum) ERR-PROPOSAL-QUORUM-NOT-REACHED)
        
        ;; Mark proposal as executed
        (map-set governance-proposals proposal-identifier 
            (merge proposal-data {
                execution-status: true,
                approval-status: proposal-passed
            })
        )
        
        ;; Execute proposal action if approved
        (if (and proposal-passed (is-eq (get action-type proposal-data) "add-supplier"))
            (begin
                (try! (execute-supplier-addition proposal-data))
                (ok proposal-passed)
            )
            (if (and proposal-passed (is-eq (get action-type proposal-data) "remove-supplier"))
                (begin
                    (try! (execute-supplier-removal proposal-data))
                    (ok proposal-passed)
                )
                (ok proposal-passed)
            )
        )
    )
)

(define-private (execute-supplier-addition (proposal-data {proposal-creator: principal, action-type: (string-ascii 20), target-supplier-address: principal, proposed-supplier-info: {business-name: (string-ascii 50), industry-category: (string-ascii 30)}, proposal-description: (string-ascii 500), supporting-votes: uint, opposing-votes: uint, voting-start-block: uint, voting-end-block: uint, execution-status: bool, approval-status: bool, total-participants: uint}))
    (let (
        (supplier-info (get proposed-supplier-info proposal-data))
        (target-address (get target-supplier-address proposal-data))
    )
        ;; Validate the target address before using it
        (asserts! (is-valid-principal target-address) ERR-INVALID-PRINCIPAL)
        
        (map-set supplier-registry target-address {
            business-name: (get business-name supplier-info),
            industry-category: (get industry-category supplier-info),
            verification-status: true,
            quality-rating: maximum-supplier-rating,
            registration-block: stacks-block-height,
            last-updated-block: stacks-block-height,
            total-rating-votes: u0
        })
        (ok true)
    )
)

(define-private (execute-supplier-removal (proposal-data {proposal-creator: principal, action-type: (string-ascii 20), target-supplier-address: principal, proposed-supplier-info: {business-name: (string-ascii 50), industry-category: (string-ascii 30)}, proposal-description: (string-ascii 500), supporting-votes: uint, opposing-votes: uint, voting-start-block: uint, voting-end-block: uint, execution-status: bool, approval-status: bool, total-participants: uint}))
    (let ((target-address (get target-supplier-address proposal-data)))
        ;; Validate the target address before using it
        (asserts! (is-valid-principal target-address) ERR-INVALID-PRINCIPAL)
        
        (map-delete supplier-registry target-address)
        (ok true)
    )
)

;; SUPPLIER MANAGEMENT FUNCTIONS
(define-public (update-supplier-quality-rating 
    (supplier-address principal) 
    (new-quality-rating uint))
    (let (
        (supplier-data (unwrap! (map-get? supplier-registry supplier-address) ERR-SUPPLIER-NOT-FOUND))
        (rater-profile (unwrap! (map-get? dao-membership-registry tx-sender) ERR-MEMBER-NOT-REGISTERED))
    )
        ;; Validate rating parameters and addresses
        (asserts! (is-valid-principal supplier-address) ERR-INVALID-PRINCIPAL)
        (asserts! (is-valid-principal tx-sender) ERR-INVALID-PRINCIPAL)
        (asserts! (get member-status rater-profile) ERR-UNAUTHORIZED-ACCESS)
        (asserts! (<= new-quality-rating maximum-supplier-rating) ERR-INVALID-RATING-VALUE)
        (asserts! (>= new-quality-rating minimum-supplier-rating) ERR-INVALID-RATING-VALUE)
        
        ;; Update supplier rating
        (map-set supplier-registry supplier-address 
            (merge supplier-data {
                quality-rating: new-quality-rating,
                last-updated-block: stacks-block-height,
                total-rating-votes: (+ (get total-rating-votes supplier-data) u1)
            })
        )
        
        (ok true)
    )
)

;; EMERGENCY GOVERNANCE FUNCTIONS
(define-public (emergency-supplier-removal (supplier-address principal))
    (begin
        ;; Only contract deployer can perform emergency actions
        (asserts! (is-eq tx-sender contract-deployer) ERR-UNAUTHORIZED-ACCESS)
        (asserts! (is-valid-principal supplier-address) ERR-INVALID-PRINCIPAL)
        (asserts! (is-some (map-get? supplier-registry supplier-address)) ERR-SUPPLIER-NOT-FOUND)
        
        (map-delete supplier-registry supplier-address)
        (ok true)
    )
)

(define-public (emergency-member-suspension (member-address principal))
    (let ((member-data (unwrap! (map-get? dao-membership-registry member-address) ERR-MEMBER-NOT-REGISTERED)))
        ;; Only contract deployer can perform emergency actions
        (asserts! (is-eq tx-sender contract-deployer) ERR-UNAUTHORIZED-ACCESS)
        (asserts! (is-valid-principal member-address) ERR-INVALID-PRINCIPAL)
        
        (map-set dao-membership-registry member-address 
            (merge member-data {member-status: false})
        )
        
        (ok true)
    )
)

;; CONTRACT INITIALIZATION
;; Initialize contract deployer as founding DAO member
(map-set dao-membership-registry contract-deployer {
    governance-tokens: founder-voting-power,
    reputation-score: initial-member-reputation,
    registration-timestamp: stacks-block-height,
    proposals-created: u0,
    votes-cast: u0,
    member-status: true
})