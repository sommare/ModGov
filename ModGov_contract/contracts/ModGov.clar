;; title: ModGov
;; version: 1.0.0
;; summary: Decentralized moderation governance contract for social networks
;; description: Enables stake-weighted content policy decisions and community standards enforcement

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-insufficient-stake (err u103))
(define-constant err-already-voted (err u104))
(define-constant err-proposal-closed (err u105))
(define-constant err-proposal-active (err u106))
(define-constant err-invalid-action (err u107))
(define-constant err-unauthorized (err u108))

;; Minimum stake required to participate in governance (1000 microSTX)
(define-constant min-stake u1000)

;; Proposal duration in blocks (approximately 1 week at 10 min/block)
(define-constant proposal-duration u1008)

;; data vars
(define-data-var proposal-counter uint u0)
(define-data-var policy-counter uint u0)

;; data maps

;; Track moderator stakes
(define-map moderator-stakes
    principal
    {
        amount: uint,
        joined-at: uint
    }
)

;; Content policies
(define-map content-policies
    uint
    {
        policy-id: uint,
        title: (string-ascii 100),
        description: (string-utf8 500),
        active: bool,
        created-by: principal,
        created-at: uint
    }
)

;; Moderation proposals
(define-map proposals
    uint
    {
        proposal-id: uint,
        proposer: principal,
        proposal-type: (string-ascii 50),
        target-content-id: (string-ascii 100),
        policy-id: uint,
        reason: (string-utf8 500),
        votes-for: uint,
        votes-against: uint,
        status: (string-ascii 20),
        created-at: uint,
        ends-at: uint,
        executed: bool
    }
)

;; Track votes on proposals
(define-map proposal-votes
    {proposal-id: uint, voter: principal}
    {
        vote-weight: uint,
        vote-for: bool,
        voted-at: uint
    }
)

;; Content moderation actions
(define-map moderation-actions
    (string-ascii 100)
    {
        content-id: (string-ascii 100),
        action-type: (string-ascii 50),
        policy-id: uint,
        proposal-id: uint,
        executed-by: principal,
        executed-at: uint,
        active: bool
    }
)

;; public functions

;; Stake tokens to become a moderator
(define-public (stake-tokens (amount uint))
    (let
        (
            (current-stake (default-to {amount: u0, joined-at: u0} (map-get? moderator-stakes tx-sender)))
            (new-amount (+ (get amount current-stake) amount))
        )
        (asserts! (>= new-amount min-stake) err-insufficient-stake)
        (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
        (ok (map-set moderator-stakes tx-sender {
            amount: new-amount,
            joined-at: (if (is-eq (get joined-at current-stake) u0) stacks-block-height (get joined-at current-stake))
        }))
    )
)

;; Unstake tokens (withdraw from governance)
(define-public (unstake-tokens (amount uint))
    (let
        (
            (current-stake (unwrap! (map-get? moderator-stakes tx-sender) err-not-found))
            (staked-amount (get amount current-stake))
            (new-amount (- staked-amount amount))
        )
        (asserts! (>= staked-amount amount) err-insufficient-stake)
        (if (is-eq new-amount u0)
            (map-delete moderator-stakes tx-sender)
            (map-set moderator-stakes tx-sender {
                amount: new-amount,
                joined-at: (get joined-at current-stake)
            })
        )
        (as-contract (stx-transfer? amount tx-sender (unwrap-panic (some tx-sender))))
    )
)

;; Create a new content policy
(define-public (create-policy (title (string-ascii 100)) (description (string-utf8 500)))
    (let
        (
            (policy-id (+ (var-get policy-counter) u1))
        )
        (asserts! (is-moderator tx-sender) err-unauthorized)
        (map-set content-policies policy-id {
            policy-id: policy-id,
            title: title,
            description: description,
            active: true,
            created-by: tx-sender,
            created-at: stacks-block-height
        })
        (var-set policy-counter policy-id)
        (ok policy-id)
    )
)

;; Deactivate a policy
(define-public (deactivate-policy (policy-id uint))
    (let
        (
            (policy (unwrap! (map-get? content-policies policy-id) err-not-found))
        )
        (asserts! (or (is-eq tx-sender contract-owner) (is-eq tx-sender (get created-by policy))) err-unauthorized)
        (ok (map-set content-policies policy-id (merge policy {active: false})))
    )
)

;; Create a moderation proposal
(define-public (create-proposal
    (proposal-type (string-ascii 50))
    (target-content-id (string-ascii 100))
    (policy-id uint)
    (reason (string-utf8 500)))
    (let
        (
            (proposal-id (+ (var-get proposal-counter) u1))
            (moderator-stake (unwrap! (map-get? moderator-stakes tx-sender) err-unauthorized))
        )
        (asserts! (>= (get amount moderator-stake) min-stake) err-insufficient-stake)
        (asserts! (is-some (map-get? content-policies policy-id)) err-not-found)
        (map-set proposals proposal-id {
            proposal-id: proposal-id,
            proposer: tx-sender,
            proposal-type: proposal-type,
            target-content-id: target-content-id,
            policy-id: policy-id,
            reason: reason,
            votes-for: u0,
            votes-against: u0,
            status: "active",
            created-at: stacks-block-height,
            ends-at: (+ stacks-block-height proposal-duration),
            executed: false
        })
        (var-set proposal-counter proposal-id)
        (ok proposal-id)
    )
)

;; Vote on a proposal
(define-public (vote-on-proposal (proposal-id uint) (vote-for bool))
    (let
        (
            (proposal (unwrap! (map-get? proposals proposal-id) err-not-found))
            (moderator-stake (unwrap! (map-get? moderator-stakes tx-sender) err-unauthorized))
            (vote-weight (get amount moderator-stake))
            (existing-vote (map-get? proposal-votes {proposal-id: proposal-id, voter: tx-sender}))
        )
        (asserts! (is-none existing-vote) err-already-voted)
        (asserts! (is-eq (get status proposal) "active") err-proposal-closed)
        (asserts! (< stacks-block-height (get ends-at proposal)) err-proposal-closed)
        (asserts! (>= vote-weight min-stake) err-insufficient-stake)

        (map-set proposal-votes {proposal-id: proposal-id, voter: tx-sender} {
            vote-weight: vote-weight,
            vote-for: vote-for,
            voted-at: stacks-block-height
        })

        (ok (map-set proposals proposal-id (merge proposal {
            votes-for: (if vote-for (+ (get votes-for proposal) vote-weight) (get votes-for proposal)),
            votes-against: (if vote-for (get votes-against proposal) (+ (get votes-against proposal) vote-weight))
        })))
    )
)

;; Execute a proposal after voting period ends
(define-public (execute-proposal (proposal-id uint))
    (let
        (
            (proposal (unwrap! (map-get? proposals proposal-id) err-not-found))
        )
        (asserts! (>= stacks-block-height (get ends-at proposal)) err-proposal-active)
        (asserts! (not (get executed proposal)) err-already-exists)
        (asserts! (is-eq (get status proposal) "active") err-proposal-closed)

        (let
            (
                (passed (> (get votes-for proposal) (get votes-against proposal)))
                (new-status (if passed "passed" "rejected"))
            )
            (map-set proposals proposal-id (merge proposal {
                status: new-status,
                executed: true
            }))

            (if passed
                (begin
                    (map-set moderation-actions (get target-content-id proposal) {
                        content-id: (get target-content-id proposal),
                        action-type: (get proposal-type proposal),
                        policy-id: (get policy-id proposal),
                        proposal-id: proposal-id,
                        executed-by: tx-sender,
                        executed-at: stacks-block-height,
                        active: true
                    })
                    (ok true)
                )
                (ok false)
            )
        )
    )
)

;; Revoke a moderation action
(define-public (revoke-moderation-action (content-id (string-ascii 100)))
    (let
        (
            (action (unwrap! (map-get? moderation-actions content-id) err-not-found))
        )
        (asserts! (or (is-eq tx-sender contract-owner) (is-eq tx-sender (get executed-by action))) err-unauthorized)
        (ok (map-set moderation-actions content-id (merge action {active: false})))
    )
)

;; read only functions

;; Get moderator stake
(define-read-only (get-moderator-stake (moderator principal))
    (ok (map-get? moderator-stakes moderator))
)

;; Check if address is a moderator
(define-read-only (is-moderator (address principal))
    (match (map-get? moderator-stakes address)
        stake (>= (get amount stake) min-stake)
        false
    )
)

;; Get policy details
(define-read-only (get-policy (policy-id uint))
    (ok (map-get? content-policies policy-id))
)

;; Get proposal details
(define-read-only (get-proposal (proposal-id uint))
    (ok (map-get? proposals proposal-id))
)

;; Get vote details
(define-read-only (get-vote (proposal-id uint) (voter principal))
    (ok (map-get? proposal-votes {proposal-id: proposal-id, voter: voter}))
)

;; Get moderation action
(define-read-only (get-moderation-action (content-id (string-ascii 100)))
    (ok (map-get? moderation-actions content-id))
)

;; Get proposal status
(define-read-only (get-proposal-status (proposal-id uint))
    (match (map-get? proposals proposal-id)
        proposal
        (ok {
            status: (get status proposal),
            votes-for: (get votes-for proposal),
            votes-against: (get votes-against proposal),
            ends-at: (get ends-at proposal),
            executed: (get executed proposal)
        })
        err-not-found
    )
)

;; Get total proposal count
(define-read-only (get-proposal-count)
    (ok (var-get proposal-counter))
)

;; Get total policy count
(define-read-only (get-policy-count)
    (ok (var-get policy-counter))
)

;; private functions

;; Helper to check if caller is contract owner
(define-private (is-contract-owner)
    (is-eq tx-sender contract-owner)
)
