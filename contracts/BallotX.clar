(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-registered (err u101))
(define-constant err-already-registered (err u102))
(define-constant err-already-voted (err u103))
(define-constant err-invalid-proposal (err u104))
(define-constant err-voting-closed (err u105))
(define-constant err-voting-not-started (err u106))
(define-constant err-self-delegation (err u107))
(define-constant err-delegate-not-registered (err u108))
(define-constant err-delegation-cycle (err u109))
(define-constant err-delegate-not-found (err u110))
(define-constant err-delegation-locked (err u111))

(define-data-var voting-start-height uint u0)
(define-data-var voting-end-height uint u0)
(define-data-var total-registered uint u0)
(define-data-var total-votes uint u0)
(define-data-var delegation-locked bool false)

(define-map Voters 
    principal 
    {registered: bool, voted: bool}
)

(define-map Proposals 
    uint 
    {
        title: (string-ascii 50),
        description: (string-ascii 500),
        votes: uint
    }
)

(define-map VoteResults
    {voter: principal, proposal: uint}
    {timestamp: uint}
)

(define-map Delegations
    principal
    {
        delegate: principal,
        delegation-height: uint,
        is-active: bool
    }
)

(define-map DelegationChain
    principal
    {
        delegates-to: principal,
        delegation-power: uint,
        chain-length: uint
    }
)

(define-map DelegateStats
    principal
    {
        total-delegators: uint,
        total-voting-power: uint,
        active-delegations: uint
    }
)

(define-public (register-voter)
    (let ((voter-data (default-to {registered: false, voted: false} (map-get? Voters tx-sender))))
        (asserts! (not (get registered voter-data)) err-already-registered)
        (map-set Voters tx-sender {registered: true, voted: false})
        (var-set total-registered (+ (var-get total-registered) u1))
        (ok true)))

(define-public (create-proposal (id uint) (title (string-ascii 50)) (description (string-ascii 500)))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set Proposals id {
            title: title,
            description: description,
            votes: u0
        })
        (ok true)))

(define-public (start-voting (start-block uint) (end-block uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (> end-block start-block) err-invalid-proposal)
        (var-set voting-start-height start-block)
        (var-set voting-end-height end-block)
        (var-set delegation-locked true)
        (ok true)))

(define-private (simple-cycle-check (delegator principal) (target-delegate principal))
    (not (is-eq delegator target-delegate)))

(define-private (update-delegate-stats (delegate principal) (power-change int))
    (let ((current-stats (default-to {total-delegators: u0, total-voting-power: u0, active-delegations: u0} 
                                   (map-get? DelegateStats delegate))))
        (map-set DelegateStats delegate {
            total-delegators: (get total-delegators current-stats),
            total-voting-power: (if (> power-change 0)
                                  (+ (get total-voting-power current-stats) (to-uint power-change))
                                  (if (>= (get total-voting-power current-stats) (to-uint (* power-change -1)))
                                      (- (get total-voting-power current-stats) (to-uint (* power-change -1)))
                                      u0)),
            active-delegations: (get active-delegations current-stats)
        })))

(define-public (delegate-vote (delegate principal))
    (let (
        (delegator-data (default-to {registered: false, voted: false} (map-get? Voters tx-sender)))
        (delegate-data (default-to {registered: false, voted: false} (map-get? Voters delegate)))
        (existing-delegation (map-get? Delegations tx-sender))
    )
        (asserts! (get registered delegator-data) err-not-registered)
        (asserts! (get registered delegate-data) err-delegate-not-registered)
        (asserts! (not (is-eq tx-sender delegate)) err-self-delegation)
        (asserts! (not (var-get delegation-locked)) err-delegation-locked)
        (asserts! (simple-cycle-check tx-sender delegate) err-self-delegation)
        
        (match existing-delegation
            old-delegation
                (begin
                    (if (get is-active old-delegation)
                        (update-delegate-stats (get delegate old-delegation) -1)
                        true)
                    (map-set Delegations tx-sender {
                        delegate: delegate,
                        delegation-height: stacks-block-height,
                        is-active: true
                    }))
            (map-set Delegations tx-sender {
                delegate: delegate,
                delegation-height: stacks-block-height,
                is-active: true
            }))
        
        (update-delegate-stats delegate 1)
        (map-set DelegationChain tx-sender {
            delegates-to: delegate,
            delegation-power: u1,
            chain-length: u1
        })
        (ok true)))

(define-public (revoke-delegation)
    (let ((delegation-info (unwrap! (map-get? Delegations tx-sender) err-delegate-not-found)))
        (asserts! (get is-active delegation-info) err-delegate-not-found)
        (asserts! (not (var-get delegation-locked)) err-delegation-locked)
        
        (map-set Delegations tx-sender {
            delegate: (get delegate delegation-info),
            delegation-height: (get delegation-height delegation-info),
            is-active: false
        })
        (update-delegate-stats (get delegate delegation-info) -1)
        (map-delete DelegationChain tx-sender)
        (ok true)))

(define-public (cast-delegated-vote (proposal-id uint) (on-behalf-of principal))
    (let (
        (delegate-data (default-to {registered: false, voted: false} (map-get? Voters tx-sender)))
        (delegator-data (default-to {registered: false, voted: false} (map-get? Voters on-behalf-of)))
        (delegation-info (unwrap! (map-get? Delegations on-behalf-of) err-delegate-not-found))
        (proposal (unwrap! (map-get? Proposals proposal-id) err-invalid-proposal))
        (current-height stacks-block-height)
        (delegation-info-for-check (map-get? Delegations on-behalf-of))
    )
        (asserts! (get registered delegate-data) err-not-registered)
        (asserts! (get registered delegator-data) err-not-registered)
        (asserts! (get is-active delegation-info) err-delegate-not-found)
        (asserts! (is-eq tx-sender (get delegate delegation-info)) err-owner-only)
        (asserts! (not (get voted delegator-data)) err-already-voted)
        (asserts! (>= current-height (var-get voting-start-height)) err-voting-not-started)
        (asserts! (<= current-height (var-get voting-end-height)) err-voting-closed)
        
        (map-set Voters on-behalf-of {registered: true, voted: true})
        (map-set Proposals proposal-id {
            title: (get title proposal),
            description: (get description proposal),
            votes: (+ (get votes proposal) u1)
        })
        (map-set VoteResults {voter: on-behalf-of, proposal: proposal-id} {timestamp: stacks-block-height})
        (var-set total-votes (+ (var-get total-votes) u1))
        (ok true)))

(define-public (cast-vote (proposal-id uint))
    (let (
        (voter-data (default-to {registered: false, voted: false} (map-get? Voters tx-sender)))
        (proposal (unwrap! (map-get? Proposals proposal-id) err-invalid-proposal))
        (current-height stacks-block-height)
    )
        (asserts! (get registered voter-data) err-not-registered)
        (asserts! (not (get voted voter-data)) err-already-voted)
        (asserts! (>= current-height (var-get voting-start-height)) err-voting-not-started)
        (asserts! (<= current-height (var-get voting-end-height)) err-voting-closed)
        
        (map-set Voters tx-sender {registered: true, voted: true})
        (map-set Proposals proposal-id {
            title: (get title proposal),
            description: (get description proposal),
            votes: (+ (get votes proposal) u1)
        })
        (map-set VoteResults {voter: tx-sender, proposal: proposal-id} {timestamp: stacks-block-height})
        (var-set total-votes (+ (var-get total-votes) u1))
        (ok true)))

(define-read-only (get-proposal (id uint))
    (map-get? Proposals id))

(define-read-only (get-voter-status (voter principal))
    (map-get? Voters voter))

(define-read-only (get-vote-info (voter principal) (proposal-id uint))
    (map-get? VoteResults {voter: voter, proposal: proposal-id}))

(define-read-only (get-voting-stats)
    {
        total-registered: (var-get total-registered),
        total-votes: (var-get total-votes),
        start-height: (var-get voting-start-height),
        end-height: (var-get voting-end-height)
    })

(define-read-only (is-voting-active)
    (let ((current-height stacks-block-height))
        (and 
            (>= current-height (var-get voting-start-height))
            (<= current-height (var-get voting-end-height))
        )))

(define-read-only (get-delegation-info (voter principal))
    (map-get? Delegations voter))

(define-read-only (get-delegate-stats (delegate principal))
    (map-get? DelegateStats delegate))

(define-read-only (get-delegation-chain (voter principal))
    (map-get? DelegationChain voter))

(define-read-only (get-final-voting-delegate (voter principal))
    (let ((delegation-info (map-get? Delegations voter)))
        (match delegation-info
            delegation-data
                (if (get is-active delegation-data)
                    (get delegate delegation-data)
                    voter)
            voter)))

(define-read-only (get-voter-delegation-power (voter principal))
    (let ((delegation-info (map-get? Delegations voter)))
        (match delegation-info
            delegation-data
                (if (get is-active delegation-data)
                    u0
                    u1)
            u1)))

(define-read-only (is-delegation-locked)
    (var-get delegation-locked))

(define-read-only (get-delegation-status (voter principal))
    (let ((delegation-info (map-get? Delegations voter)))
        (match delegation-info
            delegation-data {
                has-delegation: (get is-active delegation-data),
                delegate: (get delegate delegation-data),
                delegation-height: (get delegation-height delegation-data),
                final-delegate: (if (get is-active delegation-data)
                                  (get delegate delegation-data)
                                  voter)
            }
            {
                has-delegation: false,
                delegate: voter,
                delegation-height: u0,
                final-delegate: voter
            })))

(define-read-only (get-comprehensive-voting-stats)
    (let ((basic-stats (get-voting-stats)))
        (merge basic-stats {
            delegation-locked: (var-get delegation-locked)
        })))