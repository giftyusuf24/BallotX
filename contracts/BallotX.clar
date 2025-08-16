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
(define-constant err-insufficient-reward-pool (err u112))
(define-constant err-reward-already-claimed (err u113))
(define-constant err-no-rewards-available (err u114))
(define-constant err-invalid-reward-amount (err u115))
(define-constant err-reward-period-not-ended (err u116))

(define-data-var voting-start-height uint u0)
(define-data-var voting-end-height uint u0)
(define-data-var total-registered uint u0)
(define-data-var total-votes uint u0)
(define-data-var delegation-locked bool false)
(define-data-var reward-pool-balance uint u0)
(define-data-var base-vote-reward uint u100)
(define-data-var participation-bonus-rate uint u10)
(define-data-var reward-period-active bool false)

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

(define-map VoterRewards
    principal
    {
        total-earned: uint,
        claimed-amount: uint,
        unclaimed-amount: uint,
        participation-count: uint,
        last-reward-height: uint
    }
)

(define-map RewardHistory
    {voter: principal, period: uint}
    {
        reward-amount: uint,
        vote-count: uint,
        bonus-applied: uint,
        claimed: bool
    }
)

(define-map ParticipationStats
    principal
    {
        total-votes-cast: uint,
        consecutive-periods: uint,
        highest-streak: uint,
        early-voter-bonus: uint
    }
)

(define-map RewardPeriods
    uint
    {
        start-height: uint,
        end-height: uint,
        total-pool: uint,
        distributed-amount: uint,
        participant-count: uint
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
        (try! (award-participation-reward tx-sender))
        (ok true)))

(define-private (calculate-participation-bonus (voter principal))
    (let ((participation-stats (default-to {total-votes-cast: u0, consecutive-periods: u0, highest-streak: u0, early-voter-bonus: u0} 
                                          (map-get? ParticipationStats voter))))
        (let ((streak-bonus (if (> (get consecutive-periods participation-stats) u3)
                              (* (var-get participation-bonus-rate) (get consecutive-periods participation-stats))
                              u0))
              (early-bonus (get early-voter-bonus participation-stats)))
            (+ streak-bonus early-bonus))))

(define-private (update-participation-stats (voter principal))
    (let ((current-stats (default-to {total-votes-cast: u0, consecutive-periods: u0, highest-streak: u0, early-voter-bonus: u0}
                                   (map-get? ParticipationStats voter)))
          (current-votes (+ (get total-votes-cast current-stats) u1))
          (current-streak (+ (get consecutive-periods current-stats) u1)))
        (map-set ParticipationStats voter {
            total-votes-cast: current-votes,
            consecutive-periods: current-streak,
            highest-streak: (if (> current-streak (get highest-streak current-stats))
                              current-streak
                              (get highest-streak current-stats)),
            early-voter-bonus: (if (< stacks-block-height (+ (var-get voting-start-height) u50))
                                 u20
                                 u0)
        })))

(define-private (award-participation-reward (voter principal))
    (if (var-get reward-period-active)
        (let ((base-reward (var-get base-vote-reward))
              (bonus-amount (calculate-participation-bonus voter))
              (total-reward (+ base-reward bonus-amount))
              (current-rewards (default-to {total-earned: u0, claimed-amount: u0, unclaimed-amount: u0, participation-count: u0, last-reward-height: u0}
                                         (map-get? VoterRewards voter))))
            (if (>= (var-get reward-pool-balance) total-reward)
                (begin
                    (map-set VoterRewards voter {
                        total-earned: (+ (get total-earned current-rewards) total-reward),
                        claimed-amount: (get claimed-amount current-rewards),
                        unclaimed-amount: (+ (get unclaimed-amount current-rewards) total-reward),
                        participation-count: (+ (get participation-count current-rewards) u1),
                        last-reward-height: stacks-block-height
                    })
                    (var-set reward-pool-balance (- (var-get reward-pool-balance) total-reward))
                    (update-participation-stats voter)
                    (ok u0))
                err-insufficient-reward-pool))
        (ok u0)))

(define-public (initialize-reward-pool (amount uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (> amount u0) err-invalid-reward-amount)
        (var-set reward-pool-balance (+ (var-get reward-pool-balance) amount))
        (var-set reward-period-active true)
        (ok true)))

(define-public (set-reward-parameters (base-reward uint) (bonus-rate uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (> base-reward u0) err-invalid-reward-amount)
        (var-set base-vote-reward base-reward)
        (var-set participation-bonus-rate bonus-rate)
        (ok true)))

(define-public (claim-rewards)
    (let ((reward-data (unwrap! (map-get? VoterRewards tx-sender) err-no-rewards-available)))
        (asserts! (> (get unclaimed-amount reward-data) u0) err-no-rewards-available)
        (asserts! (not (var-get reward-period-active)) err-reward-period-not-ended)
        
        (map-set VoterRewards tx-sender {
            total-earned: (get total-earned reward-data),
            claimed-amount: (+ (get claimed-amount reward-data) (get unclaimed-amount reward-data)),
            unclaimed-amount: u0,
            participation-count: (get participation-count reward-data),
            last-reward-height: (get last-reward-height reward-data)
        })
        (ok (get unclaimed-amount reward-data))))

(define-public (end-reward-period (period-id uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (var-get reward-period-active) err-reward-period-not-ended)
        
        (map-set RewardPeriods period-id {
            start-height: (var-get voting-start-height),
            end-height: (var-get voting-end-height),
            total-pool: (var-get reward-pool-balance),
            distributed-amount: (- (var-get reward-pool-balance) (var-get reward-pool-balance)),
            participant-count: (var-get total-votes)
        })
        (var-set reward-period-active false)
        (ok true)))

(define-public (distribute-single-bonus-reward (recipient principal) (amount uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (> amount u0) err-invalid-reward-amount)
        (asserts! (>= (var-get reward-pool-balance) amount) err-insufficient-reward-pool)
        
        (let ((current-rewards (default-to {total-earned: u0, claimed-amount: u0, unclaimed-amount: u0, participation-count: u0, last-reward-height: u0}
                                         (map-get? VoterRewards recipient))))
            (map-set VoterRewards recipient {
                total-earned: (+ (get total-earned current-rewards) amount),
                claimed-amount: (get claimed-amount current-rewards),
                unclaimed-amount: (+ (get unclaimed-amount current-rewards) amount),
                participation-count: (get participation-count current-rewards),
                last-reward-height: stacks-block-height
            })
            (var-set reward-pool-balance (- (var-get reward-pool-balance) amount))
            (ok amount))))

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

(define-read-only (get-voter-rewards (voter principal))
    (map-get? VoterRewards voter))

(define-read-only (get-reward-history (voter principal) (period uint))
    (map-get? RewardHistory {voter: voter, period: period}))

(define-read-only (get-participation-stats (voter principal))
    (map-get? ParticipationStats voter))

(define-read-only (get-reward-period-info (period-id uint))
    (map-get? RewardPeriods period-id))

(define-read-only (get-reward-pool-status)
    {
        pool-balance: (var-get reward-pool-balance),
        base-reward: (var-get base-vote-reward),
        bonus-rate: (var-get participation-bonus-rate),
        period-active: (var-get reward-period-active)
    })

(define-read-only (calculate-voter-reward-estimate (voter principal))
    (let ((base-reward (var-get base-vote-reward))
          (bonus-amount (calculate-participation-bonus voter)))
        {
            base-reward: base-reward,
            bonus-amount: bonus-amount,
            total-estimate: (+ base-reward bonus-amount)
        }))

(define-read-only (get-top-participants (limit uint))
    {
        total-voters: (var-get total-registered),
        total-rewards-distributed: (var-get reward-pool-balance),
        reward-period-active: (var-get reward-period-active)
    })


