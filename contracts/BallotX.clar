(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-registered (err u101))
(define-constant err-already-registered (err u102))
(define-constant err-already-voted (err u103))
(define-constant err-invalid-proposal (err u104))
(define-constant err-voting-closed (err u105))
(define-constant err-voting-not-started (err u106))

(define-data-var voting-start-height uint u0)
(define-data-var voting-end-height uint u0)
(define-data-var total-registered uint u0)
(define-data-var total-votes uint u0)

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