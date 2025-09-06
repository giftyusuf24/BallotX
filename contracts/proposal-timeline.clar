;; Proposal Timeline Tracking Contract
;; Tracks key milestones and events in a proposal's lifecycle for BallotX

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u200))
(define-constant err-invalid-proposal (err u201))
(define-constant err-timeline-exists (err u202))
(define-constant err-milestone-already-completed (err u203))
(define-constant err-milestone-out-of-order (err u204))

;; Milestone types
(define-constant MILESTONE-CREATED u1)
(define-constant MILESTONE-VOTING-STARTED u2)
(define-constant MILESTONE-FIRST-VOTE u3)
(define-constant MILESTONE-50-PERCENT-THRESHOLD u4)
(define-constant MILESTONE-VOTING-ENDED u5)
(define-constant MILESTONE-RESULTS-PUBLISHED u6)

(define-data-var timeline-counter uint u0)

;; Map to store proposal timelines
(define-map ProposalTimelines
    uint
    {
        created-height: uint,
        voting-started-height: uint,
        first-vote-height: uint,
        threshold-reached-height: uint,
        voting-ended-height: uint,
        results-published-height: uint,
        total-milestones-completed: uint,
        timeline-status: (string-ascii 20)
    }
)

;; Map to store individual milestone details
(define-map TimelineMilestones
    {proposal-id: uint, milestone-type: uint}
    {
        completed-height: uint,
        completed-by: principal,
        milestone-data: (string-ascii 100),
        completion-timestamp: uint
    }
)

;; Map to store milestone progress analytics
(define-map MilestoneAnalytics
    uint
    {
        creation-to-voting-duration: uint,
        voting-to-first-vote-duration: uint,
        first-vote-to-threshold-duration: uint,
        total-lifecycle-duration: uint,
        engagement-velocity: uint
    }
)

;; Initialize timeline for a new proposal
(define-public (initialize-proposal-timeline (proposal-id uint))
    (let ((current-height stacks-block-height))
        (asserts! (is-none (map-get? ProposalTimelines proposal-id)) err-timeline-exists)
        
        (map-set ProposalTimelines proposal-id {
            created-height: current-height,
            voting-started-height: u0,
            first-vote-height: u0,
            threshold-reached-height: u0,
            voting-ended-height: u0,
            results-published-height: u0,
            total-milestones-completed: u1,
            timeline-status: "created"
        })
        
        (map-set TimelineMilestones {proposal-id: proposal-id, milestone-type: MILESTONE-CREATED} {
            completed-height: current-height,
            completed-by: tx-sender,
            milestone-data: "Proposal created and timeline initialized",
            completion-timestamp: current-height
        })
        
        (var-set timeline-counter (+ (var-get timeline-counter) u1))
        (ok true)))

;; Record voting start milestone
(define-public (record-voting-started (proposal-id uint))
    (let ((timeline (unwrap! (map-get? ProposalTimelines proposal-id) err-invalid-proposal))
          (current-height stacks-block-height))
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (is-eq (get voting-started-height timeline) u0) err-milestone-already-completed)
        
        (map-set ProposalTimelines proposal-id (merge timeline {
            voting-started-height: current-height,
            total-milestones-completed: (+ (get total-milestones-completed timeline) u1),
            timeline-status: "voting-active"
        }))
        
        (map-set TimelineMilestones {proposal-id: proposal-id, milestone-type: MILESTONE-VOTING-STARTED} {
            completed-height: current-height,
            completed-by: tx-sender,
            milestone-data: "Voting period officially started",
            completion-timestamp: current-height
        })
        
        (try! (update-milestone-analytics proposal-id))
        (ok true)))

;; Record first vote milestone
(define-public (record-first-vote (proposal-id uint) (voter principal))
    (let ((timeline (unwrap! (map-get? ProposalTimelines proposal-id) err-invalid-proposal))
          (current-height stacks-block-height))
        (asserts! (> (get voting-started-height timeline) u0) err-milestone-out-of-order)
        (asserts! (is-eq (get first-vote-height timeline) u0) err-milestone-already-completed)
        
        (map-set ProposalTimelines proposal-id (merge timeline {
            first-vote-height: current-height,
            total-milestones-completed: (+ (get total-milestones-completed timeline) u1),
            timeline-status: "voting-engaged"
        }))
        
        (map-set TimelineMilestones {proposal-id: proposal-id, milestone-type: MILESTONE-FIRST-VOTE} {
            completed-height: current-height,
            completed-by: voter,
            milestone-data: "First vote cast on proposal",
            completion-timestamp: current-height
        })
        
        (try! (update-milestone-analytics proposal-id))
        (ok true)))

;; Record 50% threshold milestone
(define-public (record-threshold-reached (proposal-id uint) (voter principal) (total-votes uint))
    (let ((timeline (unwrap! (map-get? ProposalTimelines proposal-id) err-invalid-proposal))
          (current-height stacks-block-height))
        (asserts! (> (get first-vote-height timeline) u0) err-milestone-out-of-order)
        (asserts! (is-eq (get threshold-reached-height timeline) u0) err-milestone-already-completed)
        
        (map-set ProposalTimelines proposal-id (merge timeline {
            threshold-reached-height: current-height,
            total-milestones-completed: (+ (get total-milestones-completed timeline) u1),
            timeline-status: "threshold-reached"
        }))
        
        (map-set TimelineMilestones {proposal-id: proposal-id, milestone-type: MILESTONE-50-PERCENT-THRESHOLD} {
            completed-height: current-height,
            completed-by: voter,
            milestone-data: "50% voting threshold reached",
            completion-timestamp: current-height
        })
        
        (try! (update-milestone-analytics proposal-id))
        (ok true)))

;; Record voting ended milestone
(define-public (record-voting-ended (proposal-id uint))
    (let ((timeline (unwrap! (map-get? ProposalTimelines proposal-id) err-invalid-proposal))
          (current-height stacks-block-height))
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (is-eq (get voting-ended-height timeline) u0) err-milestone-already-completed)
        
        (map-set ProposalTimelines proposal-id (merge timeline {
            voting-ended-height: current-height,
            total-milestones-completed: (+ (get total-milestones-completed timeline) u1),
            timeline-status: "voting-completed"
        }))
        
        (map-set TimelineMilestones {proposal-id: proposal-id, milestone-type: MILESTONE-VOTING-ENDED} {
            completed-height: current-height,
            completed-by: tx-sender,
            milestone-data: "Voting period officially ended",
            completion-timestamp: current-height
        })
        
        (try! (update-milestone-analytics proposal-id))
        (ok true)))

;; Update analytics calculations
(define-private (update-milestone-analytics (proposal-id uint))
    (let ((timeline (unwrap! (map-get? ProposalTimelines proposal-id) err-invalid-proposal)))
        (let ((creation-to-voting (if (> (get voting-started-height timeline) u0)
                                    (- (get voting-started-height timeline) (get created-height timeline))
                                    u0))
              (voting-to-first (if (> (get first-vote-height timeline) u0)
                                 (- (get first-vote-height timeline) (get voting-started-height timeline))
                                 u0))
              (first-to-threshold (if (> (get threshold-reached-height timeline) u0)
                                   (- (get threshold-reached-height timeline) (get first-vote-height timeline))
                                   u0))
              (total-duration (if (> (get voting-ended-height timeline) u0)
                               (- (get voting-ended-height timeline) (get created-height timeline))
                               (- stacks-block-height (get created-height timeline))))
              (velocity (if (> total-duration u0)
                         (/ (* (get total-milestones-completed timeline) u100) total-duration)
                         u0)))
            
            (map-set MilestoneAnalytics proposal-id {
                creation-to-voting-duration: creation-to-voting,
                voting-to-first-vote-duration: voting-to-first,
                first-vote-to-threshold-duration: first-to-threshold,
                total-lifecycle-duration: total-duration,
                engagement-velocity: velocity
            })
            (ok true))))

;; Read-only functions
(define-read-only (get-proposal-timeline (proposal-id uint))
    (map-get? ProposalTimelines proposal-id))

(define-read-only (get-milestone-details (proposal-id uint) (milestone-type uint))
    (map-get? TimelineMilestones {proposal-id: proposal-id, milestone-type: milestone-type}))

(define-read-only (get-milestone-analytics (proposal-id uint))
    (map-get? MilestoneAnalytics proposal-id))

(define-read-only (get-timeline-progress (proposal-id uint))
    (let ((timeline (map-get? ProposalTimelines proposal-id)))
        (match timeline
            timeline-data
                {
                    proposal-id: proposal-id,
                    completion-percentage: (/ (* (get total-milestones-completed timeline-data) u100) u6),
                    current-status: (get timeline-status timeline-data),
                    milestones-completed: (get total-milestones-completed timeline-data),
                    total-milestones: u6
                }
            {
                proposal-id: proposal-id,
                completion-percentage: u0,
                current-status: "not-found",
                milestones-completed: u0,
                total-milestones: u6
            })))

(define-read-only (get-overall-timeline-stats)
    {
        total-timelines-created: (var-get timeline-counter),
        milestone-types: {
            created: MILESTONE-CREATED,
            voting-started: MILESTONE-VOTING-STARTED,
            first-vote: MILESTONE-FIRST-VOTE,
            threshold-reached: MILESTONE-50-PERCENT-THRESHOLD,
            voting-ended: MILESTONE-VOTING-ENDED,
            results-published: MILESTONE-RESULTS-PUBLISHED
        }
    })
