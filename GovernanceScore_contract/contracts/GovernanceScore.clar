;; title: GovernanceScore
;; version: 1.0.0
;; summary: DAO governance reputation contract measuring voting participation, proposal quality, and community impact
;; description: This contract tracks and scores DAO member participation using quadratic scoring mechanics
;; to prevent whale dominance and encourage broad community engagement.

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-INVALID-PROPOSAL (err u101))
(define-constant ERR-ALREADY-VOTED (err u102))
(define-constant ERR-PROPOSAL-NOT-ACTIVE (err u103))
(define-constant ERR-INVALID-SCORE (err u104))
(define-constant ERR-USER-NOT-FOUND (err u105))
(define-constant ERR-INVALID-PARAMETERS (err u106))

;; Quadratic scoring constants
(define-constant VOTING-WEIGHT u100)
(define-constant PROPOSAL-WEIGHT u150)
(define-constant IMPACT-WEIGHT u200)
(define-constant SQRT-PRECISION u1000)

;; Data Variables
(define-data-var proposal-nonce uint u0)
(define-data-var min-proposal-threshold uint u50)

;; Data Maps

;; User governance scores and statistics
(define-map user-scores
    principal
    {
        total-score: uint,
        participation-score: uint,
        proposal-score: uint,
        impact-score: uint,
        votes-cast: uint,
        proposals-created: uint,
        proposals-passed: uint,
        last-activity: uint
    }
)

;; Proposal tracking
(define-map proposals
    uint
    {
        proposer: principal,
        title: (string-ascii 256),
        description: (string-ascii 1024),
        created-at: uint,
        voting-ends: uint,
        votes-for: uint,
        votes-against: uint,
        is-active: bool,
        is-passed: bool,
        total-voters: uint,
        quality-score: uint
    }
)

;; Track individual votes
(define-map votes
    { proposal-id: uint, voter: principal }
    {
        vote-weight: uint,
        voted-for: bool,
        voted-at: uint
    }
)

;; Community impact tracking
(define-map impact-contributions
    { user: principal, proposal-id: uint }
    {
        impact-points: uint,
        contribution-type: (string-ascii 64),
        recorded-at: uint
    }
)

;; Private Functions

;; Calculate square root using Babylonian method for quadratic scoring
(define-private (sqrt (n uint))
    (if (< n u2)
        n
        (let
            (
                (x0 (/ n u2))
                (x1 (/ (+ x0 (/ n x0)) u2))
                (x2 (/ (+ x1 (/ n x1)) u2))
                (x3 (/ (+ x2 (/ n x2)) u2))
                (x4 (/ (+ x3 (/ n x3)) u2))
            )
            x4
        )
    )
)

;; Calculate quadratic voting power
(define-private (calculate-quadratic-weight (base-votes uint))
    (* (sqrt base-votes) SQRT-PRECISION)
)

;; Calculate total governance score using weighted formula
(define-private (calculate-total-score (participation uint) (proposal-points uint) (impact uint))
    (+
        (/ (* participation VOTING-WEIGHT) u100)
        (/ (* proposal-points PROPOSAL-WEIGHT) u100)
        (/ (* impact IMPACT-WEIGHT) u100)
    )
)

;; Initialize user score if not exists
(define-private (init-user-score (user principal))
    (if (is-none (map-get? user-scores user))
        (map-set user-scores user {
            total-score: u0,
            participation-score: u0,
            proposal-score: u0,
            impact-score: u0,
            votes-cast: u0,
            proposals-created: u0,
            proposals-passed: u0,
            last-activity: stacks-block-height
        })
        true
    )
)

;; Update user's participation score based on voting activity
(define-private (update-participation-score (user principal) (vote-weight uint))
    (let
        (
            (current-data (unwrap! (map-get? user-scores user) false))
            (new-votes (+ (get votes-cast current-data) u1))
            (new-participation (calculate-quadratic-weight new-votes))
        )
        (map-set user-scores user
            (merge current-data {
                votes-cast: new-votes,
                participation-score: new-participation,
                last-activity: stacks-block-height,
                total-score: (calculate-total-score
                    new-participation
                    (get proposal-score current-data)
                    (get impact-score current-data))
            })
        )
    )
)

;; Update proposal creator's score
(define-private (update-proposal-score (proposer principal) (quality-score uint) (passed bool))
    (let
        (
            (current-data (unwrap! (map-get? user-scores proposer) false))
            (new-proposals (+ (get proposals-created current-data) u1))
            (new-passed (if passed (+ (get proposals-passed current-data) u1) (get proposals-passed current-data)))
            (pass-rate (if (> new-proposals u0) (/ (* new-passed u100) new-proposals) u0))
            (new-proposal-score (+ (calculate-quadratic-weight new-proposals) (/ (* quality-score pass-rate) u100)))
        )
        (map-set user-scores proposer
            (merge current-data {
                proposals-created: new-proposals,
                proposals-passed: new-passed,
                proposal-score: new-proposal-score,
                last-activity: stacks-block-height,
                total-score: (calculate-total-score
                    (get participation-score current-data)
                    new-proposal-score
                    (get impact-score current-data))
            })
        )
    )
)

;; Public Functions

;; Create a new governance proposal
(define-public (create-proposal (title (string-ascii 256)) (description (string-ascii 1024)) (voting-duration uint))
    (let
        (
            (proposal-id (var-get proposal-nonce))
            (user-data (map-get? user-scores tx-sender))
        )
        ;; Initialize user if needed
        (init-user-score tx-sender)

        ;; Check if user meets minimum threshold
        (asserts! (>= (default-to u0 (get total-score user-data)) (var-get min-proposal-threshold)) ERR-NOT-AUTHORIZED)

        ;; Create proposal
        (map-set proposals proposal-id {
            proposer: tx-sender,
            title: title,
            description: description,
            created-at: stacks-block-height,
            voting-ends: (+ stacks-block-height voting-duration),
            votes-for: u0,
            votes-against: u0,
            is-active: true,
            is-passed: false,
            total-voters: u0,
            quality-score: u50
        })

        ;; Increment nonce
        (var-set proposal-nonce (+ proposal-id u1))

        ;; Update proposer's score
        (update-proposal-score tx-sender u50 false)

        (ok proposal-id)
    )
)

;; Cast a vote on a proposal
(define-public (cast-vote (proposal-id uint) (vote-for bool))
    (let
        (
            (proposal (unwrap! (map-get? proposals proposal-id) ERR-INVALID-PROPOSAL))
            (voter-data (map-get? user-scores tx-sender))
            (base-weight u1)
            (quadratic-weight (calculate-quadratic-weight base-weight))
        )
        ;; Initialize user if needed
        (init-user-score tx-sender)

        ;; Verify proposal is active and voting period hasn't ended
        (asserts! (get is-active proposal) ERR-PROPOSAL-NOT-ACTIVE)
        (asserts! (< stacks-block-height (get voting-ends proposal)) ERR-PROPOSAL-NOT-ACTIVE)

        ;; Check if user hasn't voted already
        (asserts! (is-none (map-get? votes { proposal-id: proposal-id, voter: tx-sender })) ERR-ALREADY-VOTED)

        ;; Record vote
        (map-set votes { proposal-id: proposal-id, voter: tx-sender } {
            vote-weight: quadratic-weight,
            voted-for: vote-for,
            voted-at: stacks-block-height
        })

        ;; Update proposal vote counts
        (map-set proposals proposal-id
            (merge proposal {
                votes-for: (if vote-for (+ (get votes-for proposal) quadratic-weight) (get votes-for proposal)),
                votes-against: (if (not vote-for) (+ (get votes-against proposal) quadratic-weight) (get votes-against proposal)),
                total-voters: (+ (get total-voters proposal) u1)
            })
        )

        ;; Update voter's participation score
        (update-participation-score tx-sender quadratic-weight)

        (ok true)
    )
)

;; Finalize a proposal after voting period ends
(define-public (finalize-proposal (proposal-id uint))
    (let
        (
            (proposal (unwrap! (map-get? proposals proposal-id) ERR-INVALID-PROPOSAL))
            (votes-for (get votes-for proposal))
            (votes-against (get votes-against proposal))
            (passed (> votes-for votes-against))
            (total-votes (+ votes-for votes-against))
            (participation-rate (if (> total-votes u0) (/ (* (get total-voters proposal) u100) total-votes) u0))
            (quality-score (/ (+ participation-rate (if passed u100 u50)) u2))
        )
        ;; Verify voting period has ended
        (asserts! (>= stacks-block-height (get voting-ends proposal)) ERR-PROPOSAL-NOT-ACTIVE)
        (asserts! (get is-active proposal) ERR-PROPOSAL-NOT-ACTIVE)

        ;; Update proposal status
        (map-set proposals proposal-id
            (merge proposal {
                is-active: false,
                is-passed: passed,
                quality-score: quality-score
            })
        )

        ;; Update proposer's score
        (update-proposal-score (get proposer proposal) quality-score passed)

        (ok passed)
    )
)

;; Record community impact contribution
(define-public (record-impact (user principal) (proposal-id uint) (impact-points uint) (contribution-type (string-ascii 64)))
    (let
        (
            (proposal (unwrap! (map-get? proposals proposal-id) ERR-INVALID-PROPOSAL))
            (user-data (unwrap! (map-get? user-scores user) ERR-USER-NOT-FOUND))
        )
        ;; Only contract owner or proposal creator can record impact
        (asserts! (or (is-eq tx-sender CONTRACT-OWNER) (is-eq tx-sender (get proposer proposal))) ERR-NOT-AUTHORIZED)
        (asserts! (<= impact-points u1000) ERR-INVALID-SCORE)

        ;; Record impact contribution
        (map-set impact-contributions { user: user, proposal-id: proposal-id } {
            impact-points: impact-points,
            contribution-type: contribution-type,
            recorded-at: stacks-block-height
        })

        ;; Update user's impact score
        (let
            (
                (new-impact (+ (get impact-score user-data) impact-points))
            )
            (map-set user-scores user
                (merge user-data {
                    impact-score: new-impact,
                    last-activity: stacks-block-height,
                    total-score: (calculate-total-score
                        (get participation-score user-data)
                        (get proposal-score user-data)
                        new-impact)
                })
            )
        )

        (ok true)
    )
)

;; Admin function to update minimum proposal threshold
(define-public (update-min-threshold (new-threshold uint))
    (begin
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
        (var-set min-proposal-threshold new-threshold)
        (ok true)
    )
)

;; Read-Only Functions

;; Get user's complete governance score
(define-read-only (get-user-score (user principal))
    (ok (map-get? user-scores user))
)

;; Get proposal details
(define-read-only (get-proposal (proposal-id uint))
    (ok (map-get? proposals proposal-id))
)

;; Get vote details for a specific voter and proposal
(define-read-only (get-vote (proposal-id uint) (voter principal))
    (ok (map-get? votes { proposal-id: proposal-id, voter: voter }))
)

;; Get impact contribution details
(define-read-only (get-impact-contribution (user principal) (proposal-id uint))
    (ok (map-get? impact-contributions { user: user, proposal-id: proposal-id }))
)

;; Get current proposal nonce
(define-read-only (get-proposal-nonce)
    (ok (var-get proposal-nonce))
)

;; Get minimum proposal threshold
(define-read-only (get-min-threshold)
    (ok (var-get min-proposal-threshold))
)

;; Calculate user's governance rank based on total score
(define-read-only (get-governance-rank (user principal))
    (let
        (
            (user-data (map-get? user-scores user))
        )
        (ok (match user-data
            score-data
                (let ((total (get total-score score-data)))
                    (if (>= total u1000)
                        "Elite"
                        (if (>= total u500)
                            "Distinguished"
                            (if (>= total u250)
                                "Active"
                                (if (>= total u100)
                                    "Participant"
                                    "Newcomer"
                                )
                            )
                        )
                    )
                )
            "Unranked"
        ))
    )
)

;; Check if user can create proposals
(define-read-only (can-create-proposal (user principal))
    (let
        (
            (user-data (map-get? user-scores user))
            (min-threshold (var-get min-proposal-threshold))
        )
        (ok (match user-data
            score-data (>= (get total-score score-data) min-threshold)
            false
        ))
    )
)

;; Get proposal voting status
(define-read-only (get-voting-status (proposal-id uint))
    (let
        (
            (proposal (map-get? proposals proposal-id))
        )
        (ok (match proposal
            prop-data
                {
                    is-active: (get is-active prop-data),
                    votes-for: (get votes-for prop-data),
                    votes-against: (get votes-against prop-data),
                    total-voters: (get total-voters prop-data),
                    blocks-remaining: (if (> (get voting-ends prop-data) stacks-block-height)
                        (- (get voting-ends prop-data) stacks-block-height)
                        u0
                    )
                }
            {
                is-active: false,
                votes-for: u0,
                votes-against: u0,
                total-voters: u0,
                blocks-remaining: u0
            }
        ))
    )
)
