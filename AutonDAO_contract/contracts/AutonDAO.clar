;; title: AutonDAO
;; version: 1.0.0
;; summary: Decentralized organization governance with stake-weighted voting, delegation, and on-chain proposal settlement
;; description: AutonDAO is a fully on-chain governance system that allows token holders to
;;              stake STX for weighted voting power, delegate their votes to trusted representatives,
;;              create and vote on governance proposals, and automatically settle outcomes on-chain.

;; ============================================
;; CONSTANTS
;; ============================================

;; Contract owner (deployer)
(define-constant CONTRACT-OWNER tx-sender)

;; Error codes
(define-constant ERR-NOT-AUTHORIZED         (err u100))
(define-constant ERR-PROPOSAL-NOT-FOUND     (err u101))
(define-constant ERR-PROPOSAL-EXPIRED       (err u102))
(define-constant ERR-PROPOSAL-NOT-ACTIVE    (err u103))
(define-constant ERR-ALREADY-VOTED          (err u104))
(define-constant ERR-INSUFFICIENT-STAKE     (err u105))
(define-constant ERR-STAKE-LOCKED           (err u106))
(define-constant ERR-INVALID-LOCK-PERIOD    (err u107))
(define-constant ERR-NO-STAKE-FOUND         (err u108))
(define-constant ERR-PROPOSAL-STILL-ACTIVE  (err u109))
(define-constant ERR-ZERO-AMOUNT            (err u110))
(define-constant ERR-SELF-DELEGATION        (err u111))
(define-constant ERR-ALREADY-DELEGATING     (err u112))
(define-constant ERR-NO-DELEGATION          (err u113))
(define-constant ERR-PROPOSAL-ALREADY-SETTLED (err u114))
(define-constant ERR-CIRCULAR-DELEGATION    (err u115))
(define-constant ERR-QUORUM-NOT-MET         (err u116))
(define-constant ERR-INVALID-TITLE          (err u117))
(define-constant ERR-INVALID-DESCRIPTION    (err u118))

;; Block timing constants (approx. 10-min Stacks blocks)
(define-constant MIN-LOCK-PERIOD    u144)    ;; ~1 day
(define-constant MAX-LOCK-PERIOD    u52560)  ;; ~1 year
(define-constant BLOCKS-PER-WEEK    u1008)   ;; ~7 days
(define-constant PROPOSAL-DURATION  u4320)   ;; ~30 days

;; Governance thresholds
(define-constant MIN-STAKE-TO-PROPOSE u1000000)   ;; 1 STX (in uSTX)
(define-constant QUORUM-NUMERATOR     u10)         ;; 10% of total staked must participate
(define-constant QUORUM-DENOMINATOR   u100)

;; ============================================
;; DATA VARIABLES
;; ============================================

(define-data-var proposal-counter  uint u0)
(define-data-var total-staked      uint u0)
(define-data-var dao-paused        bool false)

;; ============================================
;; DATA MAPS
;; ============================================

;; Staking records per member
(define-map stakes principal
    {
        amount:           uint,
        lock-end-block:   uint,
        lock-multiplier:  uint   ;; scaled by 100 (100 = 1x, 200 = 2x)
    }
)

;; Delegation: delegator -> delegate
(define-map delegations principal principal)

;; Aggregated delegated voting power received by each delegate
(define-map delegated-power principal uint)

;; Proposals
(define-map proposals uint
    {
        creator:        principal,
        title:          (string-ascii 100),
        description:    (string-ascii 500),
        start-block:    uint,
        end-block:      uint,
        votes-for:      uint,
        votes-against:  uint,
        total-voters:   uint,
        settled:        bool,
        passed:         bool
    }
)

;; Per-user vote records keyed by (voter, proposal-id)
(define-map user-votes { voter: principal, proposal-id: uint }
    {
        vote-power:      uint,
        vote-for:        bool,
        voted-at-block:  uint,
        was-delegated:   bool
    }
)

;; ============================================
;; PRIVATE HELPERS
;; ============================================

;; Derive a lock-duration multiplier (100-200, scaled x100)
(define-private (calc-lock-multiplier (lock-blocks uint))
    (let ((weeks (/ lock-blocks BLOCKS-PER-WEEK)))
        (let ((raw (+ u100 (* weeks u2))))
            (if (> raw u200) u200 raw)
        )
    )
)

;; Compute raw voting power for a principal from their own stake
(define-private (own-vote-power (who principal))
    (match (map-get? stakes who)
        s (/ (* (get amount s) (get lock-multiplier s)) u100)
        u0
    )
)

;; Total effective voting power: own stake power + any delegated power received
(define-private (effective-vote-power (who principal))
    (let (
        (base      (own-vote-power who))
        (delegated (default-to u0 (map-get? delegated-power who)))
    )
        (+ base delegated)
    )
)

;; Check whether `who` is currently delegating to someone
(define-private (is-delegating (who principal))
    (is-some (map-get? delegations who))
)

;; ============================================
;; PUBLIC FUNCTIONS - STAKING
;; ============================================

;; Stake STX for a chosen lock period to gain voting power
(define-public (stake (amount uint) (lock-blocks uint))
    (let (
        (staker        tx-sender)
        (curr-block    stacks-block-height)
        (new-lock-end  (+ curr-block lock-blocks))
        (multiplier    (calc-lock-multiplier lock-blocks))
    )
        (asserts! (not (var-get dao-paused))    ERR-NOT-AUTHORIZED)
        (asserts! (> amount u0)                 ERR-ZERO-AMOUNT)
        (asserts! (>= lock-blocks MIN-LOCK-PERIOD) ERR-INVALID-LOCK-PERIOD)
        (asserts! (<= lock-blocks MAX-LOCK-PERIOD) ERR-INVALID-LOCK-PERIOD)

        ;; Transfer STX into the contract
        (try! (stx-transfer? amount staker (as-contract tx-sender)))

        ;; Merge with any existing stake
        (match (map-get? stakes staker)
            existing
            (let (
                (merged-amount   (+ (get amount existing) amount))
                (merged-lock-end (if (> new-lock-end (get lock-end-block existing))
                                     new-lock-end
                                     (get lock-end-block existing)))
                (merged-mult     (calc-lock-multiplier (- merged-lock-end curr-block)))
            )
                (map-set stakes staker {
                    amount:          merged-amount,
                    lock-end-block:  merged-lock-end,
                    lock-multiplier: merged-mult
                })
                ;; If this staker is a delegate, update delegated-power for their delegator
                (var-set total-staked (+ (var-get total-staked) amount))
                (ok true)
            )
            (begin
                (map-set stakes staker {
                    amount:          amount,
                    lock-end-block:  new-lock-end,
                    lock-multiplier: multiplier
                })
                (var-set total-staked (+ (var-get total-staked) amount))
                (ok true)
            )
        )
    )
)

;; Withdraw staked STX (lock must have expired)
(define-public (unstake (amount uint))
    (let ((staker tx-sender))
        (asserts! (> amount u0) ERR-ZERO-AMOUNT)
        (match (map-get? stakes staker)
            s
            (begin
                (asserts! (<= amount (get amount s))          ERR-INSUFFICIENT-STAKE)
                (asserts! (>= stacks-block-height (get lock-end-block s)) ERR-STAKE-LOCKED)

                ;; Return STX to staker
                (try! (as-contract (stx-transfer? amount tx-sender staker)))

                ;; Update or delete stake record
                (let ((remaining (- (get amount s) amount)))
                    (if (is-eq remaining u0)
                        (map-delete stakes staker)
                        (map-set stakes staker {
                            amount:          remaining,
                            lock-end-block:  (get lock-end-block s),
                            lock-multiplier: (get lock-multiplier s)
                        })
                    )
                )
                (var-set total-staked (- (var-get total-staked) amount))
                (ok true)
            )
            ERR-NO-STAKE-FOUND
        )
    )
)

;; Extend an existing lock for more voting power
(define-public (extend-lock (extra-blocks uint))
    (let ((staker tx-sender))
        (asserts! (> extra-blocks u0) ERR-ZERO-AMOUNT)
        (match (map-get? stakes staker)
            s
            (let (
                (base-end    (if (> (get lock-end-block s) stacks-block-height)
                                 (get lock-end-block s)
                                 stacks-block-height))
                (new-end     (+ base-end extra-blocks))
                (new-dur     (- new-end stacks-block-height))
            )
                (asserts! (<= new-dur MAX-LOCK-PERIOD) ERR-INVALID-LOCK-PERIOD)
                (map-set stakes staker {
                    amount:          (get amount s),
                    lock-end-block:  new-end,
                    lock-multiplier: (calc-lock-multiplier new-dur)
                })
                (ok true)
            )
            ERR-NO-STAKE-FOUND
        )
    )
)

;; ============================================
;; PUBLIC FUNCTIONS - DELEGATION
;; ============================================

;; Delegate your voting power to another address
(define-public (delegate (delegate-to principal))
    (let (
        (delegator   tx-sender)
        (my-power    (own-vote-power delegator))
    )
        (asserts! (not (is-eq delegator delegate-to))       ERR-SELF-DELEGATION)
        (asserts! (not (is-delegating delegator))           ERR-ALREADY-DELEGATING)
        (asserts! (> my-power u0)                           ERR-INSUFFICIENT-STAKE)
        ;; Prevent circular delegation: delegate-to must not itself delegate to delegator
        (asserts! (not (is-eq (default-to delegator (map-get? delegations delegate-to)) delegator))
                  ERR-CIRCULAR-DELEGATION)

        ;; Record delegation
        (map-set delegations delegator delegate-to)

        ;; Credit power to the delegate
        (map-set delegated-power delegate-to
            (+ (default-to u0 (map-get? delegated-power delegate-to)) my-power)
        )
        (ok true)
    )
)

;; Revoke an existing delegation
(define-public (undelegate)
    (let ((delegator tx-sender))
        (match (map-get? delegations delegator)
            current-delegate
            (let ((my-power (own-vote-power delegator)))
                ;; Remove power from former delegate
                (let ((current-dp (default-to u0 (map-get? delegated-power current-delegate))))
                    (if (>= current-dp my-power)
                        (map-set delegated-power current-delegate (- current-dp my-power))
                        (map-set delegated-power current-delegate u0)
                    )
                )
                (map-delete delegations delegator)
                (ok true)
            )
            ERR-NO-DELEGATION
        )
    )
)

;; ============================================
;; PUBLIC FUNCTIONS - PROPOSALS
;; ============================================

;; Create a new governance proposal (requires minimum stake)
(define-public (create-proposal
    (title       (string-ascii 100))
    (description (string-ascii 500))
)
    (let (
        (creator     tx-sender)
        (pid         (+ (var-get proposal-counter) u1))
    )
        (asserts! (not (var-get dao-paused))   ERR-NOT-AUTHORIZED)
        (asserts! (> (len title) u0)           ERR-INVALID-TITLE)
        (asserts! (> (len description) u0)     ERR-INVALID-DESCRIPTION)

        ;; Creator must hold minimum stake
        (match (map-get? stakes creator)
            s
            (begin
                (asserts! (>= (get amount s) MIN-STAKE-TO-PROPOSE) ERR-INSUFFICIENT-STAKE)

                (map-set proposals pid {
                    creator:       creator,
                    title:         title,
                    description:   description,
                    start-block:   stacks-block-height,
                    end-block:     (+ stacks-block-height PROPOSAL-DURATION),
                    votes-for:     u0,
                    votes-against: u0,
                    total-voters:  u0,
                    settled:       false,
                    passed:        false
                })
                (var-set proposal-counter pid)
                (ok pid)
            )
            ERR-INSUFFICIENT-STAKE
        )
    )
)

;; Cast a vote on an open proposal using effective (own + delegated) power
(define-public (vote (proposal-id uint) (vote-for bool))
    (let (
        (voter      tx-sender)
        (power      (effective-vote-power voter))
    )
        (asserts! (not (var-get dao-paused))  ERR-NOT-AUTHORIZED)
        (asserts! (> power u0)               ERR-INSUFFICIENT-STAKE)
        (asserts! (is-none (map-get? user-votes { voter: voter, proposal-id: proposal-id }))
                  ERR-ALREADY-VOTED)

        (match (map-get? proposals proposal-id)
            p
            (begin
                (asserts! (not (get settled p))              ERR-PROPOSAL-ALREADY-SETTLED)
                (asserts! (<= stacks-block-height (get end-block p)) ERR-PROPOSAL-EXPIRED)

                ;; Record the vote
                (map-set user-votes { voter: voter, proposal-id: proposal-id } {
                    vote-power:     power,
                    vote-for:       vote-for,
                    voted-at-block: stacks-block-height,
                    was-delegated:  (> (default-to u0 (map-get? delegated-power voter)) u0)
                })

                ;; Update proposal tallies
                (map-set proposals proposal-id
                    (merge p {
                        votes-for:     (if vote-for
                                           (+ (get votes-for p) power)
                                           (get votes-for p)),
                        votes-against: (if vote-for
                                           (get votes-against p)
                                           (+ (get votes-against p) power)),
                        total-voters:  (+ (get total-voters p) u1)
                    })
                )
                (ok true)
            )
            ERR-PROPOSAL-NOT-FOUND
        )
    )
)

;; Settle (finalize) a proposal on-chain after its voting window closes
(define-public (settle-proposal (proposal-id uint))
    (let ((curr (var-get total-staked)))
        (match (map-get? proposals proposal-id)
            p
            (begin
                (asserts! (not (get settled p))              ERR-PROPOSAL-ALREADY-SETTLED)
                (asserts! (> stacks-block-height (get end-block p)) ERR-PROPOSAL-STILL-ACTIVE)

                ;; Quorum check: (votes-for + votes-against) >= total-staked * 10%
                (let (
                    (total-votes  (+ (get votes-for p) (get votes-against p)))
                    (quorum-threshold (/ (* curr QUORUM-NUMERATOR) QUORUM-DENOMINATOR))
                )
                    (asserts! (>= total-votes quorum-threshold) ERR-QUORUM-NOT-MET)

                    (let ((did-pass (> (get votes-for p) (get votes-against p))))
                        (map-set proposals proposal-id
                            (merge p { settled: true, passed: did-pass })
                        )
                        (ok did-pass)
                    )
                )
            )
            ERR-PROPOSAL-NOT-FOUND
        )
    )
)

;; ============================================
;; PUBLIC FUNCTIONS - ADMIN
;; ============================================

;; Pause or unpause the DAO (owner only)
(define-public (set-paused (paused bool))
    (begin
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
        (var-set dao-paused paused)
        (ok true)
    )
)

;; ============================================
;; READ-ONLY FUNCTIONS
;; ============================================

;; Return full stake record for a member
(define-read-only (get-stake (member principal))
    (map-get? stakes member)
)

;; Return own voting power (stake-derived) for a member
(define-read-only (get-own-vote-power (member principal))
    (own-vote-power member)
)

;; Return total effective voting power (own + delegated) for a member
(define-read-only (get-effective-vote-power (member principal))
    (effective-vote-power member)
)

;; Return the delegate chosen by a principal (if any)
(define-read-only (get-delegation (delegator principal))
    (map-get? delegations delegator)
)

;; Return the total delegated power credited to a delegate
(define-read-only (get-delegated-power (who principal))
    (default-to u0 (map-get? delegated-power who))
)

;; Return full proposal details
(define-read-only (get-proposal (proposal-id uint))
    (map-get? proposals proposal-id)
)

;; Return a user's vote record for a proposal
(define-read-only (get-vote (voter principal) (proposal-id uint))
    (map-get? user-votes { voter: voter, proposal-id: proposal-id })
)

;; Return the current total number of proposals created
(define-read-only (get-proposal-count)
    (var-get proposal-counter)
)

;; Return total STX staked in the DAO
(define-read-only (get-total-staked)
    (var-get total-staked)
)

;; Check whether the DAO is currently paused
(define-read-only (is-paused)
    (var-get dao-paused)
)

;; Check whether a proposal is still in its active voting window
(define-read-only (is-proposal-active (proposal-id uint))
    (match (map-get? proposals proposal-id)
        p (and (not (get settled p)) (<= stacks-block-height (get end-block p)))
        false
    )
)

;; Return blocks remaining in a proposal's voting window (0 if expired)
(define-read-only (get-blocks-remaining (proposal-id uint))
    (match (map-get? proposals proposal-id)
        p (if (<= stacks-block-height (get end-block p))
              (ok (- (get end-block p) stacks-block-height))
              (ok u0))
        ERR-PROPOSAL-NOT-FOUND
    )
)

;; Compute the quorum threshold (in vote-power units) required for settlement
(define-read-only (get-quorum-threshold)
    (/ (* (var-get total-staked) QUORUM-NUMERATOR) QUORUM-DENOMINATOR)
)

;; Preview effective voting power for a given stake amount and lock duration
(define-read-only (preview-vote-power (amount uint) (lock-blocks uint))
    (let ((mult (calc-lock-multiplier lock-blocks)))
        (/ (* amount mult) u100)
    )
)
