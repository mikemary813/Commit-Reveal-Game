(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_GAME_NOT_FOUND (err u101))
(define-constant ERR_ALREADY_COMMITTED (err u102))
(define-constant ERR_NOT_COMMITTED (err u103))
(define-constant ERR_ALREADY_REVEALED (err u104))
(define-constant ERR_REVEAL_PHASE_NOT_STARTED (err u105))
(define-constant ERR_COMMIT_PHASE_ENDED (err u106))
(define-constant ERR_GAME_ENDED (err u107))
(define-constant ERR_INVALID_REVEAL (err u108))
(define-constant ERR_INSUFFICIENT_PLAYERS (err u109))
(define-constant ERR_GAME_FULL (err u110))

(define-constant GAME_STATUS_COMMIT u1)
(define-constant GAME_STATUS_REVEAL u2)
(define-constant GAME_STATUS_ENDED u3)

(define-constant MAX_PLAYERS u10)
(define-constant MIN_PLAYERS u2)
(define-constant COMMIT_PHASE_BLOCKS u144)
(define-constant REVEAL_PHASE_BLOCKS u144)

(define-data-var game-counter uint u0)

(define-map player-stats
  principal
  {
    total-games: uint,
    games-won: uint,
    games-completed: uint,
    total-winnings: uint,
    win-streak: uint,
    best-streak: uint
  }
)

(define-map leaderboard-position
  uint
  principal
)

(define-data-var leaderboard-size uint u0)

(define-map games
  uint
  {
    creator: principal,
    status: uint,
    commit-end-block: uint,
    reveal-end-block: uint,
    entry-fee: uint,
    prize-pool: uint,
    player-count: uint,
    winner: (optional principal)
  }
)

(define-map game-players
  { game-id: uint, player: principal }
  {
    committed: bool,
    revealed: bool,
    commit-hash: (optional (buff 32)),
    revealed-number: (optional uint),
    revealed-nonce: (optional uint)
  }
)

(define-map game-player-list
  { game-id: uint, index: uint }
  principal
)

(define-public (create-game (entry-fee uint))
  (let
    (
      (game-id (+ (var-get game-counter) u1))
      (commit-end (+ stacks-block-height COMMIT_PHASE_BLOCKS))
      (reveal-end (+ commit-end REVEAL_PHASE_BLOCKS))
    )
    (map-set games game-id
      {
        creator: tx-sender,
        status: GAME_STATUS_COMMIT,
        commit-end-block: commit-end,
        reveal-end-block: reveal-end,
        entry-fee: entry-fee,
        prize-pool: u0,
        player-count: u0,
        winner: none
      }
    )
    (var-set game-counter game-id)
    (ok game-id)
  )
)

(define-public (join-game (game-id uint))
  (let
    (
      (game (unwrap! (map-get? games game-id) ERR_GAME_NOT_FOUND))
      (player-data (map-get? game-players { game-id: game-id, player: tx-sender }))
      (current-count (get player-count game))
    )
    (asserts! (is-eq (get status game) GAME_STATUS_COMMIT) ERR_GAME_ENDED)
    (asserts! (<= stacks-block-height (get commit-end-block game)) ERR_COMMIT_PHASE_ENDED)
    (asserts! (is-none player-data) ERR_ALREADY_COMMITTED)
    (asserts! (< current-count MAX_PLAYERS) ERR_GAME_FULL)
    
    (if (> (get entry-fee game) u0)
      (try! (stx-transfer? (get entry-fee game) tx-sender (as-contract tx-sender)))
      true
    )
    
    (map-set game-players
      { game-id: game-id, player: tx-sender }
      {
        committed: false,
        revealed: false,
        commit-hash: none,
        revealed-number: none,
        revealed-nonce: none
      }
    )
    
    (map-set game-player-list
      { game-id: game-id, index: current-count }
      tx-sender
    )
    
    (map-set games game-id
      (merge game {
        player-count: (+ current-count u1),
        prize-pool: (+ (get prize-pool game) (get entry-fee game))
      })
    )
    
    (unwrap-panic (increment-player-game-count tx-sender))
    (ok true)
  )
)

(define-public (commit-answer (game-id uint) (commit-hash (buff 32)))
  (let
    (
      (game (unwrap! (map-get? games game-id) ERR_GAME_NOT_FOUND))
      (player-data (unwrap! (map-get? game-players { game-id: game-id, player: tx-sender }) ERR_NOT_AUTHORIZED))
    )
    (asserts! (is-eq (get status game) GAME_STATUS_COMMIT) ERR_GAME_ENDED)
    (asserts! (<= stacks-block-height (get commit-end-block game)) ERR_COMMIT_PHASE_ENDED)
    (asserts! (not (get committed player-data)) ERR_ALREADY_COMMITTED)
    
    (map-set game-players
      { game-id: game-id, player: tx-sender }
      (merge player-data {
        committed: true,
        commit-hash: (some commit-hash)
      })
    )
    
    (ok true)
  )
)

(define-public (reveal-answer (game-id uint) (number uint) (nonce uint))
  (let
    (
      (game (unwrap! (map-get? games game-id) ERR_GAME_NOT_FOUND))
      (player-data (unwrap! (map-get? game-players { game-id: game-id, player: tx-sender }) ERR_NOT_AUTHORIZED))
      (expected-hash (unwrap! (get commit-hash player-data) ERR_NOT_COMMITTED))
      (actual-hash (sha256 (concat (concat (unwrap-panic (to-consensus-buff? number)) (unwrap-panic (to-consensus-buff? tx-sender))) (unwrap-panic (to-consensus-buff? nonce)))))
    )
    (asserts! (> stacks-block-height (get commit-end-block game)) ERR_REVEAL_PHASE_NOT_STARTED)
    (asserts! (<= stacks-block-height (get reveal-end-block game)) ERR_GAME_ENDED)
    (asserts! (get committed player-data) ERR_NOT_COMMITTED)
    (asserts! (not (get revealed player-data)) ERR_ALREADY_REVEALED)
    (asserts! (is-eq expected-hash actual-hash) ERR_INVALID_REVEAL)
    
    (map-set game-players
      { game-id: game-id, player: tx-sender }
      (merge player-data {
        revealed: true,
        revealed-number: (some number),
        revealed-nonce: (some nonce)
      })
    )
    
    (ok true)
  )
)

;; (define-public (finalize-game (game-id uint))
;;   (let
;;     (
;;       (game (unwrap! (map-get? games game-id) ERR_GAME_NOT_FOUND))
;;     )
;;     (asserts! (> stacks-block-height (get reveal-end-block game)) ERR_GAME_ENDED)
;;     (asserts! (not (is-eq (get status game) GAME_STATUS_ENDED)) ERR_GAME_ENDED)
;;     (asserts! (>= (get player-count game) MIN_PLAYERS) ERR_INSUFFICIENT_PLAYERS)
    
;;     (let
;;       (
;;         (winner (determine-winner game-id (get player-count game)))
;;         (prize (get prize-pool game))
;;       )
;;       (map-set games game-id
;;         (merge game {
;;           status: GAME_STATUS_ENDED,
;;           winner: winner
;;         })
;;       )
      
;;       (match winner
;;         winning-player
;;         (begin
;;           (if (> prize u0)
;;             (try! (as-contract (stx-transfer? prize tx-sender winning-player)))
;;             true
;;           )
;;           (ok (some winning-player))
;;         )
;;         (ok none)
;;       )
;;     )
;;   )
;; )

;; (define-private (determine-winner (game-id uint) (player-count uint))
;;   (let
;;     (
;;       (target-number (mod (+ stacks-block-height game-id) u100))
;;     )
;;     ;; Inline the find-closest-player logic here to avoid mutual recursion
;;     (let
;;       (
;;         (winner (find-closest-player game-id player-count target-number u0 none u1000))
;;       )
;;       winner
;;     )
;;   )
;; )

;; Helper function to find the player whose revealed number is closest to the target number
;; (define-private (find-closest-player (game-id uint) (player-count uint) (target-number uint) (index uint) (current-winner (optional principal)) (closest-diff uint))
;;   (if (>= index player-count)
;;     current-winner
;;     (let
;;       (
;;         (player (map-get? game-player-list { game-id: game-id, index: index }))
;;       )
;;       (match player p
;;         (let
;;           (
;;             (player-data (map-get? game-players { game-id: game-id, player: p }))
;;           )
;;           (match player-data pd
;;             (if (and (get revealed pd) (is-some (get revealed-number pd)))
;;               (let
;;                 (
;;                   (revealed-number (unwrap! (get revealed-number pd) (err u999)))
;;                   (diff (abs (to-int (sub target-number revealed-number))))
;;                 )
;;                 (if (< diff closest-diff)
;;                   (find-closest-player game-id player-count target-number (+ index u1) (some p) diff)
;;                   (find-closest-player game-id player-count target-number (+ index u1) current-winner closest-diff)
;;                 )
;;               )
;;               (find-closest-player game-id player-count target-number (+ index u1) current-winner closest-diff)
;;             )
;;           )
;;           (find-closest-player game-id player-count target-number (+ index u1) current-winner closest-diff)
;;         )
;;         (find-closest-player game-id player-count target-number (+ index u1) current-winner closest-diff)
;;       )
;;     )
;;   )
;; )

(define-read-only (get-game (game-id uint))
  (map-get? games game-id)
)

(define-read-only (get-player-data (game-id uint) (player principal))
  (map-get? game-players { game-id: game-id, player: player })
)

(define-read-only (get-current-game-id)
  (var-get game-counter)
)

(define-read-only (generate-commit-hash (number uint) (player principal) (nonce uint))
  (sha256 (concat (concat (unwrap-panic (to-consensus-buff? number)) (unwrap-panic (to-consensus-buff? player))) (unwrap-panic (to-consensus-buff? nonce))))
)

(define-private (increment-player-game-count (player principal))
  (let
    (
      (current-stats (default-to 
        { total-games: u0, games-won: u0, games-completed: u0, total-winnings: u0, win-streak: u0, best-streak: u0 }
        (map-get? player-stats player)
      ))
    )
    (map-set player-stats player
      (merge current-stats { total-games: (+ (get total-games current-stats) u1) })
    )
    (ok true)
  )
)

(define-public (record-game-completion (player principal) (won bool) (winnings uint))
  (let
    (
      (current-stats (default-to 
        { total-games: u0, games-won: u0, games-completed: u0, total-winnings: u0, win-streak: u0, best-streak: u0 }
        (map-get? player-stats player)
      ))
      (new-games-won (if won (+ (get games-won current-stats) u1) (get games-won current-stats)))
      (new-games-completed (+ (get games-completed current-stats) u1))
      (new-total-winnings (+ (get total-winnings current-stats) winnings))
      (new-win-streak (if won (+ (get win-streak current-stats) u1) u0))
      (new-best-streak (if (> new-win-streak (get best-streak current-stats)) new-win-streak (get best-streak current-stats)))
    )
    (map-set player-stats player
      {
        total-games: (get total-games current-stats),
        games-won: new-games-won,
        games-completed: new-games-completed,
        total-winnings: new-total-winnings,
        win-streak: new-win-streak,
        best-streak: new-best-streak
      }
    )
    (if won (unwrap-panic (update-leaderboard-simple player new-games-won)) true)
    (ok true)
  )
)

(define-private (update-leaderboard-simple (player principal) (games-won uint))
  (let
    (
      (current-size (var-get leaderboard-size))
    )
    (if (< current-size u10)
      (begin
        (map-set leaderboard-position current-size player)
        (var-set leaderboard-size (+ current-size u1))
        (ok true)
      )
      (let
        (
          (lowest-position (- current-size u1))
          (lowest-player (unwrap! (map-get? leaderboard-position lowest-position) (ok true)))
          (lowest-stats (unwrap! (map-get? player-stats lowest-player) (ok true)))
        )
        (if (> games-won (get games-won lowest-stats))
          (begin
            (map-set leaderboard-position lowest-position player)
            (ok true)
          )
          (ok true)
        )
      )
    )
  )
)



(define-read-only (get-player-stats (player principal))
  (map-get? player-stats player)
)

(define-read-only (get-leaderboard)
  (let
    (
      (size (var-get leaderboard-size))
    )
    (fold get-leaderboard-entry (list u0 u1 u2 u3 u4 u5 u6 u7 u8 u9) (list))
  )
)

(define-private (get-leaderboard-entry (position uint) (acc (list 10 { player: principal, wins: uint })))
  (let
    (
      (size (var-get leaderboard-size))
    )
    (if (< position size)
      (let
        (
          (player (map-get? leaderboard-position position))
        )
        (match player p
          (let
            (
              (stats (map-get? player-stats p))
            )
            (match stats s
              (unwrap-panic (as-max-len? (append acc { player: p, wins: (get games-won s) }) u10))
              acc
            )
          )
          acc
        )
      )
      acc
    )
  )
)

(define-read-only (get-top-players (count uint))
  (let
    (
      (leaderboard (get-leaderboard))
      (max-count (if (> count u10) u10 count))
    )
    (if (> (len leaderboard) u0)
      (slice? leaderboard u0 max-count)
      (some (list))
    )
  )
)