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
(define-constant ERR_INVALID_GAME_CONFIG (err u111))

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
    winner: (optional principal),
    min-players: uint,
    max-players: uint,
    target-range: uint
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
        winner: none,
        min-players: MIN_PLAYERS,
        max-players: MAX_PLAYERS,
        target-range: u100
      }
    )
    (var-set game-counter game-id)
    (ok game-id)
  )
)

(define-public (create-custom-game (entry-fee uint) (commit-blocks uint) (reveal-blocks uint) (min-players uint) (max-players uint) (target-range uint))
  (let
    (
      (game-id (+ (var-get game-counter) u1))
      (commit-end (+ stacks-block-height commit-blocks))
      (reveal-end (+ commit-end reveal-blocks))
    )
    (asserts! (and (>= min-players u2) (<= min-players u10)) ERR_INVALID_GAME_CONFIG)
    (asserts! (and (>= max-players min-players) (<= max-players u10)) ERR_INVALID_GAME_CONFIG)
    (asserts! (and (> commit-blocks u0) (<= commit-blocks u1000)) ERR_INVALID_GAME_CONFIG)
    (asserts! (and (> reveal-blocks u0) (<= reveal-blocks u1000)) ERR_INVALID_GAME_CONFIG)
    (asserts! (and (>= target-range u10) (<= target-range u1000)) ERR_INVALID_GAME_CONFIG)
    
    (map-set games game-id
      {
        creator: tx-sender,
        status: GAME_STATUS_COMMIT,
        commit-end-block: commit-end,
        reveal-end-block: reveal-end,
        entry-fee: entry-fee,
        prize-pool: u0,
        player-count: u0,
        winner: none,
        min-players: min-players,
        max-players: max-players,
        target-range: target-range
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
    (asserts! (< current-count (get max-players game)) ERR_GAME_FULL)
    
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

(define-public (finalize-game (game-id uint))
  (let
    (
      (game (unwrap! (map-get? games game-id) ERR_GAME_NOT_FOUND))
    )
    (asserts! (> stacks-block-height (get reveal-end-block game)) ERR_GAME_ENDED)
    (asserts! (not (is-eq (get status game) GAME_STATUS_ENDED)) ERR_GAME_ENDED)
    
    (if (< (get player-count game) (get min-players game))
      (unwrap-panic (refund-failed-game game-id game))
      (unwrap-panic (resolve-successful-game game-id game))
    )
    (ok true)
  )
)

(define-public (cancel-game (game-id uint))
  (let
    (
      (game (unwrap! (map-get? games game-id) ERR_GAME_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender (get creator game)) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get status game) GAME_STATUS_COMMIT) ERR_GAME_ENDED)
    (asserts! (<= stacks-block-height (get commit-end-block game)) ERR_COMMIT_PHASE_ENDED)
    (unwrap-panic (refund-failed-game game-id game))
    (ok true)
  )
)

(define-private (refund-failed-game (game-id uint) (game { creator: principal, status: uint, commit-end-block: uint, reveal-end-block: uint, entry-fee: uint, prize-pool: uint, player-count: uint, winner: (optional principal), min-players: uint, max-players: uint, target-range: uint }))
  (let
    (
      (entry-fee (get entry-fee game))
      (player-count (get player-count game))
    )
    (map-set games game-id
      (merge game { status: GAME_STATUS_ENDED, winner: none })
    )
    (if (> entry-fee u0)
      (unwrap-panic (process-refunds game-id player-count u0))
      true
    )
    (ok true)
  )
)

(define-private (resolve-successful-game (game-id uint) (game { creator: principal, status: uint, commit-end-block: uint, reveal-end-block: uint, entry-fee: uint, prize-pool: uint, player-count: uint, winner: (optional principal), min-players: uint, max-players: uint, target-range: uint }))
  (let
    (
      (target-number (mod (+ stacks-block-height game-id) (get target-range game)))
      (winners-data (find-winners game-id (get player-count game) target-number))
      (winner-list (get winners winners-data))
      (prize-pool (get prize-pool game))
    )
    (map-set games game-id
      (merge game { 
        status: GAME_STATUS_ENDED, 
        winner: (if (> (len winner-list) u0) (some (unwrap-panic (element-at winner-list u0))) none)
      })
    )
    (if (and (> prize-pool u0) (> (len winner-list) u0))
      (unwrap-panic (distribute-prizes winner-list prize-pool))
      true
    )
    (unwrap-panic (update-winner-stats winner-list prize-pool))
    (ok true)
  )
)

(define-private (find-winners (game-id uint) (player-count uint) (target-number uint))
  (let
    (
      (result (fold check-player-score (list u0 u1 u2 u3 u4 u5 u6 u7 u8 u9) { winners: (list), closest-diff: u1000, target: target-number, game-id: game-id, max-players: player-count }))
    )
    result
  )
)

(define-private (check-player-score (index uint) (acc { winners: (list 10 principal), closest-diff: uint, target: uint, game-id: uint, max-players: uint }))
  (if (>= index (get max-players acc))
    acc
    (let
      (
        (player-opt (map-get? game-player-list { game-id: (get game-id acc), index: index }))
      )
      (match player-opt player
        (let
          (
            (player-data-opt (map-get? game-players { game-id: (get game-id acc), player: player }))
          )
          (match player-data-opt player-data
            (if (and (get revealed player-data) (is-some (get revealed-number player-data)))
              (let
                (
                  (revealed-number (unwrap-panic (get revealed-number player-data)))
                  (diff (if (>= revealed-number (get target acc)) 
                         (- revealed-number (get target acc)) 
                         (- (get target acc) revealed-number)))
                )
                (if (< diff (get closest-diff acc))
                  { winners: (list player), closest-diff: diff, target: (get target acc), game-id: (get game-id acc), max-players: (get max-players acc) }
                  (if (is-eq diff (get closest-diff acc))
                    (merge acc { winners: (unwrap-panic (as-max-len? (append (get winners acc) player) u10)) })
                    acc
                  )
                )
              )
              acc
            )
            acc
          )
        )
        acc
      )
    )
  )
)

(define-private (process-refunds (game-id uint) (player-count uint) (index uint))
  (let
    (
      (game (unwrap! (map-get? games game-id) (ok true)))
      (entry-fee (get entry-fee game))
      (refund-data { game-id: game-id, entry-fee: entry-fee, player-count: player-count })
    )
    (fold process-single-refund (list u0 u1 u2 u3 u4 u5 u6 u7 u8 u9) refund-data)
    (ok true)
  )
)

(define-private (process-single-refund (index uint) (refund-data { game-id: uint, entry-fee: uint, player-count: uint }))
  (if (>= index (get player-count refund-data))
    refund-data
    (let
      (
        (player-opt (map-get? game-player-list { game-id: (get game-id refund-data), index: index }))
      )
      (match player-opt player
        (begin
          (if (> (get entry-fee refund-data) u0)
            (unwrap-panic (as-contract (stx-transfer? (get entry-fee refund-data) tx-sender player)))
            true
          )
          refund-data
        )
        refund-data
      )
    )
  )
)

(define-private (distribute-prizes (winners (list 10 principal)) (total-prize uint))
  (let
    (
      (winner-count (len winners))
      (prize-per-winner (/ total-prize winner-count))
      (distribution-data { prize: prize-per-winner, total-distributed: u0 })
    )
    (fold distribute-single-prize winners distribution-data)
    (ok true)
  )
)

(define-private (distribute-single-prize (winner principal) (acc { prize: uint, total-distributed: uint }))
  (if (> (get prize acc) u0)
    (begin
      (unwrap-panic (as-contract (stx-transfer? (get prize acc) tx-sender winner)))
      (merge acc { total-distributed: (+ (get total-distributed acc) (get prize acc)) })
    )
    acc
  )
)

(define-private (update-winner-stats (winners (list 10 principal)) (total-prize uint))
  (let
    (
      (winner-count (len winners))
      (prize-per-winner (if (> winner-count u0) (/ total-prize winner-count) u0))
    )
    (map update-winner-record winners)
    (ok true)
  )
)

(define-private (update-winner-record (winner principal))
  (unwrap-panic (record-game-completion winner true u0))
)

(define-read-only (get-game (game-id uint))
  (map-get? games game-id)
)

(define-read-only (get-player-data (game-id uint) (player principal))
  (map-get? game-players { game-id: game-id, player: player })
)

(define-read-only (get-current-game-id)
  (var-get game-counter)
)

(define-read-only (get-game-config (game-id uint))
  (let
    (
      (game (unwrap! (map-get? games game-id) none))
    )
    (some {
      min-players: (get min-players game),
      max-players: (get max-players game),
      target-range: (get target-range game),
      commit-end-block: (get commit-end-block game),
      reveal-end-block: (get reveal-end-block game)
    })
  )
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
