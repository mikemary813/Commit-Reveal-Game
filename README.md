# 🎯 Commit-Reveal Game

A decentralized guessing game built on Stacks blockchain that demonstrates the commit-reveal cryptographic scheme to prevent cheating and ensure fair play.

## 🎮 How It Works

The game uses a two-phase approach to ensure fairness:

1. **🔒 Commit Phase**: Players submit encrypted guesses (hashes) without revealing their actual numbers
2. **🔓 Reveal Phase**: Players reveal their original numbers and nonces to prove their commits
3. **🏆 Winner Selection**: The player whose number is closest to a randomly generated target wins the prize pool

## 🚀 Game Flow

### Phase 1: Setup & Commit
- 👤 Any player can create a new game with an entry fee
- 🎫 Players join by paying the entry fee (2-10 players max)
- 🤐 Players commit their guesses as hashes during the commit phase (144 blocks)
- 🔐 Guesses remain secret and tamper-proof

### Phase 2: Reveal & Win
- 📢 After commit phase ends, players reveal their original numbers + nonces
- ✅ Smart contract verifies that revealed values match the committed hashes
- 🎲 Target number is generated based on block height and game ID
- 🥇 Player closest to target number wins the entire prize pool

## 🛠 Contract Functions

### Public Functions

| Function | Description |
|----------|-------------|
| `create-game(entry-fee)` | 🎯 Create a new game with specified entry fee |
| `join-game(game-id)` | 🎫 Join an existing game by paying entry fee |
| `commit-answer(game-id, hash)` | 🔒 Submit encrypted guess during commit phase |
| `reveal-answer(game-id, number, nonce)` | 🔓 Reveal original guess during reveal phase |
| `finalize-game(game-id)` | 🏁 Determine winner and distribute prize |

### Read-Only Functions

| Function | Description |
|----------|-------------|
| `get-game(game-id)` | 📊 Get game information |
| `get-player-data(game-id, player)` | 👤 Get player's game data |
| `generate-commit-hash(number, player, nonce)` | 🔐 Generate hash for committing |
| `get-game-status(game-id)` | 📈 Check current game phase |
| `can-reveal(game-id)` | ⏰ Check if reveal phase is active |
| `can-finalize(game-id)` | 🏁 Check if game can be finalized |

## 💡 Usage Example

### Creating and Playing a Game

````bash
# Create a game with 1000 microSTX entry fee
clarinet console
(contract-call? .commit-reveal-game

