# Karma Card Game Simulation (Haskell)

## Overview

This project implements a **simulation of the Karma card game** in Haskell.
It models the full game logic, multiple player strategies, optional rule
extensions, and automated testing.

The system supports:

* Full card and game state modelling
* Multiple player strategies (Basic, Set-based, Smart)
* Game extensions (special rule variations)
* Game logging and history tracking
* Automated unit and property testing
* Tournament simulations between strategies

The main game logic is implemented in `Karma.hs`, while `KarmaTest.hs`
contains the automated tests.

---

# Game Model

The system models a complete card game environment including:

### Cards

Each card has:

* **Rank:** 2,3,4,5,6,7,8,9,10,J,Q,K,A
* **Suit:** Clubs, Diamonds, Hearts, Spades

```haskell
data Card = Card {rank :: Rank, suit :: Suit}
```

A full deck consists of **52 cards**.

---

### Players

Each player has:

* Hand cards
* Face-up cards
* Face-down cards
* A playing strategy

```haskell
data Player = Player
  { pId :: PlayerId
  , pName :: PlayerName
  , hand :: [Card]
  , faceUp :: [Card]
  , faceDown :: [Card]
  , pStrategy :: StrategyType
  }
```

---

### Game State

The game state stores everything needed to run the game:

* Players
* Draw pile
* Discard pile
* Burned piles
* Current player index
* Random generator
* Finishing order
* Active extensions

```haskell
data GameState = GameState
```

---

# Game Rules Implemented

Key rules of the Karma card game include:

### Legal Plays

A card can be played if:

* It has rank **≥ the top card**
* If top card is **7**, only cards ≤7 can be played
* Special cards **2, 8, 10** are always playable

```haskell
legalPlay :: Maybe Card -> Card -> Bool
```

---

### Special Cards

| Card   | Effect                                               |
| ------ | ---------------------------------------------------- |
| **2**  | Reset pile value                                     |
| **7**  | Next card must be ≤7                                 |
| **8**  | Transparent card (ignored when determining top card) |
| **10** | Burns the discard pile                               |

---

### Burning the Pile

A pile is burned if:

* A **10** is played
* **Four cards of the same rank** appear on top of the discard pile

Burned piles are stored for history tracking.

---

# Game Flow

1. Deck is shuffled
2. Each player receives:

   * 3 face-down cards
   * 3 face-up cards
   * 3 hand cards
3. Starting player is chosen based on the lowest card available
4. Players take turns playing cards
5. Players replenish their hand to **3 cards** if possible
6. The game ends when **only one player still has cards**

The main game loop is implemented in:

```haskell
gameLoop :: State GameState String
```

---

# Player Strategies

The project includes three AI strategies.

---

## 1. Basic Strategy

The player:

* Plays the **lowest legal card**
* Picks up the discard pile if no move is possible
* Randomly plays from face-down cards

---

## 2. Basic Set Strategy

Improves the basic strategy by:

* Playing **sets of the same rank**
* Preferring **larger sets**

Example:

```
5♥ 5♦ → played together
```

---

## 3. Smart Strategy

Uses a **heuristic scoring system** to evaluate moves.

The strategy considers:

* Number of cards played
* Card ranks
* Power cards (2,7,10)
* Future player advantage
* Special extensions
* Size of discard pile

Moves are scored using:

```haskell
scoreMove :: GameState -> Player -> Player -> Maybe Card -> Deck -> Int
```

The best move is selected using:

```haskell
chooseBestMove
```

---

# Optional Game Extensions

Extensions modify the base game rules.

### Reverse 8

```
ExtReverse8
```

Playing an **8** reverses the direction of play.

---

### Three 3s

```
ExtThree3s
```

Playing **three 3s** forces the next player to pick up the discard pile.

---

### Nine of Clubs

```
ExtNineClubs
```

Playing **9♣** steals a random card from the next player.

---

# Game Logging

The game can produce detailed logs of each turn.

Example log output:

```
---- Turn: Player1 ----
Hand: 5♣, 7♦
Played: 7♦
Discard pile after turn: 7♦
```

This functionality is implemented in:

```
gameLoopWithHistory
```

---

# Running a Game

Run a single simulation:

```haskell
playOneGame
```

Run a game with full history output:

```haskell
runOneGameWithHistory
```

Run a game with rule extensions:

```haskell
playOneGameStep4 [ExtReverse8, ExtNineClubs]
```

---

# Testing

Testing is implemented using:

* **HUnit** (unit testing)
* **QuickCheck** (property-based testing)

Located in:

```
KarmaTest.hs
```

The tests cover:

### Unit Tests

* Card legality
* Deck operations
* Player state transitions
* Burning rules
* Strategy behaviour
* Extensions

Example:

```haskell
test_legalPlay_emptyPile
test_apply8Reverse_flipsDirectionOddNumberOf8s
```

---

### Property Tests

QuickCheck properties ensure correctness over many random cases.

Examples:

```
legalPlay always true on empty pile
effectiveTopCard never returns an 8
shuffleDeck preserves cards
```

---

# Running Tests

Compile and run:

```bash
runhaskell KarmaTest.hs
```

Expected output:

```
Running HUnit tests...
Running QuickCheck properties...
```

---

# Project Structure

```
.
├── Karma.hs          # Main game logic
├── KarmaTest.hs      # Unit and property tests
├── README.md         # Project documentation
```

---

# Technologies Used

* **Haskell**
* **State Monad**
* **HUnit**
* **QuickCheck**

---

# Learning Goals

This project demonstrates:

* Functional game modelling
* State monad usage
* AI strategy design
* Property-based testing
* Simulation of stochastic systems
