module Karma where

import Control.Monad
import Control.Monad.State
import Data.List
import Data.Monoid
import Data.Ord
import System.Random

-- Cards
data Suit = Clubs | Diamonds | Hearts | Spades
  deriving (Eq, Ord, Enum, Bounded, Show, Read)

data Rank = R2 | R3 | R4 | R5 | R6 | R7 | R8 | R9 | R10 | RJ | RQ | RK | RA
  deriving (Eq, Ord, Enum, Bounded, Show, Read)

data Card = Card {rank :: Rank, suit :: Suit}
  deriving (Eq, Show, Read)

type Deck = [Card]

type Pile = [Card]

-- Players
type PlayerId = Int

type PlayerName = String

data Player = Player
  { pId :: PlayerId,
    pName :: PlayerName,
    hand :: [Card],
    faceUp :: [Card],
    faceDown :: [Card],
    pStrategy :: StrategyType
  }
  deriving (Show)

-- Game state
data GameState = GameState
  { players :: [Player], -- clockwise order
    currentIx :: Int, -- index into players
    drawPile :: Deck,
    discardPile :: Pile,
    burnedPiles :: [Pile],
    rng :: StdGen,
    finishedOrder :: [PlayerId],
    lastPlayedCard :: Maybe [Card],
    activeExts :: [Extension],
    direction :: Int,
    endedbyTurnLimit :: Bool
  }
  deriving (Show)

-- Which zone the player is currently playing from
data Stage = FromHand | FromFaceUp | FromFaceDown
  deriving (Eq, Show)

-- Which strategy a player uses
data StrategyType = StratBasic | StratBasicSets | StratSmart
  deriving (Eq, Show)

-- Different extension rules we can toggle
data Extension = ExtReverse8 | ExtThree3s | ExtNineClubs
  deriving (Eq, Show)

-- mapping suits to actual symbol for better readability
suitSymbol :: Suit -> String
suitSymbol Clubs = "♣"
suitSymbol Spades = "♠"
suitSymbol Hearts = "♥"
suitSymbol Diamonds = "♦"

-- Showing ranks as actual numbers
rankString :: Rank -> String
rankString r = case r of
  R2 -> "2"
  R3 -> "3"
  R4 -> "4"
  R5 -> "5"
  R6 -> "6"
  R7 -> "7"
  R8 -> "8"
  R9 -> "9"
  R10 -> "10"
  RJ -> "J"
  RQ -> "Q"
  RK -> "K"
  RA -> "A"

--------------------------------------------------------------------------------
-- Step 1
--------------------------------------------------------------------------------
{-
  legalPlay:
  Returns True if the given card may be played on top of the current top card
  of the discard pile.
  The Maybe Card parameter should already have transparent 8s removed.
-}
legalPlay :: Maybe Card -> Card -> Bool
legalPlay mTop candidate
  | isAlwaysLegalRank r = True
  | rankAllowed mTop r = True
  | otherwise = False
  where
    r = rank candidate

{-
  isAlwaysLegalRank:
  A helper function that returns true for the ranks that may always be played
  regardless of the pile.
-}
isAlwaysLegalRank :: Rank -> Bool
isAlwaysLegalRank R2 = True
isAlwaysLegalRank R8 = True
isAlwaysLegalRank R10 = True
isAlwaysLegalRank _ = False

{-
  effectiveTopCard:
  Given the current discard pile (top card at the head of the list), returns the
  effective top card for rule checking ignoring any 8s.
-}
effectiveTopCard :: Pile -> Maybe Card
effectiveTopCard [] = Nothing
effectiveTopCard (c : cs)
  | rank c == R8 = effectiveTopCard cs -- Skip 8s
  | otherwise = Just c -- first non 8 is the effective top

{-
  isSevenTop:
  A helper function that returns True if the effective top card is 7, false otherwise.
-}
isSevenTop :: Maybe Card -> Bool
isSevenTop Nothing = False
isSevenTop (Just card) = rank card == R7

{-
  rankAllowed:
  A helper function that returns True if that rank is allowed by the normal rules, given
  the effective top card and a candidate rank.
  if top is effective top = 7 then only ranks <= 7 are allowed
  otherwise only ranks >= top rank are allowed
-}
rankAllowed :: Maybe Card -> Rank -> Bool
rankAllowed Nothing r = True
rankAllowed (Just topCard) r
  | isSevenTop (Just topCard) = r <= R7
  | otherwise = r >= rank topCard

{-
  validPlays:
  Given the effective top card and a Deck of candidate cards, return the sublist of
  cards that are legal to play.
-}
validPlays :: Maybe Card -> Deck -> Deck
validPlays mTop deck = filter (legalPlay mTop) deck

{-
  dealCards:
  Runs in the GameState which takes an Int which is the number of cards to deal and
  returns a Deck of dealt cards.
  Split into (dealt, remaining) and updates the drawPile in GameState to remaining.
  Returns the dealt cards.
-}
dealCards :: Int -> State GameState Deck
dealCards n = do
  gs <- get
  let (dealt, remaining) = splitAt n (drawPile gs)
  put (gs {drawPile = remaining})
  return dealt

{-
  giveWastePileTo:
  Given a player is unable to make a legal play, this modifies the GameState so
  that the player's hand gets the discard pile and the discard pile is cleared.
  Uses givePileTo to update only the matching player.
-}
giveWastePileTo :: Player -> State GameState ()
giveWastePileTo player = do
  gs <- get
  let pid = pId player
      pile = discardPile gs
      oldPlayers = players gs
      newPlayers = map (givePileTo pid pile) oldPlayers
  put (gs {players = newPlayers, discardPile = []})

{-
  givePileTo:
  A helper function where if a player's id matches with the target pid, add the pile
  to their hand and leave other players unchanged.
-}
givePileTo :: PlayerId -> Pile -> Player -> Player
givePileTo pid pile pl
  | pId pl == pid = pl {hand = hand pl ++ pile}
  | otherwise = pl

{-
  replenishCards:
  Given a player has fewer than 3 cards and the draw pile is not empty, they draw cards
  until their hand contains exactly 3 cards or the draw pile is empty.
-}
replenishCards :: Player -> State GameState ()
replenishCards player = do
  gs <- get
  let pid = pId player
      oldPlayers = players gs
      currentHand = hand player
      needed = 3 - length currentHand

  if needed <= 0
    then return () -- hand already has 3 or more cards
    else do
      drawn <- dealCards needed -- draw as many as available
      gs' <- get
      let oldPlayers' = players gs'
          newPlayers = map (addCards pid drawn) oldPlayers'
      put (gs' {players = newPlayers})

{-
  addCards:
  A helper function which adds drawn cards to the correct player's hand
-}
addCards :: PlayerId -> [Card] -> Player -> Player
addCards pid drawn pl
  | pId pl == pid = pl {hand = hand pl ++ drawn}
  | otherwise = pl

{-
  shuffleDeck:
  Given a random generator and a deck, returns a shuffled version of the deck
  It repeatedly pic a random index in the deck, removes that card and recurse
  with the updated generator and deck.
-}
shuffleDeck :: StdGen -> Deck -> Deck
shuffleDeck _ [] = []
shuffleDeck gen deck =
  let (i, gen') = randomR (0, length deck - 1) gen
      picked = deck !! i
      rest = take i deck ++ drop (i + 1) deck
   in picked : shuffleDeck gen' rest

--------------------------------------------------------------------------------
-- Step 2
--------------------------------------------------------------------------------
{-
  currentEffectiveTop:
  Effectve top card of the discard pile for the whole GameState.
  This function was implemented to improve code readability.
-}
currentEffectiveTop :: GameState -> Maybe Card
currentEffectiveTop gs = effectiveTopCard (discardPile gs)

{-
  getCurrentPlayer:
  A pure helper function to get the current player from the GameState
-}
getCurrentPlayer :: GameState -> Player
getCurrentPlayer gs = players gs !! currentIx gs

{-
  replacePlayer:
  A pure helper function which writes back an updated player matched by
  pId inside a list of players. it keeps the ordering of players but swaps
  the one w matching pId and leaves others unchanged.
-}
replacePlayer :: Player -> [Player] -> [Player]
replacePlayer p ps = map (\q -> if pId q == pId p then p else q) ps

{-
  putCurrentPlayer:
  A monadic function which writes back an updated current player. Basically
  a monadic versio of replacePlayer for the current player.
-}
putCurrentPlayer :: Player -> State GameState ()
putCurrentPlayer p = do
  gs <- get
  let ps' = replacePlayer p (players gs)
  put (gs {players = ps'})

{-
  playerStage:
  A pure helper function which decide which stage the player is in
  - if you have cards in hand, stage is FromHand
  - else if hand is empty, draw pile is empty and face up is non-empty
    stage is FromFaceUp
  - otherwise stage is FromFaceDown
-}
playerStage :: Player -> GameState -> Stage
playerStage p gs
  | not (null (hand p)) = FromHand
  | null (hand p)
      && null (drawPile gs)
      && not (null (faceUp p)) =
      FromFaceUp
  | otherwise = FromFaceDown

{-
  lowestCard:
  Gives lowest card in a non-empty deck by comparing rank
-}
lowestCard :: Deck -> Card
lowestCard = minimumBy (comparing rank)

{-
  maxTurns:
  A constant defining the maximum number of turns to prevent infinite loops
-}
maxTurns :: Int
maxTurns = 1000 -- forced termination limit

{-
  basicStrategy:
  This function determines which cards the current player intends to play by
  identifying the player's current stage and then selects an appropriate card.
-}
basicStrategy :: State GameState Deck
basicStrategy = do
  gs <- get
  let p = getCurrentPlayer gs
      top = currentEffectiveTop gs
      stage = playerStage p gs
  case stage of
    -- Stage 1: play from hand if possible
    FromHand ->
      let legal = validPlays top (hand p)
       in if null legal
            then return []
            else return [lowestCard legal]
    -- Stage 2: draw pile empty, play from face-up
    FromFaceUp ->
      let legal = validPlays top (faceUp p)
       in if null legal
            then return [] -- this is interpreted as no legal move
            else return [lowestCard legal]
    -- Stage 3: no hand or face-up: choose random faceDown
    FromFaceDown ->
      let fd = faceDown p
       in if null fd
            then return []
            else do
              let gen0 = rng gs
                  (ix, gen1) = randomR (0, length fd - 1) gen0
                  chosen = fd !! ix -- randomly chosen card from face down
              put (gs {rng = gen1}) -- update rng in GameState
              return [chosen]

{-
  removeCards:
  Remove each card in the first deck from the second deck one occurence at a time
-}
removeCards :: Deck -> Deck -> Deck
removeCards cs xs = foldl (flip delete) xs cs

{-
  fourOfAKindOnTop:
  Checks if the effective top of the discard pile should burn due to
  four of a kind rule by looking at a run of same rank cards from the top.
-}
fourOfAKindOnTop :: Pile -> Bool
fourOfAKindOnTop pile =
  let top8s = takeWhile ((== R8) . rank) pile
   in if length top8s >= 4
        then True -- all four are 8s: burn
        else case dropWhile ((== R8) . rank) pile of
          [] -> False
          (c : cs) ->
            let r = rank c
                -- top run of cards matching rank r or 8
                segment = takeWhile (\d -> rank d == r || rank d == R8) (c : cs)
                -- count only the cards of rank r
                countR = length (filter ((== r) . rank) segment)
             in countR >= 4 -- burn if 4 or more of rank r

{-
  applyAfterPlayEffects:
  This function applies any special effects after a successful play. Which is
  burning a pile if a 10 was played or if there was any four of a kind on top.
  Later this will also handle other extension rules.
-}
applyAfterPlayEffects :: Player -> Deck -> State GameState ()
applyAfterPlayEffects _ played = do
  gs <- get
  let pile = discardPile gs
      hasTen = any (\c -> rank c == R10) played
      burnNow = hasTen || fourOfAKindOnTop pile
  if burnNow
    then do
      let burned = burnedPiles gs ++ [pile] -- keep history of burned piles
      put (gs {discardPile = [], burnedPiles = burned})
    else return ()

  -- other side effects from extensions
  apply8Reverse played
  applyThree3s played
  apply9Clubs played

{-
  checkPlayerFinishedById:
  A function that checks if the player with this id has no cards left and add
  them to the finishedOrder
-}
checkPlayerFinishedById :: PlayerId -> State GameState ()
checkPlayerFinishedById pid = do
  gs <- get
  let ps = players gs
      mPl = find (\pl -> pId pl == pid) ps
      fins = finishedOrder gs
  case mPl of
    Nothing ->
      return () -- player not found, should not happen normally
    Just pl ->
      -- check if player has no cards left: finished condition
      if null (hand pl)
        && null (faceUp pl)
        && null (faceDown pl)
        && not (pid `elem` fins) -- avoid duplicates
        then put (gs {finishedOrder = fins ++ [pid]})
        else return ()

{-
  nextTurn:
  This function moves currentIx to the next player in the list. clockwise at
  normal, counter-clockwise if direction is -1 if the extension is active.
-}
nextTurn :: State GameState ()
nextTurn = do
  gs <- get
  let n = length (players gs)
  if n == 0
    then return ()
    else do
      let ix = currentIx gs
          dir = direction gs
          ix' = (ix + dir) `mod` n -- direction maybe flipped by extension
      put (gs {currentIx = ix'})

{-
  handleNoPlay:
  This funtion handles the case where the strategy returns [] (no move).
-}
handleNoPlay :: Player -> Stage -> StrategyType -> State GameState ()
handleNoPlay p stage strat = do
  gs <- get
  case stage of
    -- Stage 1
    FromHand -> do
      giveWastePileTo p
      gs' <- get
      put (gs' {lastPlayedCard = Nothing})
      nextTurn

    -- Stage 2
    FromFaceUp -> do
      let fu = faceUp p
      -- if no faceup cards left, pick up waste pile
      if null fu
        then do
          giveWastePileTo p
          gs' <- get
          put (gs' {lastPlayedCard = Nothing})
          nextTurn
        else do
          -- if there are face up cards but none are legal, choose according to
          -- strategy and put it in the discard pile
          let chosen :: Deck
              chosen =
                case strat of
                  StratBasic ->
                    [lowestCard fu]
                  StratBasicSets ->
                    case groupByRank fu of
                      [] -> [lowestCard fu]
                      (g : _) -> g
                  -- here smart strategy behaves like basic sets strategy
                  StratSmart ->
                    case groupByRank fu of
                      [] -> [lowestCard fu]
                      (g : _) -> g

              -- updating the discard pile and removing chosen cards from face up
              (p', newDiscard) =
                let newFaceUp = removeCards chosen (faceUp p)
                 in ( p {faceUp = newFaceUp},
                      chosen ++ discardPile gs
                    )
              ps' = replacePlayer p' (players gs)

          put
            ( gs
                { players = ps',
                  discardPile = newDiscard,
                  lastPlayedCard = Just chosen
                }
            )

          -- Apply special effects, and the player picks up discard pile
          applyAfterPlayEffects p' chosen

          gsAfter <- get
          let pAfter = getCurrentPlayer gsAfter
          giveWastePileTo pAfter
          gsAFter2 <- get
          put (gsAFter2 {lastPlayedCard = Nothing}) -- reset last played card
          nextTurn

    -- Stage 3: just pick up the discard pile if illegal
    -- playChosen chcecks if its illegal
    FromFaceDown -> do
      giveWastePileTo p
      gs' <- get
      put (gs' {lastPlayedCard = Nothing})
      nextTurn

{-
  playChosen:
  This function actually applies the chosen set of cards to the state.
-}
playChosen :: Player -> Stage -> Deck -> State GameState ()
playChosen p stage chosen = do
  gs <- get
  -- Effective top card before this play
  let topBefore = currentEffectiveTop gs

  -- Remove chosen cards from the appropriate zone and update the discard pile
  let (p', newDiscard) =
        case stage of
          FromHand ->
            let newHand = removeCards chosen (hand p)
             in (p {hand = newHand}, chosen ++ discardPile gs)
          FromFaceUp ->
            let newFaceUp = removeCards chosen (faceUp p)
             in (p {faceUp = newFaceUp}, chosen ++ discardPile gs)
          FromFaceDown ->
            let newFaceDown = removeCards chosen (faceDown p)
             in (p {faceDown = newFaceDown}, chosen ++ discardPile gs)

      -- p' = updated player after the play
      -- ps' = updated list of players (old p replaced by p')
      ps' = replacePlayer p' (players gs)

  -- Write updated player and discard pile back into the state
  put
    ( gs
        { players = ps',
          discardPile = newDiscard,
          lastPlayedCard = Just chosen
        }
    )

  -- Apply special effects
  applyAfterPlayEffects p' chosen

  -- Replenish hand if we just played from hand and there are cards to draw
  gsAfter <- get
  when (stage == FromHand && not (null (drawPile gsAfter))) $
    replenishCards p'

  -- After replenishment enforece facedown rule: if revealed card is illegal
  -- give waste pile to player
  gsFinal <- get
  when (stage == FromFaceDown) $ do
    let illegal =
          case chosen of
            (c : _) -> not (legalPlay topBefore c)
            [] -> False
    when illegal $ do
      -- find upto-date version of thus player and give them the waste pile
      let mPl = find (\pl -> pId pl == pId p') (players gsFinal)
      case mPl of
        Nothing -> return ()
        Just plNow -> do
          giveWastePileTo plNow
          gsAfterPickup <- get
          put (gsAfterPickup {lastPlayedCard = Nothing})

  -- re-check if player has finished and advance turn
  gsEnd <- get
  let mEnd = find (\pl -> pId pl == pId p') (players gsEnd)
  case mEnd of
    Nothing -> nextTurn
    Just plEnd -> do
      checkPlayerFinishedById (pId plEnd)
      nextTurn

{-
  applyStrategy:
  This function runs one full turn for the current player. if aplayer
  is not done, strategy is used to choose a move. no move triggers
  handleNoPlay and valid move goes through playChosen.
-}
applyStrategy :: State GameState ()
applyStrategy = do
  gs <- get
  let p = getCurrentPlayer gs
      st = playerStage p gs
      strtg = pStrategy p
      fins = finishedOrder gs

  -- if a player has finished, skip their turn entirely
  if pId p `elem` fins
    then nextTurn
    else do
      -- Ask the strategy what this player wants to play
      chosen <- case strtg of
        StratBasic -> basicStrategy
        StratBasicSets -> basicStrategySets
        StratSmart -> smartStrategy

      -- no chosen move handled by handleNoPlay
      if null chosen
        then
          handleNoPlay p st strtg
        else do
          -- fetch current player before applying the play
          gs' <- get
          let p' = getCurrentPlayer gs'
              st' = playerStage p' gs'

          -- apply the chosen play
          playChosen p' st' chosen

{-
  playerHasCards:
  This funtion returns True if the player still has any cards in hand, face up
  or face down.
-}
playerHasCards :: Player -> Bool
playerHasCards p = not (null (hand p) && null (faceUp p) && null (faceDown p))

{-
  activePlayers:
  Returns a list of all players who still have cards (who are still active).
-}
activePlayers :: GameState -> [Player]
activePlayers gs =
  let fins = finishedOrder gs
   in filter (\p -> playerHasCards p && pId p `notElem` fins) (players gs)

{-
  gameFinished:
  Returns true if there is at most one active player left.
-}
gameFinished :: GameState -> Bool
gameFinished gs = length (activePlayers gs) <= 1

{-
  lookupName:
  FInd a player's name by their player id if possible
-}
lookupName :: PlayerId -> GameState -> Maybe PlayerName
lookupName pid gs = pName <$> find (\pl -> pId pl == pid) (players gs)

{-
  winnerName:
  Decide a winner's name.
  If finishedOrder is non-empty the first finished player is treated as winner.
  otherwise if exactly one active player remains their name is used.
-}
winnerName :: GameState -> String
winnerName gs =
  case finishedOrder gs of
    (pid : _) ->
      case lookupName pid gs of
        Just name -> name
        Nothing -> "Player" ++ show pid
    [] ->
      -- No one has finished: fall back to any remaining active players
      case activePlayers gs of
        (p : _) -> pName p
        [] -> "Unknown"

{-
  gameSummary:
  Build a simple summary string once the game has finished.
-}
gameSummary :: GameState -> String
gameSummary gs =
  let fins = finishedOrder gs

      -- Helper: lookup a player's name safely
      nameFor pid =
        case lookupName pid gs of
          Just n -> n
          Nothing -> "Player " ++ show pid

      -- Names in order players finished
      finishedNames = map nameFor fins

      -- Remaining active players
      remaining = activePlayers gs

      -- Winner: first to finish; if none finished, fall back to any active player
      winner =
        case fins of
          (pid : _) -> nameFor pid
          [] ->
            case remaining of
              (p : _) -> pName p
              [] -> "Unknown"

      -- Loser: last player still holding cards (at end there should be <= 1)
      loser =
        case remaining of
          (p : _) -> pName p
          [] ->
            case reverse fins of
              (lastPid : _) -> nameFor lastPid
              [] -> "None"

      -- Finishing order line
      orderLine =
        if null finishedNames
          then "Finishing order: (none yet)"
          else "Finishing order: " ++ intercalate ", " finishedNames
   in orderLine
        ++ "\nWinner: "
        ++ winner
        ++ "\nLoser: "
        ++ loser

{-
  enforceTurnLimitFinishingOrder:
  When we hit the turn limit it extends finishedOrder so that all reamining active
  players are added in order of fewest total cards then mark the game ended by the
  turn limit.
-}
enforceTurnLimitFinishingOrder :: State GameState ()
enforceTurnLimitFinishingOrder = do
  gs <- get
  let fins = finishedOrder gs
      ps = players gs
      -- still in game and not in finishedOrder
      active =
        filter (\p -> playerHasCards p && pId p `notElem` fins) ps

      totalCards p = length (hand p) + length (faceUp p) + length (faceDown p)

      -- players with fewer cards are "ahead"
      sortedActive =
        sortBy (comparing totalCards) active

      newOrder = fins ++ map pId sortedActive

  put (gs {finishedOrder = newOrder, endedbyTurnLimit = True})

{-
  gameLoop:
  This is the main game controller. this repeatedly applies a turn
  (applyStrategy) until the game is finished.
-}
gameLoop :: State GameState String
gameLoop = go 0
  where
    go :: Int -> State GameState String
    go k = do
      gs <- get
      if gameFinished gs
        -- normal termination
        then return (gameSummary gs)
        else
          if k >= maxTurns
            then do
              -- forced termination
              enforceTurnLimitFinishingOrder
              gs' <- get
              return (gameSummary gs')
            else do
              applyStrategy
              go (k + 1)

{-
  openingRanks:
  Priority order of ranks to search for an opening card.
-}
openingRanks :: [Rank]
openingRanks = [R3 .. RA] ++ [R2]

{-
  playersWithRank:
  For a given rank return the indices of players whose hand contains at least
  one card of that rank.
-}
playersWithRank :: Rank -> [Player] -> [Int]
playersWithRank r ps =
  [ix | (ix, p) <- zip [0 ..] ps, any (\c -> rank c == r) (hand p)]

{-
  findOpeningRank:
  Scan openingRanks and return the first rank that appear in any players hand
  if there is one.
-}
findOpeningRank :: [Player] -> Maybe Rank
findOpeningRank ps = go openingRanks
  where
    go [] = Nothing
    go (r : rs) =
      if null (playersWithRank r ps)
        then go rs
        else Just r

{-
  chooseOpeningCard:
  Given a target rank and a deck, remove one card of that rank and return
  (ChosenCard, remainingDeck) while assuming such a card exsists.
-}
chooseOpeningCard :: Rank -> Deck -> (Card, Deck)
chooseOpeningCard r deck =
  let (before, rest) = break (\c -> rank c == r) deck
   in case rest of
        [] -> error "rank not found in deck"
        (c : after) -> (c, before ++ after)

{-
  This function chooses the starting player and makes an opening play by
  finding the lowest rank that appears in any player's hand and among the
  players holding that rank, pick one using rng and set currentIx to that
  player's index and then make the opening play
-}
chooseStartingPlayer :: State GameState ()
chooseStartingPlayer = do
  gs <- get
  let ps = players gs

  case findOpeningRank ps of
    Nothing ->
      return () -- if no legal opening card found then leave state unchanged
    Just r -> do
      let candidateIx = playersWithRank r ps
      case candidateIx of
        [] ->
          return ()
        _ -> do
          let gen0 = rng gs
              (pos, gen1) = randomR (0, length candidateIx - 1) gen0
              startIx = candidateIx !! pos
              startPlayer = ps !! startIx
              (card, hand') = chooseOpeningCard r (hand startPlayer)
              startPlayer' = startPlayer {hand = hand'}
              ps' = replacePlayer startPlayer' ps
              newDiscard = card : discardPile gs

          put
            ( gs
                { players = ps',
                  currentIx = startIx,
                  discardPile = newDiscard,
                  rng = gen1
                }
            )

{-
  dealPlayer:
  Given a player id, name, and a deck deal 3 of each face down, face up and
  hand cards in that order and return (player, remainingDeck)
-}
dealPlayer :: PlayerId -> PlayerName -> StrategyType -> Deck -> (Player, Deck)
dealPlayer pid name strat deck0 =
  let (faceDownCards, deck1) = splitAt 3 deck0
      (faceUpCards, deck2) = splitAt 3 deck1
      (handCards, deck3) = splitAt 3 deck2
      player =
        Player
          { pId = pid,
            pName = name,
            hand = handCards,
            faceUp = faceUpCards,
            faceDown = faceDownCards,
            pStrategy = strat
          }
   in (player, deck3)

{-
  initGameState:
  Build an initial GameState with 3 players using basicStrategy for everyone
  with 3 of each face down, face up and hand cards. This is a wrapper that
  creates a game with no extension rules active delegating to
  initGameStateWithExt.
-}
initGameState :: StdGen -> GameState
initGameState gen = initGameStateWithExt gen []

{-
  initGameStateWithExt:
  Same as above but with extension rules enables, stored in the GameState
  through activeExts field.
-}
initGameStateWithExt :: StdGen -> [Extension] -> GameState
initGameStateWithExt gen ext =
  let fullDeck = [Card r s | r <- [R2 .. RA], s <- [Clubs .. Spades]]

      -- 2 independent generators, one for shuffling and one for the game
      (genSuffle, genGame) = split gen

      shuffled = shuffleDeck genSuffle fullDeck

      (p1, d1) = dealPlayer 0 "Player1" StratBasic shuffled
      (p2, d2) = dealPlayer 1 "Player2" StratBasic d1
      (p3, d3) = dealPlayer 2 "Player3" StratBasic d2
   in GameState
        { players = [p1, p2, p3],
          currentIx = 0,
          drawPile = d3,
          discardPile = [],
          burnedPiles = [],
          rng = genGame,
          finishedOrder = [],
          lastPlayedCard = Nothing,
          activeExts = ext,
          direction = 1,
          endedbyTurnLimit = False
        }

{-
  playOneGame:
  Builds an initial GameState with 3 players, runs chooseStartingPlayer and
  then gameLoop once, and prints the final winner summary.
-}
playOneGame :: IO ()
playOneGame = do
  gen <- newStdGen
  let initialState = initGameState gen
      summary =
        evalState
          ( do
              chooseStartingPlayer
              gameLoop
          )
          initialState
  putStrLn summary

--------------------------------------------------------------------------------
-- Step 3
--------------------------------------------------------------------------------
{-
  groupByRank:
  Group a deck into non-empty lists of cards that share the same rank where the
  outer list is sorted in ascending order of rank.
-}
groupByRank :: Deck -> [[Card]]
groupByRank deck =
  let sorted = sortBy (comparing rank) deck -- ensure rank sorted lists
   in groupBy (\c1 c2 -> rank c1 == rank c2) sorted

{-
  legalSets:
  Given the effective top card and a list of same rank groups, keep only thise
  sets whose rank would be legal to play
-}
legalSets :: Maybe Card -> [[Card]] -> [[Card]]
legalSets mTop =
  filter isLegalGroup
  where
    isLegalGroup [] = False
    isLegalGroup (c : _) = legalPlay mTop c -- all cards share rank of head

{-
  largestLegalSet:
  From a non empty list of legal groups, choose the best set to play.
  Preferences:
    - Larger sets over smaller sets
    - if sizes tie choose the group with the lowest rank
-}
largestLegalSet :: [[Card]] -> [Card]
largestLegalSet [] = []
largestLegalSet (g : gs) = foldl pickBetter g gs
  where
    pickBetter best cand
      | length cand > length best = cand
      | length cand < length best = best
      | otherwise =
          case (best, cand) of
            (b : _, c : _) ->
              if rank c < rank b then cand else best
            _ ->
              best -- if either group is unexpectedly empty keep curretn best

{-
  basicStrategySets:
  A vriant of basicStrategy where in the hand and face up stage, plays the
  largest legal set of same rank cards instead of single lowest card. And in
  the face down it behvaes like basicStrategy
-}
basicStrategySets :: State GameState Deck
basicStrategySets = do
  gs <- get
  let p = getCurrentPlayer gs
      top = currentEffectiveTop gs
      stage = playerStage p gs
  case stage of
    FromHand ->
      let legalSingles = validPlays top (hand p)
          groups = groupByRank legalSingles -- only group cards that are legal
          legalGroups = legalSets top groups
       in if null legalGroups
            then return [] -- no legal play from hand
            else return (largestLegalSet legalGroups)
    FromFaceUp ->
      let legalSingles = validPlays top (faceUp p)
          groups = groupByRank legalSingles
          legalGroups = legalSets top groups
       in if null legalGroups
            then return []
            else return (largestLegalSet legalGroups)
    FromFaceDown ->
      let fd = faceDown p
       in if null fd
            then return []
            else do
              let gen0 = rng gs
                  (ix, gen1) = randomR (0, length fd - 1) gen0
                  chosen = fd !! ix
              put (gs {rng = gen1})
              return [chosen]

{-
  showCardShort:
  A function which shows a readable representation of a single card
-}
showCardShort :: Card -> String
showCardShort (Card r s) = rankString r ++ suitSymbol s

{-
  showDeckShort:
  Show a deck as a comma separated list off short card strings
-}
showDeckShort :: Deck -> String
showDeckShort [] = "(Empty)"
showDeckShort cs = intercalate ", " (map showCardShort cs)

{-
  showPileShort:
  Wraps to show the discard pile.
-}
showPileShort :: Pile -> String
showPileShort = showDeckShort

{-
  describePlayerState:
  Describe the current player's visible state for logging. It shows, name,
  stage, hand, face up and no. of face down cards.
-}
describePlayerState :: Player -> Stage -> String
describePlayerState p stage =
  "Player "
    ++ pName p
    ++ " ("
    ++ show stage
    ++ ")\n"
    ++ " Hand: "
    ++ showDeckShort (hand p)
    ++ "\n"
    ++ " Face up: "
    ++ showDeckShort (faceUp p)
    ++ "\n"
    ++ " Face down: "
    ++ show (length (faceDown p))
    ++ " card(s)"

{-
  playerFinishedMessage:
  Message for when a player has just finished and left the game.
-}
playerFinishedMessage :: GameState -> PlayerId -> String
playerFinishedMessage gs pid =
  case lookupName pid gs of
    Just name -> "Player " ++ name ++ " has finished and left the game."
    Nothing -> "Player with id " ++ show pid ++ " has finished and left the game."

{-
  describeStart:
  A function which describes the starting player and the opening move.
-}
describeStart :: GameState -> String
describeStart gs =
  let p = getCurrentPlayer gs
      pile = discardPile gs
      opening =
        case pile of
          [] -> "(no opening move recorded)"
          (c : _) -> showCardShort c
   in "Starting player: "
        ++ pName p
        ++ " | Opening move: "
        ++ opening

{-
  oneTurnHistory:
  Run a single turn with applyStrategy and returning a list of log lines
  describing the history of the turn.
-}
oneTurnHistory :: State GameState [String]
oneTurnHistory = do
  gsBefore <- get
  let p = getCurrentPlayer gsBefore
      finsBefore = finishedOrder gsBefore

  -- If a player has already finished skip loggin that turn.
  if pId p `elem` finsBefore
    then do
      applyStrategy
      return [] -- no history found for skipped turns
    else do
      let st = playerStage p gsBefore
          pileBefore = discardPile gsBefore
          burnedBefore = length (burnedPiles gsBefore)

          headerLine = "---- Turn: " ++ pName p ++ " ----"
          playerLine = describePlayerState p st
          discardLine =
            "Discard pile before this turn: "
              ++ showPileShort pileBefore

      applyStrategy

      gsAfter <- get
      let pileAfter = discardPile gsAfter
          finsAfter = finishedOrder gsAfter
          burnedAfter = length (burnedPiles gsAfter)

          -- If a card was played this turn
          playedLines =
            case lastPlayedCard gsAfter of
              Nothing -> []
              Just cs ->
                if null cs
                  then []
                  else ["Played: " ++ showDeckShort cs]

          -- If the pile burned
          burnedLines =
            if burnedAfter > burnedBefore
              then ["Pile burned."]
              else []

          -- If the player have no legal play
          pickupLines =
            if not (null pileBefore)
              && null pileAfter
              && burnedAfter
                == burnedBefore
              && lastPlayedCard gsAfter
                == Nothing
              then
                [ pName p
                    ++ " has no legal play and picks up the discard pile."
                ]
              else
                []

          -- players that newly entered finishedOrder after the current turn
          newFinished = filter (`notElem` finsBefore) finsAfter
          finishedLines = map (playerFinishedMessage gsAfter) newFinished

          discardAfterLine =
            "Discard pile after turn: " ++ showPileShort pileAfter

      return
        ( [headerLine, playerLine, discardLine]
            ++ playedLines
            ++ burnedLines
            ++ pickupLines
            ++ [discardAfterLine]
            ++ finishedLines
        )

{-
  gameLoopWithHistory:
  This function is similar to gameLoop but accumulates a detailed textual
  history of the game.
-}
gameLoopWithHistory :: State GameState String
gameLoopWithHistory = do
  -- Initial header after chooseStartingPlayer
  gs0 <- get
  let startLine = describeStart gs0
  loop 0 [startLine]

{-
  loop:
  This is a helper function which is a recursive loop that threads an accumulator
  of log lines
-}
loop :: Int -> [String] -> State GameState String
loop k logs = do
  gs <- get
  if gameFinished gs
    then do
      let finalLines =
            logs
              ++ ["", "Final standings:"]
              ++ [gameSummary gs]
      return (unlines finalLines)
    else
      if k >= maxTurns
        then do
          enforceTurnLimitFinishingOrder
          gs' <- get
          let finalLines =
                logs
                  ++ ["", "Final standings (ended by turn limit):"]
                  ++ [gameSummary gs']
          return (unlines finalLines)
        else do
          turnLines <- oneTurnHistory
          loop (k + 1) (logs ++ turnLines)

{-
  runOneGameWithHistory:
  Builds an initial GamState with 3 players, 2 with basicStrategy and one with
  basicStrategySets and runs gameLoopWithHistory and prints history of one game.
-}
runOneGameWithHistory :: IO ()
runOneGameWithHistory = do
  gen <- newStdGen
  let baseState = initGameState gen
      ps0 = players baseState

      -- Ensure we have three players and assign strategies
      ps1 = case ps0 of
        [p1, p2, p3] ->
          [ p1 {pStrategy = StratBasic},
            p2 {pStrategy = StratBasic},
            p3 {pStrategy = StratBasicSets}
          ]
        _ -> ps0 -- leave strategies unchanged if player count differs. fallback
      initialState = baseState {players = ps1}

      history =
        evalState
          ( do
              chooseStartingPlayer
              gameLoopWithHistory
          )
          initialState

  putStrLn history

--------------------------------------------------------------------------------
-- Step 4
--------------------------------------------------------------------------------
{-
  isExtensionActive:
  A helper function which checks if an extension is currently active
-}
isExtensionActive :: Extension -> State GameState Bool
isExtensionActive ext = gets (elem ext . activeExts)

{-
  replaceAt:
  A helper function that replaces an element at a given index in a list.
-}
replaceAt :: Int -> a -> [a] -> [a]
replaceAt i x xs = take i xs ++ [x] ++ drop (i + 1) xs

{-
  removeAt:
  A helper function which removes an element at index i and return a tuple
  (reomved, remaining list).
-}
removeAt :: Int -> [a] -> (a, [a])
removeAt i xs = (xs !! i, take i xs ++ drop (i + 1) xs)

{-
  nextActivePlayerIndex:
  A helper function which computes the next active player's index with respect
  to direction of play. Returns Nothing if no active player remains.
-}
nextActivePlayerIndex :: State GameState (Maybe Int)
nextActivePlayerIndex = do
  gs <- get
  let ps = players gs
      fins = finishedOrder gs
      n = length ps
      dir = direction gs
      cur = currentIx gs

      -- advances k seats in current dir
      step k = (cur + k * dir) `mod` n
      candidateIndices = [step k | k <- [1 .. n - 1]]

      isActive ix =
        let pl = ps !! ix
         in playerHasCards pl && pId pl `notElem` fins

      activeIndices = filter isActive candidateIndices

  pure
    ( case activeIndices of
        (ix : _) -> Just ix
        [] -> Nothing
    )

{-
  apply8Reverse:
  If ExtRevere8 is active and the played set contains any 8, flip the direction
  of play.
-}
apply8Reverse :: Deck -> State GameState ()
apply8Reverse played = do
  active <- isExtensionActive ExtReverse8
  when active $ do
    let count8 = length (filter ((== R8) . rank) played)
    when (odd count8) $ do
      -- direction flipped only on odd no of 8s
      gs <- get
      put (gs {direction = negate (direction gs)})

{-
  applyThree3s:
  If ExtThree3s is active and the played set is exactly three 3s, given that the
  discard pile was not burned then the next player must pick up the discard pile.
-}
applyThree3s :: Deck -> State GameState ()
applyThree3s played = do
  active <- isExtensionActive ExtThree3s
  when active $ do
    gs <- get
    let exactlyThree3s =
          length played == 3 && all ((== R3) . rank) played
        pileNonEmpty = not (null (discardPile gs))

    when (exactlyThree3s && pileNonEmpty) $ do
      mNextIx <- nextActivePlayerIndex
      case mNextIx of
        Nothing -> pure ()
        Just nextIx -> do
          gs' <- get
          let ps = players gs'
              nextP = ps !! nextIx
          giveWastePileTo nextP

{-
  apply9Clubs:
  If ExtNineClubs is active and the play contains 9♣, the current player
  steals one random card from the next player's hand if they have any.
-}
apply9Clubs :: Deck -> State GameState ()
apply9Clubs played = do
  active <- isExtensionActive ExtNineClubs
  let is9Clubs c = rank c == R9 && suit c == Clubs
      has9Clubs = any is9Clubs played
  when (active && has9Clubs) $ do
    gs <- get
    let ps = players gs
        curIx = currentIx gs
        curP = ps !! curIx

    let dir = direction gs
        fins = finishedOrder gs
        n = length ps

        -- index after k steps in current direction
        step k = (curIx + k * dir) `mod` n

        -- find next active player who has cards
        candidates = [step k | k <- [1 .. n - 1]]

        -- check if active
        isActive ix =
          let pl = ps !! ix
           in pId pl `notElem` fins && playerHasCards pl

        mNext =
          case filter isActive candidates of
            (ix : _) -> Just (ix, ps !! ix)
            [] -> Nothing

    case mNext of
      Nothing -> pure () -- no eligible targets
      Just (nextIx, nextP) -> do
        let h = hand nextP
        case h of
          [] -> pure () -- target has no cards to steal
          _ -> do
            let (i, g') = randomR (0, length h - 1) (rng gs)
                (stolenCard, remainingHand) = removeAt i h
                nextP' = nextP {hand = remainingHand}
                -- stolen card goes on top of current player's hand
                curP' = curP {hand = stolenCard : hand curP}
                ps' = replaceAt curIx curP' (replaceAt nextIx nextP' ps)
            put (gs {players = ps', rng = g'})

{-
  playOneGameStep4:

-}
playOneGameStep4 :: [Extension] -> IO ()
playOneGameStep4 exts = do
  gen <- newStdGen
  let baseState = initGameStateWithExt gen exts
      ps0 = players baseState

      -- assign two basic strategies and one basic strategy sets
      ps1 = case ps0 of
        [p1, p2, p3] ->
          [ p1 {pStrategy = StratBasic},
            p2 {pStrategy = StratBasic},
            p3 {pStrategy = StratBasicSets}
          ]
        _ -> ps0 -- fallback: when player counr is not exactly three
      initialState = baseState {players = ps1}

      history =
        evalState
          ( do
              chooseStartingPlayer
              gameLoopWithHistory
          )
          initialState

  putStrLn history

--------------------------------------------------------------------------------
-- Step 5 — Smart Player and Tournaments
--------------------------------------------------------------------------------
{-
  playerTotalCards:
  Returns the total number of cards a player has in hand, face up and face down
-}
playerTotalCards :: Player -> Int
playerTotalCards p = length (hand p) + length (faceUp p) + length (faceDown p)

{-
  extensionActive:
  A helper function which checks if an extension is currently active. this is
  a pure version of isExtensionActive for scoring.
-}
extensionActive :: Extension -> GameState -> Bool
extensionActive ext gs = ext `elem` activeExts gs

{-
  legalSetsFrom:
  Given the effective top card and a deck, return all legal sets of size
  two or more that can be played from that deck.
-}
legalSetsFrom :: Maybe Card -> Deck -> [Deck]
legalSetsFrom mTop deck =
  let legalSingles = validPlays mTop deck -- legal individual cards
      groups = groupByRank legalSingles
   in filter (\g -> length g >= 2) groups -- only sets size >= 2 kept

{-
  chooseBestMove:
  Given the game state, current player, next player, top card and candidate
  decks to choose from, return the best deck to play according to scoring
  function.
-}
chooseBestMove :: GameState -> Player -> Player -> Maybe Card -> [Deck] -> Deck
chooseBestMove gs me nextP mTop candidates =
  maximumBy (comparing (scoreMove gs me nextP mTop)) candidates

{-
  scoreMove:
  Given the game state, current player, next player, top card and a candidate
  move deck, return an integer score according to various heuristics.
-}
scoreMove :: GameState -> Player -> Player -> Maybe Card -> Deck -> Int
scoreMove gs me nextP mTop move =
  baseLenScore
    + lowCardScore
    + setBonus
    + powerBonus
    + punishNextBonus
    + reverseBonus
    + lowerTopBonus
  where
    pileSize = length (discardPile gs)
    nextCount = playerTotalCards nextP
    len = length move

    -- use enum index of ranks as a numeric measure of a higher score
    rankInts = map (fromEnum . rank) move
    avgRank =
      if null rankInts
        then 0
        else sum rankInts `div` len

    -- prefer playing more cards in one go (doesnt matter same rank or not)
    baseLenScore = len * 10

    -- prefer lower ranks and offload weaker cards early
    maxRankIndex = fromEnum RA
    lowCardScore = 2 * (maxRankIndex - avgRank)

    -- prefer laying sets of cards as per the rules
    setBonus
      | len >= 2 = 5 * (len - 1)
      | otherwise = 0

    -- predicates for special ranks
    isTwo (Card r _) = r == R2
    isTen (Card r _) = r == R10
    isSeven (Card r _) = r == R7
    isThree (Card r _) = r == R3
    isEight (Card r _) = r == R8
    isNineClubs (Card r s) = r == R9 && s == Clubs

    hasTwo = any isTwo move
    hasTen = any isTen move
    hasSeven = any isSeven move
    hasEight = any isEight move
    hasNineClubs = any isNineClubs move
    allThrees = not (null move) && all isThree move

    -- which extensions are currently on
    extThree3s = extensionActive ExtThree3s gs
    extNineClubs = extensionActive ExtNineClubs gs
    extReverse8 = extensionActive ExtReverse8 gs

    -- measure how big the pile is but ignore very small piles
    effectivePile
      | pileSize <= 2 = 0
      | otherwise = pileSize - 2

    -- power card scoring
    powerBonus =
      tenBonus + twoBonus + sevenBonus + tripleThreeBonus + nineClubsBonus
      where
        -- score for burning is stronger when discard pile is greater
        tenBonus
          | hasTen = 10 + 3 * effectivePile
          | otherwise = 0

        -- same for 2, avoiding danger of taking the discard pile
        twoBonus
          | hasTwo = 6 + 2 * effectivePile
          | otherwise = 0

        -- same for 7, punishes next player by limiting top rank
        sevenBonus
          | hasSeven = 5 + pileSize
          | otherwise = 0

        -- three 3 is stronger if the extension is active
        tripleThreeBonus
          | allThrees && len == 3 && extThree3s =
              16 + 3 * effectivePile
          | allThrees && len == 3 =
              8 + 2 * effectivePile
          | otherwise = 0

        -- reward for playin 9clubs grows with next players card count
        nineClubsBonus
          | hasNineClubs && extNineClubs = 10 + nextCount
          | hasNineClubs = 5 + nextCount
          | otherwise = 0

    -- extra bonus for punishing a nearly finished next player
    punishNextBonus
      | nextCount <= 3 && (allThrees || len >= 3) = 20
      | otherwise = 0

    -- when the extension is active, evaluate whther flipping direction
    -- points towards a worse neighbour (who has more cards) for future turns
    reverseBonus =
      -- check if its odd bc even 8s dont actually flip the drection
      if extReverse8 && hasEight && odd (length (filter isEight move))
        then
          let ps = players gs
              curIx = currentIx gs
              dir = direction gs
              n = length ps

              forwardIx =
                if n == 0
                  then curIx
                  else (curIx + dir) `mod` n

              backwardIx =
                if n == 0
                  then curIx
                  else (curIx - dir + n) `mod` n

              forwardCount =
                if n == 0
                  then 0
                  else playerTotalCards (ps !! forwardIx)

              backwardCount =
                if n == 0
                  then 0
                  else playerTotalCards (ps !! backwardIx)

              -- if backward player has more cards than the forward one
              -- then reversing to point at them is beneficial
              diff = backwardCount - forwardCount
           in 3 * diff
        else 0

    -- try to lower the top rank (use power cards etc) while keeping enough coverage in
    -- our remaining visible cards
    lowerTopBonus =
      case (mTop, move) of
        (Just topCard, c : _) ->
          let rTop = fromEnum (rank topCard)
              rNew = fromEnum (rank c)
              dropAmount = rTop - rNew

              visibleBefore = hand me ++ faceUp me
              remainingVisible = removeCards move visibleBefore
              remRanks = map (fromEnum . rank) remainingVisible
           in if dropAmount > 0 && not (null remRanks)
                then
                  let minRem = minimum remRanks
                   in if minRem <= rNew
                        then 2 * dropAmount + (rNew - minRem)
                        else 2 * dropAmount
                else 0
        _ -> 0

{-
  smartVisibleChoice:
  Given the game state, current player, next player, top card and the current
  player's visible cards (hand + face up), return the best deck to play
  according to scoring function, or [] if no legal play is possible.
-}
smartVisibleChoice :: GameState -> Player -> Player -> Maybe Card -> Deck -> Deck
smartVisibleChoice gs me nextP mTop cards =
  let legalSingles = validPlays mTop cards -- legal single cards
      singleMoves = map (: []) legalSingles -- one card move
      setMoves = legalSetsFrom mTop cards -- set moves
      candidates = singleMoves ++ setMoves -- all moves
   in case candidates of
        [] -> [] -- no legal moves from visibl cards
        _ -> chooseBestMove gs me nextP mTop candidates -- best move with highest score

{-
  smartStrategy:
  A strategy which in hand and face up stages plays the best move from visible
  cards according to scoring function, and in face down stage plays a random
  card.
-}
smartStrategy :: State GameState Deck
smartStrategy = do
  gs <- get
  let p = getCurrentPlayer gs
      top = currentEffectiveTop gs
      st = playerStage p gs

  -- next player as the index in turn order
  mNextIx <- nextActivePlayerIndex
  let ps = players gs
      nextP =
        case mNextIx of
          Just ix -> ps !! ix
          Nothing -> p -- fallback when no other active player, unreachable
  case st of
    FromHand ->
      pure (smartVisibleChoice gs p nextP top (hand p))
    FromFaceUp ->
      pure (smartVisibleChoice gs p nextP top (faceUp p))
    FromFaceDown ->
      let fd = faceDown p
       in if null fd
            then pure [] -- no blind play possible
            else do
              -- draw and choose a random index of facedown cards
              let gen0 = rng gs
                  (ix, gen1) = randomR (0, length fd - 1) gen0
                  chosen = fd !! ix
              put (gs {rng = gen1})
              return [chosen]

{-
  playTournament:
  Play n tournaments of one game each with three players using StratBasic,
  StratBasicSets and StratSmart respectively and return a list of tuples with
  strategy names and their respective number of wins and how many games ended
  by turn limit.
-}
playTournament :: Int -> IO [(String, Int)]
playTournament n = do
  results <- replicateM n runOneGameTournament
  let winners = [s | (s, _) <- results]
      nonTerminated = length [() | (_, True) <- results]

      -- count wins for each strat type
      basicWins = length [() | StratBasic <- winners]
      basicSetsWins = length [() | StratBasicSets <- winners]
      smartWins = length [() | StratSmart <- winners]
  return -- logging summary
    [ ("StratBasic", basicWins),
      ("StratBasicSets", basicSetsWins),
      ("StratSmart", smartWins),
      ("NonTerminated", nonTerminated)
    ]
  where
    -- a helper whcih set up and play a single game
    runOneGameTournament :: IO (StrategyType, Bool)
    runOneGameTournament = do
      -- fresh random generator for this game
      gen <- newStdGen
      let baseState = initGameState gen
          ps0 = players baseState

          ps1 = case ps0 of
            [p1, p2, p3] ->
              [ p1 {pStrategy = StratBasic},
                p2 {pStrategy = StratBasicSets},
                p3 {pStrategy = StratSmart}
              ]
            _ -> ps0 -- fallback: unchanged if its not 3 players
          initialState = baseState {players = ps1}

          -- running full game loop
          (_, finalState) =
            runState
              ( do
                  chooseStartingPlayer
                  gameLoop
              )
              initialState

      return (winnerStrategyType finalState, endedbyTurnLimit finalState)

    -- a helper fuction that finds the winning strategy type from the final GameState
    winnerStrategyType :: GameState -> StrategyType
    winnerStrategyType gs =
      case finishedOrder gs of
        -- first finisher is the winner
        (winnerId : _) ->
          case find (\p -> pId p == winnerId) (players gs) of
            Just p -> pStrategy p
            Nothing -> error "winner id not found"
        [] ->
          error "finishedOrder empty at the end of the game" -- a safety fallback
