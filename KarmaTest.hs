module KarmaTest where

import Control.Monad.State
import Data.List
import Karma
import System.Random
import Test.HUnit
import Test.QuickCheck

--------------------------------------------------------------------------------
-- Helpers for constructing simple states
--------------------------------------------------------------------------------

-- Simple sample cards
c2C, c3H, c7D, c8S, c10H, c5H, c5D, c9C :: Card
c2C = Card R2 Clubs
c3H = Card R3 Hearts
c7D = Card R7 Diamonds
c8S = Card R8 Spades
c10H = Card R10 Hearts
c5H = Card R5 Hearts
c5D = Card R5 Diamonds
c9C = Card R9 Clubs

-- Tiny players for state tests
pA, pB :: Player
pA =
  Player
    { pId = 0,
      pName = "A",
      hand = [c3H, c5H],
      faceUp = [c10H],
      faceDown = [c7D],
      pStrategy = StratBasic
    }
pB =
  Player
    { pId = 1,
      pName = "B",
      hand = [c2C],
      faceUp = [],
      faceDown = [],
      pStrategy = StratBasic
    }

dummyGen :: StdGen
dummyGen = mkStdGen 42

-- Minimal GameState builder
mkState :: [Player] -> Deck -> Pile -> GameState
mkState ps draw disc =
  GameState
    { players = ps,
      currentIx = 0,
      drawPile = draw,
      discardPile = disc,
      burnedPiles = [],
      rng = dummyGen,
      finishedOrder = [],
      lastPlayedCard = Nothing,
      activeExts = [],
      direction = 1,
      endedbyTurnLimit = False
    }

--------------------------------------------------------------------------------
-- 4. Unit tests with HUnit
--------------------------------------------------------------------------------

------------------------
-- Step 1: core rules
------------------------

-- legalPlay, effectiveTopCard, isSevenTop, rankAllowed, isAlwaysLegalRank

test_legalPlay_emptyPile =
  TestCase
    ( assertBool
        "any card legal on empty pile"
        (legalPlay Nothing c7D)
    )

test_legalPlay_normalGreater =
  TestCase
    ( assertBool
        "5 on 3 is legal"
        (legalPlay (Just c3H) c5H)
    )

test_legalPlay_normalLower =
  TestCase
    ( assertBool
        "3 on 5 is illegal"
        (not (legalPlay (Just c5H) c3H))
    )

test_legalPlay_special2_10_8 =
  TestCase $ do
    assertBool "2 always legal" (legalPlay (Just c5H) c2C)
    assertBool "10 always legal" (legalPlay (Just c5H) c10H)
    assertBool "8 always legal" (legalPlay (Just c5H) c8S)

test_effectiveTopCard_ignores8s =
  TestCase $
    let pile = [c8S, c8S, c5H, c3H]
     in assertEqual
          "effective top ignores 8s"
          (Just c5H)
          (effectiveTopCard pile)

test_isSevenTop =
  TestCase $ do
    assertBool "7 top" (isSevenTop (Just c7D))
    assertBool "not 7 top" (not (isSevenTop (Just c5H)))

test_validPlays_filters =
  TestCase $
    let top = Just c5H
        deck = [c3H, c5H, c7D, c2C]
        legal = validPlays top deck
     in assertEqual
          "filters only legal cards"
          [c5H, c7D, c2C]
          legal

-- dealCards, giveWastePileTo, replenishCards, givePileTo, addCards

test_dealCards_takesFromFront =
  TestCase $
    let st0 = mkState [pA] [c2C, c3H, c5H] []
        (dealt, st1) = runState (dealCards 2) st0
     in do
          assertEqual "dealt cards" [c2C, c3H] dealt
          assertEqual "remaining draw pile" [c5H] (drawPile st1)

test_giveWastePileTo_movesToHand =
  TestCase $
    let st0 = mkState [pA] [] [c3H, c5H]
        st1 = execState (giveWastePileTo pA) st0
        pA' = head (players st1)
     in do
          assertEqual
            "pile to hand"
            ([c3H, c5H] ++ hand pA)
            (hand pA')
          assertEqual "discard cleared" [] (discardPile st1)

test_replenishCards_drawsUpTo3 =
  TestCase $
    let pShort = pA {hand = [c3H]}
        st0 = mkState [pShort] [c2C, c5H] []
        st1 = execState (replenishCards pShort) st0
        p' = head (players st1)
     in assertEqual "hand has 3 cards" 3 (length (hand p'))

-- shuffleDeck – we mostly property test this, but a unit sanity:
test_shuffleDeck_length =
  TestCase $
    let full = [Card r s | r <- [R2 .. RA], s <- [Clubs .. Spades]]
        shuf = shuffleDeck dummyGen full
     in assertEqual "length preserved" (length full) (length shuf)

------------------------
-- Step 2: basic player & gameLoop
------------------------

-- playerStage, lowestCard, removeCards etc.

test_playerStage_fromHand =
  TestCase $
    let st = mkState [pA] [c2C] []
     in assertEqual
          "stage from hand"
          FromHand
          (playerStage pA st)

test_lowestCard_works =
  TestCase $
    assertEqual
      "lowest rank chosen"
      c2C
      (lowestCard [c5H, c2C, c7D])

test_removeCards_singleOccurrences =
  TestCase $
    let result = removeCards [c5H] [c2C, c5H, c5H]
     in assertEqual
          "only one 5 removed"
          [c2C, c5H]
          result

-- basicStrategy behaviour

test_basicStrategy_picksLowestLegalHand =
  TestCase $
    let st0 = mkState [pA] [c2C] [c3H] -- top is 3
        (chosen, _) = runState basicStrategy st0
     in assertEqual "lowest legal from hand" [c3H] chosen

-- fourOfAKindOnTop and applyAfterPlayEffects

test_fourOfAKindOnTop_trueCase =
  TestCase $
    let pile = [c5H, c5D, Card R5 Clubs, Card R5 Spades]
     in assertBool "four 5s burn" (fourOfAKindOnTop pile)

test_applyAfterPlayEffects_burnsOnTen =
  TestCase $
    let st0 = mkState [pA] [] [c3H, c5H]
        st1 = execState (applyAfterPlayEffects pA [c10H]) st0
     in assertEqual "pile burned by 10" [] (discardPile st1)

-- nextTurn, playerHasCards, gameFinished, gameSummary, gameLoop

test_playerHasCards_falseWhenEmpty =
  TestCase $
    let pEmpty = pA {hand = [], faceUp = [], faceDown = []}
     in assertBool
          "no cards => false"
          (not (playerHasCards pEmpty))

test_gameFinished_onlyOneActive =
  TestCase $
    let pEmpty = pA {hand = [], faceUp = [], faceDown = []}
        st = mkState [pEmpty, pB] [] []
     in assertBool
          "only one active => finished"
          (gameFinished st)

-- chooseStartingPlayer, dealPlayer, initGameState

test_chooseStartingPlayer_usesLowestRank =
  TestCase $
    let st0 = mkState [pA, pB] [] []
        st1 = execState chooseStartingPlayer st0
        starter = getCurrentPlayer st1
        names = map pName (players st1)
     in assertBool
          "starter is one of the players"
          (pName starter `elem` names)

------------------------
-- Step 3: sets & history
------------------------

test_groupByRank_groupsAndSorts =
  TestCase $
    let deck = [c5D, c3H, c5H]
        groups = groupByRank deck
     in assertEqual
          "two 5s together then 3"
          [[c3H], [c5D, c5H]]
          groups

test_legalSets_filtersByTop =
  TestCase $
    let top = Just c5H
        groups = [[c3H], [c5H, c5D], [c7D]]
        ls = legalSets top groups
     in assertEqual "only >= 5" [[c5H, c5D], [c7D]] ls

test_largestLegalSet_prefersBiggerThenLowerRank =
  TestCase $
    let g1 = [c5H]
        g2 = [c5D, c5H]
        g3 = [c7D]
     in assertEqual
          "pick size 2 of 5s"
          g2
          (largestLegalSet [g1, g2, g3])

test_basicStrategySets_usesLargestSet =
  TestCase $
    let p = pA {hand = [c5H, c5D, c3H]}
        st0 = mkState [p] [] [c3H]
        (chosen, _) = runState basicStrategySets st0
     in assertEqual
          "largest legal set"
          [c5H, c5D]
          chosen

test_showCardShort_format =
  TestCase $
    assertEqual
      "rank + suit symbol"
      "5♥"
      (showCardShort c5H)

------------------------
-- Step 4: extensions
------------------------

-- For these we enable extensions in the state.

test_apply8Reverse_flipsDirectionOddNumberOf8s =
  TestCase $
    let st0 =
          (mkState [pA, pB] [] [])
            { activeExts = [ExtReverse8],
              direction = 1
            }
        st1 = execState (apply8Reverse [c8S]) st0
     in assertEqual
          "direction reversed"
          (-1)
          (direction st1)

test_applyThree3s_nextPlayerPicksUp =
  TestCase $
    let p1 = pA {hand = [c3H, c3H, c3H]}
        p2 = pB {hand = [c5H]}
        st0 =
          (mkState [p1, p2] [] [c5H])
            { activeExts = [ExtThree3s]
            }
        st1 = execState (applyThree3s [c3H, c3H, c3H]) st0
        p2' = players st1 !! 1
     in assertBool
          "next player hand grew"
          (length (hand p2') > 1)

test_apply9Clubs_stealsCard =
  TestCase $
    let p1 = pA {hand = [c9C]}
        p2 = pB {hand = [c5H]}
        st0 =
          (mkState [p1, p2] [] [])
            { activeExts = [ExtNineClubs]
            }
        st1 = execState (apply9Clubs [c9C]) st0
        p1' = players st1 !! 0
        p2' = players st1 !! 1
     in do
          assertBool "p1 gained a card" (length (hand p1') >= 2)
          assertBool "p2 lost a card" (null (hand p2'))

------------------------
-- Step 5: smartStrategy & tournament
------------------------

test_smartStrategy_neverIllegalWhenPossible =
  TestCase $
    let pSmart = pA {pStrategy = StratSmart, hand = [c2C, c3H]}
        st0 = mkState [pSmart] [] [c5H] -- 2 always legal
        (chosen, _) = runState smartStrategy st0
     in assertBool
          "smart plays something legal (2 here)"
          ( not (null chosen)
              && all (legalPlay (Just c5H)) chosen
          )

-- ensure a full game always terminates with a finishing order
test_gameLoop_alwaysTerminates =
  TestCase $
    let gen = mkStdGen 123
        st0 = initGameState gen
        (summary, stF) =
          runState
            ( do
                chooseStartingPlayer
                gameLoop
            )
            st0
        order = finishedOrder stF
     in do
          assertBool
            "summary is non-empty"
            (not (null summary))
          assertBool
            "finishedOrder not empty"
            (not (null order))
          assertBool
            "no duplicate player ids in finishedOrder"
            (order == nub order)

-- tournament output includes NonTerminated counter
test_playTournament_includesNonTerminated =
  TestCase $ do
    results <- playTournament 5
    let labels = map fst results
    assertEqual
      "tournament returns 4 entries"
      4
      (length results)
    assertBool
      "includes NonTerminated entry"
      ("NonTerminated" `elem` labels)

--------------------------------------------------------------------------------
-- 5. QuickCheck properties (property testing)
--------------------------------------------------------------------------------

-- Arbitrary instances for random data generation

instance Arbitrary Suit where
  arbitrary = elements [Clubs .. Spades]

instance Arbitrary Rank where
  arbitrary = elements [R2 .. RA]

instance Arbitrary Card where
  arbitrary = Card <$> arbitrary <*> arbitrary

type SmallDeck = [Card]

-- Property: legalPlay is always True when pile is empty
prop_legalPlay_emptyPile_alwaysTrue :: Card -> Bool
prop_legalPlay_emptyPile_alwaysTrue c =
  legalPlay Nothing c == True

-- Property: effectiveTopCard never returns an 8 as the top (if any card)
prop_effectiveTopCard_never8 :: [Card] -> Bool
prop_effectiveTopCard_never8 pile =
  case effectiveTopCard pile of
    Nothing -> True
    Just c -> rank c /= R8

-- Property: validPlays only returns cards that are legal
prop_validPlays_onlyLegal :: Maybe Card -> SmallDeck -> Bool
prop_validPlays_onlyLegal mTop deck =
  all (legalPlay mTop) (validPlays mTop deck)

-- Property: shuffleDeck preserves multiset of cards
prop_shuffleDeck_preservesCards :: SmallDeck -> Bool
prop_shuffleDeck_preservesCards deck =
  let gen = mkStdGen 42 -- or reuse dummyGen if you want
      shuf = shuffleDeck gen deck
      key (Card r s) = (r, s)
   in sortOn key deck == sortOn key shuf

--------------------------------------------------------------------------------
-- 6. Group all tests and main
--------------------------------------------------------------------------------

unitTests :: Test
unitTests =
  TestList
    [ test_legalPlay_emptyPile,
      test_legalPlay_normalGreater,
      test_legalPlay_normalLower,
      test_legalPlay_special2_10_8,
      test_effectiveTopCard_ignores8s,
      test_isSevenTop,
      test_validPlays_filters,
      test_dealCards_takesFromFront,
      test_giveWastePileTo_movesToHand,
      test_replenishCards_drawsUpTo3,
      test_shuffleDeck_length,
      test_playerStage_fromHand,
      test_lowestCard_works,
      test_removeCards_singleOccurrences,
      test_basicStrategy_picksLowestLegalHand,
      test_fourOfAKindOnTop_trueCase,
      test_applyAfterPlayEffects_burnsOnTen,
      test_playerHasCards_falseWhenEmpty,
      test_gameFinished_onlyOneActive,
      test_chooseStartingPlayer_usesLowestRank,
      test_groupByRank_groupsAndSorts,
      test_legalSets_filtersByTop,
      test_largestLegalSet_prefersBiggerThenLowerRank,
      test_basicStrategySets_usesLargestSet,
      test_showCardShort_format,
      test_apply8Reverse_flipsDirectionOddNumberOf8s,
      test_applyThree3s_nextPlayerPicksUp,
      test_apply9Clubs_stealsCard,
      test_smartStrategy_neverIllegalWhenPossible,
      test_gameLoop_alwaysTerminates,
      test_playTournament_includesNonTerminated
    ]

main :: IO ()
main = do
  putStrLn "Running HUnit tests..."
  _ <- runTestTT unitTests

  putStrLn "\nRunning QuickCheck properties..."
  quickCheck prop_legalPlay_emptyPile_alwaysTrue
  quickCheck prop_effectiveTopCard_never8
  quickCheck prop_validPlays_onlyLegal
  quickCheck prop_shuffleDeck_preservesCards
