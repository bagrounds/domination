-- | Practice games that produce the weights a new Learning Bot starts with:
-- | `npx spago run --main Test.LearningBotTraining` has the bot as it now
-- | starts out practise against the Big Money Bot from both seats, plays the
-- | result without learning to see how it does, and prints
-- | `src/Data/AI/Learning/Pretrained.purs`. Runs differ, so several are
-- | worth comparing. It takes several minutes.
module Test.LearningBotTraining
  ( main
  , practiseAndReport
  ) where

import Prelude

import Data.Array ((..))
import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.Foldable (foldM, sum)
import Data.Int (round, toNumber)
import Data.String (joinWith)
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..), fst)
import Domination.Data.AI.Learning (Model, Outcome(..), Verdict, initialModel, verdictFor, weights)
import Domination.Data.AI.Learning.Vector (Vector, toEntries)
import Domination.Data.AI.Strategy (Strategy(..))
import Effect (Effect)
import Effect.Console (log)
import Test.LearningBot (play_game, train)

main :: Effect Unit
main = practiseAndReport initialModel 400 100

-- | From `blankModel`, the bot starts over; from `initialModel`, it goes on
-- | from the weights it ships with.
practiseAndReport :: Model -> Int -> Int -> Effect Unit
practiseAndReport beginner practiceGames trialGames = do
  practised <- foldM (const <<< practise) beginner $ 1 .. (practiceGames / gamesPerSeating / 2)
  verdicts <- trial practised trialGames
  log $ "-- Without learning, it won " <> show (wins verdicts) <> " of " <> show (Array.length verdicts)
    <> " games against the Big Money Bot, scoring " <> show (averageScore verdicts) <> " on average."
  log $ source $ weights practised

gamesPerSeating :: Int
gamesPerSeating = 5

seatings :: Array (Array Strategy)
seatings = [ [ Learning, BigMoney ], [ BigMoney, Learning ] ]

-- | A few games from each seat. A game that fails leaves the model as it was.
practise :: Model -> Effect Model
practise model = foldM practiseFrom model seatings
  where
    practiseFrom current seating = train seating gamesPerSeating current >>= case _ of
      Left err -> log ("-- a practice game stopped: " <> err) $> current
      Right { model: practised } -> pure practised

trial :: Model -> Int -> Effect (Array Verdict)
trial model games = Array.catMaybes <$> traverse played (1 .. games)
  where
    played game = verdict (game `mod` 2) <$> play_game model (seating $ game `mod` 2) 100000
    seating seat = if seat == 0 then [ Learning, BigMoney ] else [ BigMoney, Learning ]
    verdict seat = case _ of
      Left _ -> Nothing
      Right { game } -> verdictFor seat game

wins :: Array Verdict -> Int
wins = Array.length <<< Array.filter (_.outcome >>> eq Won)

averageScore :: Array Verdict -> Number
averageScore verdicts =
  toNumber (sum $ _.score <$> verdicts) / toNumber (max one $ Array.length verdicts)

source :: Vector -> String
source learned = joinWith "\n"
  [ "-- | The weights a new Learning Bot starts with, learned in practice games"
  , "-- | against the Big Money Bot. `npx spago run --main Test.LearningBotTraining`"
  , "-- | prints this module afresh."
  , "module Domination.Data.AI.Learning.Pretrained"
  , "  ( weights"
  , "  ) where"
  , ""
  , "import Prelude"
  , ""
  , "import Data.Tuple (Tuple(..))"
  , "import Domination.Data.AI.Learning.Vector (Vector, fromEntries)"
  , ""
  , "weights :: Vector"
  , "weights = fromEntries"
  , "  [ " <> joinWith "\n  , " (entry <$> Array.sortWith fst (toEntries learned))
  , "  ]"
  ]
  where
    entry (Tuple name weight) = "Tuple " <> show name <> " (" <> show (thousandths weight) <> ")"

thousandths :: Number -> Number
thousandths weight = toNumber (round $ weight * 1000.0) / 1000.0
