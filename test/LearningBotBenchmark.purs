-- | How the Learning Bot's play changes as it learns from game after game:
-- | `npx spago run --main Test.LearningBotBenchmark`. Each line is the next
-- | 25 games of one bot that starts out blank. It takes several minutes.
module Test.LearningBotBenchmark (main) where

import Prelude

import Data.Array ((..))
import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (foldM, sum)
import Data.Int (toNumber)
import Domination.Data.AI.Learning (Model, Outcome(..), Verdict, blankModel, gamesLearned)
import Domination.Data.AI.Strategy (Strategy(..), botName)
import Effect (Effect)
import Effect.Console (log)
import Test.LearningBot (train)

main :: Effect Unit
main = do
  benchmark BigMoney 300
  benchmark Random 150

gamesPerLine :: Int
gamesPerLine = 25

benchmark :: Strategy -> Int -> Effect Unit
benchmark opponent games = do
  log $ botName Learning <> " against " <> botName opponent
  void $ foldM (const <<< nextGames opponent) blankModel $ 1 .. (games / gamesPerLine)

nextGames :: Strategy -> Model -> Effect Model
nextGames opponent model = train [ Learning, opponent ] gamesPerLine model >>= case _ of
  Left err -> log ("  stopped: " <> err) $> model
  Right trained -> log (summary trained.model trained.verdicts) $> trained.model

summary :: Model -> Array Verdict -> String
summary model verdicts =
  "  after " <> show (gamesLearned model) <> " games: won "
    <> show (Array.length $ Array.filter (_.outcome >>> eq Won) verdicts)
    <> " of the last " <> show (Array.length verdicts)
    <> ", average score " <> show (average $ _.score <$> verdicts)

average :: Array Int -> Number
average scores = toNumber (sum scores) / toNumber (max one $ Array.length scores)
