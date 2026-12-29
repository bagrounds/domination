-- | The Learning Bot's model: one weight per named feature, a softmax policy
-- | over the plays it could make, and one small policy-gradient step per
-- | finished game. Nothing here knows about the browser or the UI.
module Domination.Data.AI.Learning
  ( Constant
  , Decision
  , Experience
  , Lesson
  , Model
  , Option
  , Outcome(..)
  , Study
  , Verdict
  , averageReward
  , blankModel
  , constants
  , decide
  , decideWith
  , decisionCount
  , drawnIndex
  , gamesLearned
  , initialModel
  , learn
  , likelihoods
  , reward
  , rewardDeviation
  , schema
  , startingFrom
  , study
  , verdictFor
  , weightLimit
  , weights
  ) where

import Prelude

import Data.Argonaut.Core (Json)
import Data.Argonaut.Decode.Class (class DecodeJson, decodeJson)
import Data.Argonaut.Decode.Error (JsonDecodeError(..))
import Data.Argonaut.Encode.Class (class EncodeJson, encodeJson)
import Data.Array (elem, filter, find, length)
import Data.Array.NonEmpty (NonEmptyArray)
import Data.Array.NonEmpty as NEA
import Data.Either (Either(..), note)
import Data.Foldable (fold, maximum, sum)
import Data.Generic.Rep (class Generic)
import Data.Int (toNumber)
import Data.Lens.Getter (view)
import Data.Maybe (Maybe, fromMaybe)
import Data.Number (abs, exp)
import Data.Show.Generic (genericShow)
import Data.Traversable (scanl)
import Data.Tuple (Tuple(..))
import Domination.Capability.Random (class Random, randomIntBetween)
import Domination.Data.AI.Learning.Pretrained as Pretrained
import Domination.Data.AI.Learning.Vector (Vector, clampedTo, dot, minus, scale, shortenedTo, toEntries)
import Domination.Data.Game (Game)
import Domination.Data.Player as Player
import Domination.Data.Points as Points
import Domination.Data.Result (Result(..))

-- | `averageReward` and `rewardDeviation`: how the model's games have been
-- | going, and how much that varies from game to game.
newtype Model = Model
  { weights :: Vector
  , averageReward :: Number
  , rewardDeviation :: Number
  , gamesLearned :: Int
  }

derive newtype instance eqModel :: Eq Model
derive newtype instance showModel :: Show Model

-- | Weights learned under another schema score features that have since
-- | changed meaning, so a saved model is only read back under its own.
schema :: Int
schema = 2

instance encodeJsonModel :: EncodeJson Model where
  encodeJson (Model model) = encodeJson
    { schema
    , weights: model.weights
    , averageReward: model.averageReward
    , rewardDeviation: model.rewardDeviation
    , gamesLearned: model.gamesLearned
    }

instance decodeJsonModel :: DecodeJson Model where
  decodeJson json = decodeJson json >>= fromSaved json

type SavedModel =
  { schema :: Int
  , weights :: Vector
  , averageReward :: Number
  , rewardDeviation :: Number
  , gamesLearned :: Int
  }

fromSaved :: Json -> SavedModel -> Either JsonDecodeError Model
fromSaved json saved =
  if saved.schema == schema
  then Right $ Model
    { weights: clampedTo weightLimit saved.weights
    , averageReward: clamp (-one) one saved.averageReward
    , rewardDeviation: clamp zero 2.0 saved.rewardDeviation
    , gamesLearned: max zero saved.gamesLearned
    }
  else Left $ Named ("learning model schema " <> show schema) $ UnexpectedValue json

-- | What a device's Learning Bot starts from, and returns to when reset:
-- | weights from practice games, and no games of its own yet.
initialModel :: Model
initialModel = startingFrom Pretrained.weights

-- | Every play scores the same, so this bot picks uniformly.
blankModel :: Model
blankModel = startingFrom mempty

-- | A model that has these weights and has yet to learn from a game.
startingFrom :: Vector -> Model
startingFrom startingWeights = Model
  { weights: clampedTo weightLimit startingWeights
  , averageReward: zero
  , rewardDeviation: zero
  , gamesLearned: zero
  }

weights :: Model -> Vector
weights (Model model) = model.weights

averageReward :: Model -> Number
averageReward (Model model) = model.averageReward

-- | How far the model's games usually land from what it expected.
rewardDeviation :: Model -> Number
rewardDeviation (Model model) = model.rewardDeviation

gamesLearned :: Model -> Int
gamesLearned (Model model) = model.gamesLearned

temperature :: Number
temperature = 1.0

learningRate :: Number
learningRate = 6.0

-- | How fast the model forgets how its older games went.
averagingRate :: Number
averagingRate = 0.1

-- | No one game moves the weights more than this many typical games.
advantageLimit :: Number
advantageLimit = 1.5

smallestDeviation :: Number
smallestDeviation = 0.001

-- | No one game moves any weight further than this.
stepLimit :: Number
stepLimit = 1.0

-- | Keeps any one feature from deciding every play for good.
weightLimit :: Number
weightLimit = 8.0

type Option a = { option :: a, features :: Vector }

-- | The policy: how likely the model is to pick each option, in order.
likelihoods :: Model -> NonEmptyArray Vector -> NonEmptyArray Number
likelihoods model options = (_ / sum preferences) <$> preferences
  where
    scores = dot (weights model) <$> options
    best = fromMaybe zero $ maximum scores
    preferences = (\score -> exp $ (score - best) / temperature) <$> scores

-- | What a game's decisions say about the weights: for each decision, the
-- | features of the play made less those of the average play the policy
-- | would have made, summed. Moving the weights along it makes those plays
-- | more likely; against it, less.
newtype Experience = Experience { direction :: Vector, decisions :: Int }

derive newtype instance eqExperience :: Eq Experience
derive newtype instance showExperience :: Show Experience
derive newtype instance encodeJsonExperience :: EncodeJson Experience
derive newtype instance decodeJsonExperience :: DecodeJson Experience

instance semigroupExperience :: Semigroup Experience where
  append (Experience a) (Experience b) = Experience
    { direction: a.direction <> b.direction
    , decisions: a.decisions + b.decisions
    }

instance monoidExperience :: Monoid Experience where
  mempty = Experience { direction: mempty, decisions: zero }

decisionCount :: Experience -> Int
decisionCount (Experience experience) = experience.decisions

averageDirection :: Experience -> Vector
averageDirection (Experience { direction, decisions }) =
  scale (one / toNumber (max one decisions)) direction

type Decision a = { chosen :: a, experience :: Experience }

-- | Samples one option from the policy. A lone option teaches nothing.
decide :: forall m a. Random m => Model -> NonEmptyArray (Option a) -> m (Decision a)
decide model options = decideWith model options <<< unitInterval
  <$> randomIntBetween zero (drawResolution - one)

drawResolution :: Int
drawResolution = 1000000

unitInterval :: Int -> Number
unitInterval n = (toNumber n + 0.5) / toNumber drawResolution

-- | The option the policy picks for a draw from the unit interval.
decideWith :: forall a. Model -> NonEmptyArray (Option a) -> Number -> Decision a
decideWith model options draw =
  { chosen: chosen.option
  , experience:
      if NEA.length options > one
      then Experience { direction: chosen.features `minus` expected, decisions: one }
      else mempty
  }
  where
    features = _.features <$> options
    chances = likelihoods model features
    chosen = fromMaybe (NEA.head options) $ NEA.index options $ drawnIndex draw chances
    expected = fold $ NEA.zipWith scale chances features

-- | The option whose share of the unit interval holds the draw.
drawnIndex :: Number -> NonEmptyArray Number -> Int
drawnIndex draw chances = min (NEA.length chances - one)
  $ length $ filter (_ <= draw) $ NEA.toArray $ scanl (+) zero chances

data Outcome = Won | Tied | Lost

derive instance eqOutcome :: Eq Outcome
derive instance genericOutcome :: Generic Outcome _
instance showOutcome :: Show Outcome where
  show = genericShow

instance encodeJsonOutcome :: EncodeJson Outcome where
  encodeJson = encodeJson <<< show

instance decodeJsonOutcome :: DecodeJson Outcome where
  decodeJson json = decodeJson json >>= \name ->
    note (Named "outcome" $ UnexpectedValue json) $ find (show >>> eq name) [ Won, Tied, Lost ]

-- | How a finished game went for one seat.
type Verdict = { outcome :: Outcome, score :: Int }

verdictFor :: Int -> Game -> Maybe Verdict
verdictFor seat game = do
  result <- game.result
  player <- NEA.index game.players seat
  pure
    { outcome: outcomeFor seat result
    , score: view Points._int $ Player.score player
    }

outcomeFor :: Int -> Result -> Outcome
outcomeFor seat = case _ of
  Victory winner | winner == seat -> Won
  Tie winners | seat `elem` winners -> Tied
  _ -> Lost

-- | Between -1 and 1. Half is the outcome itself; the other half is the
-- | seat's own score, so that a bot still losing every game learns from
-- | the games it scored more in.
reward :: Verdict -> Number
reward { outcome, score } = (outcomeValue + tanh (toNumber score / scoreScale)) / 2.0
  where
    outcomeValue = case outcome of
      Won -> one
      Tied -> zero
      Lost -> -one

-- | A score this high earns about three quarters of the score's half.
scoreScale :: Number
scoreScale = 30.0

tanh :: Number -> Number
tanh x = one - 2.0 / (exp (2.0 * x) + one)

type Lesson = { verdict :: Verdict, experience :: Experience }

-- | The working of one update. `wanted` and `used` differ where a limit
-- | held the lesson back. `pinned` names the weights the lesson left at
-- | the weight limit. `model` is the model after the lesson.
type Study =
  { verdict :: Verdict
  , decisions :: Int
  , reward :: Number
  , expected :: Number
  , typicalSurprise :: Number
  , advantage :: { wanted :: Number, used :: Number }
  , step :: { wanted :: Vector, used :: Vector }
  , pinned :: Array String
  , model :: Model
  }

-- | One step for one finished game: toward the plays made when the game
-- | went better than the model's games have been going, away when it went
-- | worse. How much better is measured against how much its games vary, so
-- | a bot that loses every game still learns from losing by less. The first
-- | game only tells the model what to expect.
study :: Lesson -> Model -> Study
study { verdict, experience } (Model model) =
  { verdict
  , decisions: decisionCount experience
  , reward: earned
  , expected: model.averageReward
  , typicalSurprise: deviation
  , advantage: { wanted: wantedAdvantage, used: advantage }
  , step: { wanted: wantedStep, used: step }
  , pinned: pinnedIn learned
  , model: Model
      { weights: learned
      , averageReward: model.averageReward + rateAfter model.gamesLearned * surprise
      , rewardDeviation: deviation
      , gamesLearned: model.gamesLearned + one
      }
  }
  where
    earned = reward verdict
    surprise = earned - model.averageReward
    deviation = model.rewardDeviation
      + rateAfter (model.gamesLearned - one) * (abs surprise - model.rewardDeviation)
    wantedAdvantage =
      if model.gamesLearned == zero
      then zero
      else surprise / max smallestDeviation deviation
    advantage = clamp (-advantageLimit) advantageLimit wantedAdvantage
    wantedStep = scale (learningRate * advantage) $ averageDirection experience
    step = shortenedTo stepLimit wantedStep
    learned = clampedTo weightLimit $ model.weights <> step

-- | What a lesson makes of a model: the lesson's working, less the working.
learn :: Lesson -> Model -> Model
learn lesson = _.model <<< study lesson

pinnedIn :: Vector -> Array String
pinnedIn = toEntries >>> filter (\(Tuple _ weight) -> abs weight >= weightLimit) >>> map \(Tuple name _) -> name

type Constant = { name :: String, value :: Number, explanation :: String }

-- | The numbers that govern how the bot plays and learns, for showing.
constants :: Array Constant
constants =
  [ { name: "temperature", value: temperature
    , explanation: "How random its play is: lower picks the best-scoring play more often." }
  , { name: "learningRate", value: learningRate
    , explanation: "How far one game moves the weights." }
  , { name: "averagingRate", value: averagingRate
    , explanation: "How quickly it forgets how older games went: 0.1 is roughly the last ten games." }
  , { name: "advantageLimit", value: advantageLimit
    , explanation: "The most any one game counts, in typical games better or worse than expected." }
  , { name: "smallestDeviation", value: smallestDeviation
    , explanation: "The least its games are taken to vary by, so a run of identical games can't make the next one count without limit." }
  , { name: "stepLimit", value: stepLimit
    , explanation: "The furthest one game moves any one weight." }
  , { name: "weightLimit", value: weightLimit
    , explanation: "The furthest any weight gets from zero, so no one feature decides every play for good." }
  , { name: "scoreScale", value: scoreScale
    , explanation: "The score that earns about three quarters of the score's half of the reward." }
  ]

-- | A plain average over the first games, then one that forgets.
rateAfter :: Int -> Number
rateAfter games = max averagingRate $ one / toNumber (max one $ games + one)
