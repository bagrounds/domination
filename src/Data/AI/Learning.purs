-- | The Learning Bot's model: one weight per named feature, a softmax policy
-- | over the plays it could make, and one small policy-gradient step per
-- | finished game. Nothing here knows about the browser or the UI.
module Domination.Data.AI.Learning
  ( Decision
  , Experience
  , Lesson
  , Model
  , Option
  , Outcome(..)
  , Verdict
  , averageReward
  , blankModel
  , decide
  , decideWith
  , decisionCount
  , drawnIndex
  , gamesLearned
  , initialModel
  , learn
  , likelihoods
  , reward
  , schema
  , startingFrom
  , verdictFor
  , weights
  ) where

import Prelude

import Data.Argonaut.Core (Json)
import Data.Argonaut.Decode.Class (class DecodeJson, decodeJson)
import Data.Argonaut.Decode.Error (JsonDecodeError(..))
import Data.Argonaut.Encode.Class (class EncodeJson, encodeJson)
import Data.Array (elem, filter, length)
import Data.Array.NonEmpty (NonEmptyArray)
import Data.Array.NonEmpty as NEA
import Data.Either (Either(..))
import Data.Foldable (fold, maximum, sum)
import Data.Generic.Rep (class Generic)
import Data.Int (toNumber)
import Data.Lens.Getter (view)
import Data.Maybe (Maybe, fromMaybe)
import Data.Number (abs, exp)
import Data.Show.Generic (genericShow)
import Data.Traversable (scanl)
import Domination.Capability.Random (class Random, randomIntBetween)
import Domination.Data.AI.Learning.Pretrained as Pretrained
import Domination.Data.AI.Learning.Vector (Vector, clampedTo, dot, minus, scale, shortenedTo)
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

-- | One step for one finished game: toward the plays made when the game
-- | went better than the model's games have been going, away when it went
-- | worse. How much better is measured against how much its games vary, so
-- | a bot that loses every game still learns from losing by less. The first
-- | game only tells the model what to expect.
learn :: Lesson -> Model -> Model
learn { verdict, experience } (Model model) = Model
  { weights: clampedTo weightLimit $ model.weights
      <> shortenedTo stepLimit (scale (learningRate * advantage) $ averageDirection experience)
  , averageReward: model.averageReward + rateAfter model.gamesLearned * surprise
  , rewardDeviation: deviation
  , gamesLearned: model.gamesLearned + one
  }
  where
    surprise = reward verdict - model.averageReward
    deviation = model.rewardDeviation
      + rateAfter (model.gamesLearned - one) * (abs surprise - model.rewardDeviation)
    advantage =
      if model.gamesLearned == zero
      then zero
      else clamp (-advantageLimit) advantageLimit $ surprise / max smallestDeviation deviation

-- | A plain average over the first games, then one that forgets.
rateAfter :: Int -> Number
rateAfter games = max averagingRate $ one / toNumber (max one $ games + one)
