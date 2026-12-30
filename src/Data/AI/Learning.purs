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
  , Study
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
  , rewardDeviation
  , schema
  , smallestDeviation
  , startingFrom
  , study
  , verdictFor
  , weights
  ) where

import Prelude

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
import Data.Maybe (Maybe, fromMaybe, maybe)
import Data.Number (abs, exp, isFinite)
import Data.Show.Generic (genericShow)
import Data.Traversable (scanl)
import Data.Tuple (Tuple(..))
import Domination.Capability.Random (class Random, randomIntBetween)
import Domination.Data.AI.Learning.Pretrained as Pretrained
import Domination.Data.AI.Learning.Tuning (Tuning, advantageLimit, averagingRate, defaultTuning, learningRate, outcomeShare, scoreScale, stepLimit, temperature, weightLimit)
import Domination.Data.AI.Learning.Vector (Vector, clampedTo, dot, largest, minus, scale, shortenedTo, toEntries)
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

-- | The schema is read before anything else, since what follows it means
-- | something only under this version's own.
instance decodeJsonModel :: DecodeJson Model where
  decodeJson json = decodeJson json >>= \(saved :: { schema :: Int }) ->
    if saved.schema == schema
    then decodeJson json >>= fromSaved
    else Left $ Named
      ("It was saved under schema " <> show saved.schema <> "; this version reads schema " <> show schema <> ".")
      (UnexpectedValue json)

type SavedModel =
  { weights :: Vector
  , averageReward :: Number
  , rewardDeviation :: Number
  , gamesLearned :: Int
  }

-- | The weights are kept as they were saved, whatever limit they were
-- | learned under.
fromSaved :: SavedModel -> Either JsonDecodeError Model
fromSaved saved = finiteWeights saved.weights <#> \finite -> Model
  { weights: finite
  , averageReward: clamp (-one) one saved.averageReward
  , rewardDeviation: clamp zero 2.0 saved.rewardDeviation
  , gamesLearned: max zero saved.gamesLearned
  }

finiteWeights :: Vector -> Either JsonDecodeError Vector
finiteWeights saved = maybe (Right saved) refused
  $ find (\(Tuple _ weight) -> not $ isFinite weight) $ toEntries saved
  where
    refused (Tuple name weight) = Left $ AtKey "weights" $ AtKey name
      $ Named "It must be a finite number." $ UnexpectedValue $ encodeJson weight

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
  { weights: clampedTo (weightLimit defaultTuning) startingWeights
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

-- | The least a model's games are taken to vary by, so a run of identical
-- | games can't make the next one count without limit.
smallestDeviation :: Number
smallestDeviation = 0.001

-- | Numbers are held within this of zero before they are multiplied, so that
-- | no tuning, however extreme, makes a product infinite. Everyday numbers
-- | are nowhere near it.
largestFactor :: Number
largestFactor = 1.0e300

type Option a = { option :: a, features :: Vector }

-- | The policy: how likely the model is to pick each option, in order.
likelihoods :: Tuning -> Model -> NonEmptyArray Vector -> NonEmptyArray Number
likelihoods tuning model options = (_ / sum preferences) <$> preferences
  where
    scoring = shortenedTo largestFactor $ weights model
    shrunkBy = max one $ largest (weights model) / largestFactor
    scores = dot scoring <$> options
    best = fromMaybe zero $ maximum scores
    preferences = (\score -> exp $ (score - best) * shrunkBy / temperature tuning) <$> scores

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
decide :: forall m a. Random m => Tuning -> Model -> NonEmptyArray (Option a) -> m (Decision a)
decide tuning model options = decideWith tuning model options <<< unitInterval
  <$> randomIntBetween zero (drawResolution - one)

drawResolution :: Int
drawResolution = 1000000

unitInterval :: Int -> Number
unitInterval n = (toNumber n + 0.5) / toNumber drawResolution

-- | The option the policy picks for a draw from the unit interval.
decideWith :: forall a. Tuning -> Model -> NonEmptyArray (Option a) -> Number -> Decision a
decideWith tuning model options draw =
  { chosen: chosen.option
  , experience:
      if NEA.length options > one
      then Experience { direction: chosen.features `minus` expected, decisions: one }
      else mempty
  }
  where
    features = _.features <$> options
    chances = likelihoods tuning model features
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

-- | Between -1 and 1. The tuning's share of it is the outcome itself; the
-- | rest is the seat's own score, so that a bot still losing every game
-- | learns from the games it scored more in.
reward :: Tuning -> Verdict -> Number
reward tuning { outcome, score } =
  outcomeShare tuning * outcomeValue + (one - outcomeShare tuning) * tanh (toNumber score / scoreScale tuning)
  where
    outcomeValue = case outcome of
      Won -> one
      Tied -> zero
      Lost -> -one

tanh :: Number -> Number
tanh x = one - 2.0 / (exp (2.0 * x) + one)

type Lesson = { verdict :: Verdict, experience :: Experience }

-- | The working of one update. `wanted` and `used` differ where a limit
-- | held the lesson back. `tuning` is what it was learned under. `pinned`
-- | names the weights the lesson left at the weight limit. `model` is the
-- | model after the lesson.
type Study =
  { tuning :: Tuning
  , verdict :: Verdict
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
study :: Tuning -> Lesson -> Model -> Study
study tuning { verdict, experience } (Model model) =
  { tuning
  , verdict
  , decisions: decisionCount experience
  , reward: earned
  , expected: model.averageReward
  , typicalSurprise: deviation
  , advantage: { wanted: wantedAdvantage, used: advantage }
  , step: { wanted: wantedStep, used: step }
  , pinned: pinnedAt (weightLimit tuning) learned
  , model: Model
      { weights: learned
      , averageReward: model.averageReward + averagingAfter model.gamesLearned * surprise
      , rewardDeviation: deviation
      , gamesLearned: model.gamesLearned + one
      }
  }
  where
    averagingAfter = rateAfter $ averagingRate tuning
    earned = reward tuning verdict
    surprise = earned - model.averageReward
    deviation = model.rewardDeviation
      + averagingAfter (model.gamesLearned - one) * (abs surprise - model.rewardDeviation)
    wantedAdvantage =
      if model.gamesLearned == zero
      then zero
      else surprise / max smallestDeviation deviation
    advantage = clamp (-advantageLimit tuning) (advantageLimit tuning) wantedAdvantage
    wantedStep = scale (clamp (-largestFactor) largestFactor $ learningRate tuning * advantage) $ averageDirection experience
    step = shortenedTo (stepLimit tuning) wantedStep
    learned = clampedTo (weightLimit tuning) $ model.weights <> step

-- | What a lesson makes of a model: the lesson's working, less the working.
learn :: Tuning -> Lesson -> Model -> Model
learn tuning lesson = _.model <<< study tuning lesson

pinnedAt :: Number -> Vector -> Array String
pinnedAt limit = toEntries >>> filter (\(Tuple _ weight) -> abs weight >= limit) >>> map \(Tuple name _) -> name

-- | A plain average over the first games, then one that forgets.
rateAfter :: Number -> Int -> Number
rateAfter averaging games = max averaging $ one / toNumber (max one $ games + one)
