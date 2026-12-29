module Test.LearningTuning (learning_tuning_tests) where

import Prelude

import Data.Argonaut.Core (Json, fromObject, toObject)
import Data.Argonaut.Decode.Class (decodeJson)
import Data.Argonaut.Encode.Class (encodeJson)
import Data.Array as Array
import Data.Array.NonEmpty (NonEmptyArray)
import Data.Array.NonEmpty as NEA
import Data.Either (Either(..), either, hush, isLeft)
import Data.Foldable (all, foldM, foldl, maximum, sum)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Newtype (unwrap)
import Data.Number (abs, exp, infinity, isFinite, nan)
import Data.String as String
import Data.Tuple (Tuple(..))
import Domination.Data.AI.Learning (Lesson, Model, Outcome(..), averageReward, blankModel, decideWith, decisionCount, gamesLearned, initialModel, learn, likelihoods, reward, rewardDeviation, startingFrom, study, weights)
import Domination.Data.AI.Learning.Archive (modelRecord, restore, tuningChanges, tuningKey)
import Domination.Data.AI.Learning.Journal (Entry, entry)
import Domination.Data.AI.Learning.Preferences (defaults, smallestStored)
import Domination.Data.AI.Learning.Transfer (exported, imported)
import Domination.Data.AI.Learning.Tuning (Parameter, Tuning, defaultTuning, numbers, parameters, shown, tuning, typed, weightLimit)
import Domination.Data.AI.Learning.Vector (Vector, clampedTo, component, dot, fromEntries, largest, minus, scale, shortenedTo, toEntries)
import Domination.UI.Learning (moral, weightRows)
import AppState (ModelSort(..))
import Effect (Effect)
import Foreign.Object as Object
import Test.LearningTab (lessonGen, modelGen, vectorGen)
import Test.QuickCheck (Result(..), assertEquals, (<?>))
import Test.QuickCheck.Gen (Gen, arrayOf, chooseInt, elements, frequency, oneOf, vectorOf)
import Test.Room (all_success, quick_check)
import Util (readJson, writeJson)

type EffectTest = { name :: String, test :: Effect Result }

learning_tuning_tests :: Array EffectTest
learning_tuning_tests = parameter_tests <> saved_tuning_tests <> play_tests <> lesson_tests <> kept_tests <> transfer_tests

-- ── Generators ──

type ParameterCase = { name :: String, accepted :: Gen Number, refused :: Gen Number }

-- | What each parameter takes and what it turns down, out to the ends of
-- | what a number can be. A parameter without a case here fails the first
-- | test below.
parameterCases :: Array ParameterCase
parameterCases =
  [ { name: "temperature", accepted: aboveZero, refused: zeroOrLess }
  , { name: "learningRate", accepted: zeroOrMore, refused: belowZero }
  , { name: "averagingRate", accepted: shareAboveZero, refused: oneOf $ NEA.cons' zeroOrLess [ aboveOne ] }
  , { name: "advantageLimit", accepted: aboveZero, refused: zeroOrLess }
  , { name: "stepLimit", accepted: aboveZero, refused: zeroOrLess }
  , { name: "weightLimit", accepted: aboveZero, refused: zeroOrLess }
  , { name: "scoreScale", accepted: aboveZero, refused: zeroOrLess }
  , { name: "outcomeShare", accepted: oneOf $ NEA.cons' (pure 0.0) [ shareAboveZero ], refused: oneOf $ NEA.cons' belowZero [ aboveOne ] }
  ]
  where
    extremes = [ smallest, 1.0e-300, 1.0e-9, 1000.0, 1.0e100, 1.0e300, greatest ]
    ordinary = (_ / 1000.0) <<< toNumber <$> chooseInt 1 100000
    aboveZero = oneOf $ NEA.cons' ordinary [ elements $ NEA.cons' 0.05 extremes ]
    zeroOrMore = oneOf $ NEA.cons' (pure 0.0) [ aboveZero, aboveZero ]
    shareAboveZero = oneOf $ NEA.cons' ((_ / 1000.0) <<< toNumber <$> chooseInt 1 1000)
      [ elements $ NEA.cons' one [ smallest, 1.0e-300 ] ]
    aboveOne = oneOf $ NEA.cons' ((_ + one) <$> ordinary) [ elements $ NEA.cons' 1.0000000000000002 [ greatest ], notFinite ]
    belowZero = oneOf $ NEA.cons' (negate <$> aboveZero) [ notFinite ]
    zeroOrLess = oneOf $ NEA.cons' (pure 0.0) [ belowZero ]
    notFinite = elements $ NEA.cons' nan [ infinity, -infinity ]

smallest :: Number
smallest = 5.0e-324

greatest :: Number
greatest = 1.7976931348623157e308

caseGen :: Gen { parameter :: Parameter, accepted :: Gen Number, refused :: Gen Number }
caseGen = elements $ fromMaybe (NEA.singleton missing) $ NEA.fromArray do
  { name, accepted, refused } <- parameterCases
  parameter <- Array.filter ((_ == name) <<< _.name) parameters
  pure { parameter, accepted, refused }
  where
    missing =
      { parameter:
          { name: "", label: "", explanation: "", accepted: "", get: const zero, set: const $ const $ Left "no parameters" }
      , accepted: pure zero
      , refused: pure zero
      }

-- | Any tuning that is accepted, each number its default a third of the time.
tuningGen :: Gen Tuning
tuningGen = foldM varied defaultTuning parameters
  where
    varied held parameter = do
      number <- maybe (pure $ parameter.get held) _.accepted
        $ Array.find ((_ == parameter.name) <<< _.name) parameterCases
      frequency $ NEA.cons' (Tuple 1.0 $ pure held) [ Tuple 2.0 $ pure $ tuned [ Tuple parameter.name number ] held ]

-- | A tuning with each of these numbers in place of its own.
tuned :: Array (Tuple String Number) -> Tuning -> Tuning
tuned changes held = foldl change held changes
  where
    change current (Tuple name number) = fromMaybe current do
      { set } <- Array.find ((_ == name) <<< _.name) parameters
      hush $ set number current

tunedDefault :: String -> Number -> Tuning
tunedDefault name number = tuned [ Tuple name number ] defaultTuning

-- | Models that learned under one tuning after another, so that their
-- | weights may lie beyond the limit of the one they learn under next.
variedModelGen :: Gen Model
variedModelGen = do
  starting <- startingFrom <$> vectorGen 40
  lessons <- arrayOf $ Tuple <$> tuningGen <*> lessonGen
  pure $ foldl (\model (Tuple under lesson) -> learn under lesson model) starting lessons

optionsGen :: Gen (NonEmptyArray Vector)
optionsGen = do
  count <- chooseInt 0 6
  NEA.cons' <$> vectorGen 12 <*> vectorOf count (vectorGen 12)

-- ── The parameters ──

parameter_tests :: Array EffectTest
parameter_tests =
  [ { name: "Tuning: every parameter on the screen is checked here"
    , test: pure $ assertEquals (_.name <$> parameters) (_.name <$> parameterCases)
    }
  , { name: "Tuning: the defaults are the numbers the bot had as constants, and half of the reward for the outcome"
    , test: pure $ all_success
        [ assertEquals (numbers defaultTuning)
            { temperature: 1.0, learningRate: 6.0, averagingRate: 0.1, advantageLimit: 1.5, stepLimit: 1.0
            , weightLimit: 8.0, scoreScale: 30.0, outcomeShare: 0.5
            }
        , assertEquals (tuning $ numbers defaultTuning) (Right defaultTuning)
        ]
    }
  , { name: "Tuning: every parameter has a label, an explanation and says what it accepts"
    , test: pure $ all_success $ parameters <#> \{ name, label, explanation, accepted } ->
        all (not <<< String.null) [ label, explanation, accepted ] <?> name <> " lacks its words"
    }
  , { name: "Tuning: a parameter set and then read gives the value set, and no other parameter changes"
    , test: quick_check 500 do
        { parameter, accepted } <- caseGen
        number <- accepted
        held <- tuningGen
        pure case parameter.set number held of
          Left reason -> Failed $ parameter.name <> " refused " <> show number <> ": " <> reason
          Right changed -> all_success
            $ [ assertEquals (parameter.get changed) number ]
            <> (Array.filter ((_ /= parameter.name) <<< _.name) parameters <#> \other ->
                  assertEquals (other.get changed) (other.get held))
    }
  , { name: "Tuning: a number outside what a parameter accepts is refused with a reason, NaN and infinities too"
    , test: quick_check 500 do
        { parameter, refused } <- caseGen
        number <- refused
        pure case parameter.set number defaultTuning of
          Left reason -> not (String.null reason) <?> parameter.name <> " refused " <> show number <> " without a reason"
          Right _ -> Failed $ parameter.name <> " accepted " <> show number
    }
  , { name: "Tuning: making one names every number refused, and only those"
    , test: pure $ assertEquals
        (either (map _.name <<< NEA.toArray) (const []) $ tuning (numbers defaultTuning) { temperature = 0.0, outcomeShare = nan, stepLimit = -1.0 })
        [ "temperature", "stepLimit", "outcomeShare" ]
    }
  , { name: "Tuning: what a field shows, typed again, is the number it showed"
    , test: quick_check 500 do
        { parameter, accepted } <- caseGen
        number <- accepted
        let held = tuned [ Tuple parameter.name number ] defaultTuning
        pure $ assertEquals (typed parameter (shown parameter held) defaultTuning) (Right held)
    }
  , { name: "Tuning: text that isn't a finite number is refused by every field"
    , test: pure $ all_success do
        parameter <- parameters
        text <- [ "", "abc", "0,5", "0.1x", "NaN", "Infinity", "-Infinity", "1e999", "--1" ]
        pure $ isLeft (typed parameter text defaultTuning) <?> parameter.name <> " accepted " <> show text
    }
  ]

-- ── Saved tunings ──

saved_tuning_tests :: Array EffectTest
saved_tuning_tests =
  [ { name: "Tuning: any accepted tuning survives being saved and read back"
    , test: quick_check 500 $ tuningGen <#> \held -> assertEquals (readJson $ writeJson held) (Right held)
    }
  , { name: "Tuning: a saved tuning with a number no field accepts, or without one of its numbers, is refused"
    , test: quick_check 300 do
        { parameter, refused } <- caseGen
        number <- refused
        let changed change = readTuning $ writeJson $ edited change $ encodeJson defaultTuning
        pure $ all_success
          [ isLeft (changed $ Object.insert parameter.name $ encodeJson number) <?> parameter.name <> " was read as " <> show number
          , isLeft (changed $ Object.delete parameter.name) <?> parameter.name <> " may be missing"
          ]
    }
  , { name: "Tuning: a saved number too large to hold is refused"
    , test: pure $ isLeft (readTuning $ String.replace (String.Pattern "\"weightLimit\":8") (String.Replacement "\"weightLimit\":1e999")
        $ writeJson defaultTuning) <?> "an infinite weight limit was read"
    }
  ]
  where
    readTuning :: String -> Either String Tuning
    readTuning = readJson

edited :: (Object.Object Json -> Object.Object Json) -> Json -> Json
edited change json = maybe json (fromObject <<< change) $ toObject json

-- ── How it plays ──

play_tests :: Array EffectTest
play_tests =
  [ { name: "Tuned play: likelihoods are finite, never negative and sum to one, for any tuning and any model"
    , test: quick_check 1000 do
        under <- tuningGen
        model <- variedModelGen
        chances <- likelihoods under model <$> optionsGen
        pure $ (all isFinite chances && all (_ >= zero) chances && abs (sum chances - one) < 1.0e-9)
          <?> show { under, chances, model }
    }
  , { name: "Tuned play: a lower temperature never makes the best-scoring play less likely"
    , test: quick_check 1000 do
        { accepted } <- caseNamed "temperature"
        a <- accepted
        b <- accepted
        model <- modelGen
        options <- optionsGen
        let
          best = fromMaybe zero $ maximum $ dot (weights model) <$> options
          chance temperature = sum $ Array.catMaybes $ NEA.toArray $ NEA.zipWith
            (\features likelihood -> if dot (weights model) features == best then Just likelihood else Nothing)
            options
            (likelihoods (tunedDefault "temperature" temperature) model options)
        pure $ (chance (min a b) >= chance (max a b) - 1.0e-12) <?> show { a, b, cooler: chance (min a b), warmer: chance (max a b) }
    }
  , { name: "Tuned play: at the lowest temperature only a best-scoring play is chosen"
    , test: quick_check 300 do
        model <- modelGen
        options <- optionsGen
        draw <- (_ / 1000.0) <<< toNumber <$> chooseInt 0 999
        let { chosen } = decideWith (tunedDefault "temperature" smallest) model ((\features -> { option: features, features }) <$> options) draw
        pure $ assertEquals (Just $ dot (weights model) chosen) (maximum $ dot (weights model) <$> options)
    }
  ]

caseNamed :: String -> Gen ParameterCase
caseNamed name = maybe (pure { name, accepted: pure zero, refused: pure zero }) pure
  $ Array.find ((_ == name) <<< _.name) parameterCases

-- ── How it learns ──

lesson_tests :: Array EffectTest
lesson_tests =
  [ { name: "Tuned learning: under the default tuning a lesson has the very same working and result as before there was tuning"
    , test: quick_check 1000 do
        model <- modelGen
        lesson <- lessonGen
        let studied = study defaultTuning lesson model
        pure $ assertEquals
          { reward: studied.reward, typicalSurprise: studied.typicalSurprise, advantage: studied.advantage, step: studied.step
          , weights: weights studied.model, averageReward: averageReward studied.model
          , rewardDeviation: rewardDeviation studied.model
          }
          (studied_with_constants lesson model)
    }
  , { name: "Tuned learning: under the default tuning a play is exactly as likely as before there was tuning"
    , test: quick_check 500 do
        model <- modelGen
        options <- optionsGen
        let
          scores = dot (weights model) <$> options
          preferences = (\score -> exp $ (score - fromMaybe zero (maximum scores)) / 1.0) <$> scores
        pure $ assertEquals (likelihoods defaultTuning model options) ((_ / sum preferences) <$> preferences)
    }
  , { name: "Tuned learning: after a lesson every weight is finite and within the weight limit, for any tuning and any model"
    , test: quick_check 1000 do
        under <- tuningGen
        model <- variedModelGen
        lesson <- lessonGen
        let studied = study under lesson model
        pure $ all_success
          [ all (\(Tuple _ weight) -> isFinite weight && abs weight <= weightLimit under) (toEntries $ weights studied.model)
              <?> show { under, weights: weights studied.model }
          , all isFinite [ averageReward studied.model, rewardDeviation studied.model, largest studied.step.used, largest studied.step.wanted ]
              <?> show { under, averageReward: averageReward studied.model, rewardDeviation: rewardDeviation studied.model }
          , assertEquals studied.tuning under
          ]
    }
  , { name: "Tuned learning: at a learning rate of 0 no weight within the limit moves"
    , test: quick_check 500 do
        under <- tuned [ Tuple "learningRate" zero ] <$> tuningGen
        lesson <- lessonGen
        model <- variedModelGen
        pure $ all_success
          [ (largest (weights model) > weightLimit under || weights (learn under lesson model) == weights model)
              <?> show (weights (learn under lesson model) `minus` weights model)
          , assertEquals (weights $ learn under lesson model) (clampedTo (weightLimit under) $ weights model)
          ]
    }
  , { name: "Tuned learning: with all of the reward for the outcome the score makes no difference, with none the outcome makes none"
    , test: quick_check 500 do
        under <- tuningGen
        a <- _.verdict <$> lessonGen
        b <- _.verdict <$> lessonGen
        let
          outcomeOnly = reward $ tuned [ Tuple "outcomeShare" one ] under
          scoreOnly = reward $ tuned [ Tuple "outcomeShare" zero ] under
        pure $ all_success
          [ assertEquals (outcomeOnly a) (outcomeOnly a { score = b.score })
          , assertEquals (scoreOnly a) (scoreOnly a { outcome = b.outcome })
          ]
    }
  , { name: "Tuned learning: every reward is within -1 and 1, for any tuning"
    , test: quick_check 1000 do
        under <- tuningGen
        { verdict } <- lessonGen
        let earned = reward under verdict
        pure $ (earned >= -one && earned <= one) <?> show { under, verdict, earned }
    }
  ]

type Working =
  { reward :: Number
  , typicalSurprise :: Number
  , advantage :: { wanted :: Number, used :: Number }
  , step :: { wanted :: Vector, used :: Vector }
  , weights :: Vector
  , averageReward :: Number
  , rewardDeviation :: Number
  }

-- | `study` as it was at commit bd112dc, when its numbers were constants.
studied_with_constants :: Lesson -> Model -> Working
studied_with_constants { verdict, experience } model =
  { reward: earned
  , typicalSurprise: deviation
  , advantage: { wanted: wantedAdvantage, used: advantage }
  , step: { wanted: wantedStep, used: step }
  , weights: clampedTo 8.0 $ weights model <> step
  , averageReward: averageReward model + rateAfter (gamesLearned model) * surprise
  , rewardDeviation: deviation
  }
  where
    earned = (outcomeValue + tanh (toNumber verdict.score / 30.0)) / 2.0
    outcomeValue = case verdict.outcome of
      Won -> 1.0
      Tied -> 0.0
      Lost -> -1.0
    tanh x = 1.0 - 2.0 / (exp (2.0 * x) + 1.0)
    surprise = earned - averageReward model
    deviation = rewardDeviation model + rateAfter (gamesLearned model - 1) * (abs surprise - rewardDeviation model)
    wantedAdvantage = if gamesLearned model == 0 then 0.0 else surprise / max 0.001 deviation
    advantage = clamp (-1.5) 1.5 wantedAdvantage
    direction = fromMaybe mempty $ hush $ decodeJson =<< maybe (Right $ encodeJson {}) Right
      (Object.lookup "direction" =<< toObject (encodeJson experience))
    wantedStep = scale (6.0 * advantage) $ scale (1.0 / toNumber (max 1 $ decisionCount experience)) direction
    step = shortenedTo 1.0 wantedStep
    rateAfter games = max 0.1 $ 1.0 / toNumber (max 1 $ games + 1)

-- ── What is kept ──

kept_tests :: Array EffectTest
kept_tests =
  [ { name: "Kept tuning: a lesson records the tuning it was learned under, and keeps it through being saved"
    , test: quick_check 200 do
        under <- tuningGen
        lesson <- keptUnder under <$> variedModelGen <*> lessonGen
        pure $ all_success
          [ assertEquals (unwrap lesson).tuning under
          , assertEquals (readJson $ writeJson lesson) (Right lesson)
          ]
    }
  , { name: "Kept tuning: a lesson kept before there was tuning was learned under the defaults"
    , test: quick_check 50 do
        lesson <- keptUnder defaultTuning <$> modelGen <*> lessonGen
        pure $ assertEquals (hush $ decodeJson $ edited (Object.delete "tuning") $ encodeJson lesson) (Just lesson)
    }
  , { name: "Kept tuning: a stored tuning is restored beside whatever model there is, and anything else gives the defaults"
    , test: quick_check 100 do
        held <- tuningGen
        model <- variedModelGen
        let kept = restore $ [ modelRecord model ] <> (tuningChanges held).puts
        pure $ all_success
          [ assertEquals kept.tuning held
          , assertEquals kept.model (Just model)
          , assertEquals (restore [ { key: tuningKey, value: "{\"temperature\":0}" } ]).tuning defaultTuning
          , assertEquals (restore []).tuning defaultTuning
          ]
    }
  , { name: "Kept tuning: the default tuning is kept as no record at all"
    , test: pure $ assertEquals (tuningChanges defaultTuning) { puts: [], deletes: [ tuningKey ] }
    }
  , { name: "Kept tuning: a model's weights read back as they were, whatever limit they were learned under"
    , test: quick_check 200 $ variedModelGen <#> \model -> assertEquals (readJson $ writeJson model) (Right model)
    }
  , { name: "Kept tuning: the model view marks the weights at the limit of the tuning in force"
    , test: pure $ all_success
        [ assertEquals (atLimit defaultTuning) [ "gain.cost" ]
        , assertEquals (atLimit $ tunedDefault "weightLimit" 2.0) [ "gain.cost", "gain.points" ]
        , assertEquals (atLimit $ tunedDefault "weightLimit" 9.0) []
        ]
    }
  , { name: "Kept tuning: a lesson's closing sentence accounts for what moved the weights"
    , test: pure $ all_success
        [ says "no weight moved" $ keptUnder defaultTuning blankModel won
        , says "toward the plays it made" $ keptUnder defaultTuning seasoned won
        , says "learning rate is 0" $ keptUnder (tunedDefault "learningRate" 0.0) seasoned won
        , says "1 weight was brought back" $ keptUnder (tunedDefault "weightLimit" 2.0) (startingFrom $ fromEntries [ Tuple "gain.points" 3.0 ]) won
        , says "1 weight was brought back"
            $ keptUnder (tuned [ Tuple "weightLimit" 2.0, Tuple "learningRate" 0.0 ] defaultTuning) (learn defaultTuning lost $ startingFrom $ fromEntries [ Tuple "gain.points" 3.0 ]) won
        ]
    }
  ]
  where
    keptUnder :: Tuning -> Model -> Lesson -> Entry
    keptUnder under model lesson = entry (smallestStored defaults) { serial: 1, learnedAt: 0.0 } model $ study under lesson model
    atLimit under = _.name <$> Array.filter _.atLimit
      (weightRows under ByName "gain." $ startingFrom $ fromEntries [ Tuple "gain.cost" 8.0, Tuple "gain.points" 2.0 ])
    says wanted lesson = String.contains (String.Pattern wanted) (moral lesson) <?> moral lesson
    choice = NEA.cons' { option: 0, features: fromEntries [ Tuple "gain.cost" 1.0 ] } [ { option: 1, features: mempty } ]
    experience = (decideWith defaultTuning blankModel choice 0.1).experience
    won = { verdict: { outcome: Won, score: 30 }, experience }
    lost = { verdict: { outcome: Lost, score: 0 }, experience }
    seasoned = learn defaultTuning lost blankModel

-- ── Copy and import ──

transfer_tests :: Array EffectTest
transfer_tests =
  [ { name: "Transfer: what is imported is the model and tuning that were copied"
    , test: quick_check 300 do
        held <- { model: _, tuning: _ } <$> variedModelGen <*> tuningGen
        pure $ assertEquals (imported $ exported held) (Right held)
    }
  , { name: "Transfer: text that isn't a usable model and tuning is refused, saying what is wrong"
    , test: pure $ all_success
        [ refusedSaying "JSON" "not json"
        , refusedSaying "model" "{}"
        , refusedSaying "tuning" $ changed $ Object.delete "tuning"
        , refusedSaying "schema 1" $ changed $ Object.update (Just <<< edited (Object.insert "schema" $ encodeJson 1)) "model"
        , refusedSaying "schema 1" "{\"model\":{\"schema\":1},\"tuning\":{}}"
        , refusedSaying "temperature: It must be above 0" $ changed
            $ Object.update (Just <<< edited (Object.insert "temperature" $ encodeJson 0)) "tuning"
        , refusedSaying "stepLimit" $ changed $ Object.update (Just <<< edited (Object.delete "stepLimit")) "tuning"
        , refusedSaying "gain.cost" $ String.replace (String.Pattern "\"weights\":{}") (String.Replacement "\"weights\":{\"gain.cost\":1e999}")
            $ exported { model: blankModel, tuning: defaultTuning }
        ]
    }
  ]
  where
    changed change = writeJson $ edited change $ fromMaybe (encodeJson {}) $ hush $ readJson
      $ exported { model: initialModel, tuning: defaultTuning }
    refusedSaying wanted text = case imported text of
      Left reason -> (String.contains (String.Pattern wanted) reason && String.length reason < 200) <?> "refused saying: " <> reason
      Right _ -> Failed $ "imported " <> text
