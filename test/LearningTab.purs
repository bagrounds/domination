module Test.LearningTab
  ( learning_tab_tests
  , lessonGen
  , modelGen
  , vectorGen
  ) where

import Prelude

import AppState (ModelSort(..))
import Data.Argonaut.Core (fromObject, toObject)
import Data.Argonaut.Decode.Class (decodeJson)
import Data.Argonaut.Encode.Class (encodeJson)
import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Either (Either(..), either, hush, isLeft)
import Data.Foldable (all, and, fold, foldl)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Newtype (unwrap)
import Data.Number (abs)
import Data.String as String
import Data.Tuple (Tuple(..))
import Domination.Data.AI.Learning (Decision, Lesson, Model, Option, Outcome(..), Study, blankModel, gamesLearned, initialModel, startingFrom, weights)
import Domination.Data.AI.Learning as Learning
import Domination.Data.AI.Learning.Archive (lessonKey, lessonRecord, modelRecord, restore, settingsRecord, usableModel)
import Domination.Data.AI.Learning.Glossary (label, labelled)
import Domination.Data.AI.Learning.Journal (Entry, Journal, changeSize, entries, entry, latest, nextSerial, noLessons, record, rewards, serialOf, shorten, split, winBlocks)
import Domination.Data.AI.Learning.Preferences (Preferences, blockSize, defaults, gamesPerPoint, lessonCount, lessonsKept, reaches, restored, settings, smallestListed, smallestStored)
import Domination.Data.AI.Learning.Pretrained as Pretrained
import Domination.Data.AI.Learning.Tuning (defaultTuning)
import Domination.Data.Room (Room(..))
import Domination.Data.StorageInventory (Group(..), Locator(..), Owner(..), Selection(..), classify, describeItem, groupOf, inventory, isDeletable, item, removalPlan)
import Domination.Data.AI.Learning.Vector (Vector, clampedTo, component, dimensions, fromEntries, largest, toEntries)
import Domination.UI.Learning (WeightRow)
import Domination.UI.Learning as Tab
import Effect (Effect)
import Foreign.Object as Object
import Test.QuickCheck (Result(..), assertEquals, (<?>))
import Test.QuickCheck.Gen (Gen, arrayOf, chooseInt, elements, oneOf, vectorOf)
import Test.Room (all_success, quick_check)
import Util (readJson, writeJson)

type EffectTest = { name :: String, test :: Effect Result }

learning_tab_tests :: Array EffectTest
learning_tab_tests = study_tests <> journal_tests <> setting_tests <> glossary_tests <> archive_tests <> model_view_tests <> storage_panel_tests

-- ── The bot under its default tuning ──

decideWith :: forall a. Model -> NEA.NonEmptyArray (Option a) -> Number -> Decision a
decideWith = Learning.decideWith defaultTuning

study :: Lesson -> Model -> Study
study = Learning.study defaultTuning

learn :: Lesson -> Model -> Model
learn = Learning.learn defaultTuning

weightRows :: ModelSort -> String -> Model -> Array WeightRow
weightRows = Tab.weightRows defaultTuning

weightLimit :: Number
weightLimit = 8.0

-- ── Generators ──

featureNames :: NEA.NonEmptyArray String
featureNames = NEA.cons' "gain.cost" [ "gain.points", "buy.unspent", "play.always", "gain.isTreasure", "choose.draws" ]

vectorGen :: Int -> Gen Vector
vectorGen reach = fromEntries <$> arrayOf
  (Tuple <$> elements featureNames <*> ((_ / 4.0) <<< toNumber <$> chooseInt (-reach) reach))

lessonGen :: Gen Lesson
lessonGen = do
  outcome <- elements $ NEA.cons' Won [ Tied, Lost ]
  score <- chooseInt (-30) 120
  decisions <- chooseInt 0 6
  experiences <- vectorOf decisions do
    count <- chooseInt 2 4
    options <- vectorOf count $ vectorGen 12
    draw <- (_ / 100.0) <<< toNumber <$> chooseInt 0 99
    pure $ maybe mempty (\offered -> (decideWith blankModel offered draw).experience)
      $ NEA.fromArray $ Array.mapWithIndex (\option features -> { option, features }) options
  pure { verdict: { outcome, score }, experience: fold experiences }

-- | Models that have learned no game, one game or several, some with
-- | weights at the limit.
modelGen :: Gen Model
modelGen = foldl (flip learn) <<< startingFrom <$> vectorGen 40 <*> arrayOf lessonGen

preferencesWith :: Array { name :: String, text :: String } -> Preferences
preferencesWith = either (const defaults) identity <<< restored

keeping :: Int -> Preferences
keeping count = preferencesWith [ { name: "lessonsKept", text: show count } ]

entryGen :: Int -> Gen Entry
entryGen serial = do
  model <- modelGen
  lesson <- lessonGen
  stored <- elements $ NEA.cons' "0" [ "0.001", "0.1" ]
  pure $ entry (smallestStored $ preferencesWith [ { name: "smallestStored", text: stored } ])
    { serial, learnedAt: toNumber serial * 1000.0 } model (study lesson model)

-- ── study ──

study_tests :: Array EffectTest
study_tests =
  [ { name: "Study: learning from a lesson gives the model the lesson's working ends with"
    , test: quick_check 300 do
        model <- modelGen
        lesson <- lessonGen
        pure $ assertEquals (learn lesson model) (study lesson model).model
    }
  , { name: "Study: the weights afterwards are the weights before plus the step used, held to the weight limit"
    , test: quick_check 300 do
        model <- modelGen
        lesson <- lessonGen
        let studied = study lesson model
        pure $ assertEquals (weights studied.model) (clampedTo weightLimit $ weights model <> studied.step.used)
    }
  , { name: "Study: the step and the advantage used stay within their limits, and equal what was wanted where no limit applied"
    , test: quick_check 300 do
        model <- modelGen
        lesson <- lessonGen
        let { step, advantage } = study lesson model
        pure $ all_success
          [ (largest step.used <= 1.0 + 1.0e-9) <?> "the step used reaches " <> show (largest step.used)
          , (abs advantage.used <= 1.5) <?> "the advantage used is " <> show advantage.used
          , (abs advantage.wanted > 1.5 || advantage.used == advantage.wanted) <?> "an advantage within its limit changed"
          , (largest step.wanted > 1.0 || step.used == step.wanted) <?> "a step within its limit changed"
          ]
    }
  , { name: "Study: a model's first lesson moves no weight"
    , test: quick_check 200 do
        starting <- vectorGen 40
        lesson <- lessonGen
        let studied = study lesson $ startingFrom starting
        pure $ all_success
          [ assertEquals (weights studied.model) (weights $ startingFrom starting)
          , assertEquals studied.step.used mempty
          , assertEquals studied.advantage { wanted: 0.0, used: 0.0 }
          , assertEquals (gamesLearned studied.model) 1
          ]
    }
  , { name: "Study: the pinned weights are exactly those at the limit afterwards"
    , test: quick_check 300 do
        model <- modelGen
        lesson <- lessonGen
        let studied = study lesson model
        pure $ assertEquals (Array.sort studied.pinned)
          (Array.sort $ Array.mapMaybe (\(Tuple name weight) -> if abs weight >= weightLimit then Just name else Nothing)
            $ toEntries $ weights studied.model)
    }
  , { name: "Study: the working reports the lesson it was given and what the model expected"
    , test: quick_check 200 do
        model <- modelGen
        lesson <- lessonGen
        let studied = study lesson model
        pure $ all_success
          [ assertEquals studied.verdict lesson.verdict
          , (studied.reward >= -1.0 && studied.reward <= 1.0) <?> "the reward is " <> show studied.reward
          , (studied.typicalSurprise >= 0.0) <?> "games vary by " <> show studied.typicalSurprise
          ]
    }
  ]

-- ── The journal ──

data Turn = Learn | Keep Int

turnGen :: Gen Turn
turnGen = oneOf $ NEA.cons' (pure Learn) [ pure Learn, Keep <$> chooseInt 0 6 ]

type Followed = { journal :: Journal, preferences :: Preferences, within :: Boolean }

journal_tests :: Array EffectTest
journal_tests =
  [ { name: "Journal: it never holds more lessons than its setting, whatever is learned and however the setting changes"
    , test: quick_check 100 do
        turns <- arrayOf turnGen
        lessons <- vectorOf (Array.length turns) $ entryGen 0
        let
          take followed (Tuple turn lesson) = checked case turn of
            Learn -> followed
              { journal = (record (lessonsKept followed.preferences) (renumbered (nextSerial followed.journal) lesson) followed.journal).journal }
            Keep count -> followed
              { preferences = keeping count
              , journal = (shorten (lessonsKept $ keeping count) followed.journal).journal
              }
          checked followed = followed
            { within = followed.within
                && Array.length (entries followed.journal) <= lessonCount (lessonsKept followed.preferences)
            }
          ended = foldl take { journal: noLessons, preferences: keeping 3, within: true } $ Array.zip turns lessons
        pure $ ended.within <?> "the journal outgrew its setting: " <> show (serialOf <$> entries ended.journal)
    }
  , { name: "Journal: lessons are kept newest first, and shortening lets go of the oldest"
    , test: quick_check 100 do
        count <- chooseInt 0 8
        kept <- chooseInt 0 8
        lessons <- vectorOf count $ entryGen 0
        let
          full = foldl (\journal lesson -> (record (lessonsKept $ keeping 100) (renumbered (nextSerial journal) lesson) journal).journal)
            noLessons lessons
          shortened = shorten (lessonsKept $ keeping kept) full
          newest = Array.reverse $ Array.range 1 count
        pure $ all_success
          [ assertEquals (serialOf <$> entries full) (if count == 0 then [] else newest)
          , assertEquals (serialOf <$> entries shortened.journal) (Array.take kept $ serialOf <$> entries full)
          , assertEquals shortened.dropped (Array.drop kept $ serialOf <$> entries full)
          , assertEquals (serialOf <$> latest full) (Array.head $ serialOf <$> entries full)
          ]
    }
  , { name: "Journal: a journal kept at no lessons holds none, and says which it let go of"
    , test: quick_check 50 $ entryGen 7 <#> \lesson ->
        assertEquals (record (lessonsKept $ keeping 0) lesson noLessons) { journal: noLessons, dropped: [ 7 ] }
    }
  , { name: "Journal: lessons and settings survive being saved and read back"
    , test: quick_check 100 do
        lessons <- arrayOf $ entryGen 0
        kept <- chooseInt 0 300
        places <- chooseInt 0 10
        let
          journal = foldl (\held lesson -> (record (lessonsKept $ keeping 100) (renumbered (nextSerial held) lesson) held).journal) noLessons lessons
          preferences = preferencesWith
            [ { name: "lessonsKept", text: show kept }, { name: "decimalPlaces", text: show places }, { name: "smallestListed", text: "0.25" } ]
        pure $ all_success
          [ assertEquals (readJson $ writeJson journal) (Right journal)
          , assertEquals (readJson $ writeJson preferences) (Right preferences)
          ]
    }
  , { name: "Journal: a lesson kept under another model schema, or damaged, is refused"
    , test: quick_check 50 $ entryGen 1 <#> \lesson -> all_success
        [ assertEquals (isLeft (decodeJson (withSchema 1 lesson) :: Either _ Entry)) true
        , assertEquals (hush (decodeJson (withSchema 2 lesson)) :: Maybe Entry) (Just lesson)
        , assertEquals (isLeft (readJson "{\"serial\":1}" :: Either String Entry)) true
        ]
    }
  , { name: "Journal: a lesson's changes are the weights that differ between the model before and after, largest first"
    , test: quick_check 200 do
        model <- modelGen
        lesson <- lessonGen
        let
          studied = study lesson model
          kept = unwrap $ entry (smallestStored $ preferencesWith [ { name: "smallestStored", text: "0" } ]) { serial: 1, learnedAt: 0.0 } model studied
          names = Array.nub $ dimensions (weights model) <> dimensions (weights studied.model)
          differing = Array.filter (\name -> component name (weights model) /= component name (weights studied.model)) names
        pure $ all_success
          [ assertEquals (Array.sort $ _.name <$> kept.changes) (Array.sort differing)
          , assertEquals kept.moved (Array.length differing)
          , and (kept.changes <#> \change -> change.before == component change.name (weights model)
              && change.after == component change.name (weights studied.model)) <?> "a change misreports a weight"
          , assertEquals (changeSize <$> kept.changes) (Array.reverse $ Array.sort $ changeSize <$> kept.changes)
          , assertEquals kept.game (gamesLearned studied.model)
          ]
    }
  , { name: "Journal: a lesson stores the changes that reach its threshold, and lists those that reach the listing threshold"
    , test: quick_check 200 do
        lesson <- entryGen 1
        listedFrom <- elements $ NEA.cons' "0" [ "0.01", "0.5" ]
        let
          threshold = smallestListed $ preferencesWith [ { name: "smallestListed", text: listedFrom } ]
          { listed, smaller } = split threshold lesson
        pure $ all_success
          [ assertEquals (listed <> smaller) (unwrap lesson).changes
          , all (reaches threshold <<< changeSize) listed <?> "a listed change is below the threshold"
          , all (not <<< reaches threshold <<< changeSize) smaller <?> "a smaller change reaches the threshold"
          , ((unwrap lesson).moved >= Array.length (unwrap lesson).changes) <?> "more changes stored than weights moved"
          ]
    }
  , { name: "Journal: the charts cover every kept game, oldest first, in blocks no larger than asked"
    , test: quick_check 100 do
        lessons <- arrayOf $ entryGen 0
        games <- chooseInt 1 5
        let
          journal = foldl (\held lesson -> (record (lessonsKept $ keeping 100) (renumbered (nextSerial held) lesson) held).journal) noLessons lessons
          block = gamesPerPoint $ preferencesWith [ { name: "gamesPerPoint", text: show games } ]
          blocks = winBlocks block journal
          won = Array.length $ Array.filter ((_ == Won) <<< _.outcome <<< unwrap) lessons
        pure $ all_success
          [ assertEquals (rewards journal) (_.reward <<< unwrap <$> lessons)
          , assertEquals (Array.foldl (+) 0 $ _.games <$> blocks) (Array.length lessons)
          , assertEquals (Array.foldl (+) 0 $ _.wins <$> blocks) won
          , all (\{ games: held, wins } -> held >= 1 && held <= blockSize block && wins <= held) blocks <?> show blocks
          ]
    }
  ]
  where
    withSchema schema lesson = maybe (encodeJson lesson) (fromObject <<< Object.insert "schema" (encodeJson schema))
      $ toObject $ encodeJson lesson

renumbered :: Int -> Entry -> Entry
renumbered serial lesson = fromMaybe lesson $ hush $ decodeJson
  $ maybe (encodeJson lesson) (fromObject <<< Object.insert "serial" (encodeJson serial)) $ toObject $ encodeJson lesson

-- ── Settings ──

type SettingCase = { name :: String, accepted :: Gen String, refused :: Gen String }

-- | What each setting takes and what it turns down. A setting without a
-- | case here fails the first test below.
settingCases :: Array SettingCase
settingCases =
  [ { name: "lessonsKept", accepted: show <$> chooseInt 0 1000000, refused: oneOf $ NEA.cons' (show <$> chooseInt (-1000) (-1)) [ notWhole ] }
  , { name: "smallestListed", accepted: amountGen, refused: oneOf $ NEA.cons' negativeAmount [ notNumber ] }
  , { name: "smallestStored", accepted: amountGen, refused: oneOf $ NEA.cons' negativeAmount [ notNumber ] }
  , { name: "decimalPlaces", accepted: show <$> chooseInt 0 10, refused: oneOf $ NEA.cons' (show <$> chooseInt 11 1000) [ show <$> chooseInt (-1000) (-1), notWhole ] }
  , { name: "gamesPerPoint", accepted: show <$> chooseInt 1 1000000, refused: oneOf $ NEA.cons' (show <$> chooseInt (-1000) 0) [ notWhole ] }
  ]
  where
    amountGen = show <<< (_ / 1000.0) <<< toNumber <$> chooseInt 0 5000000
    negativeAmount = show <<< (_ / -1000.0) <<< toNumber <$> chooseInt 1 5000
    notWhole = elements $ NEA.cons' "" [ "abc", "1.5", "3 lessons", "1e3", "NaN", "99999999999999999999" ]
    notNumber = elements $ NEA.cons' "" [ "abc", "1,5", "0.1x", "NaN", "Infinity", "1e999", "--1" ]

setting_tests :: Array EffectTest
setting_tests =
  [ { name: "Settings: every setting on the screen is checked here"
    , test: pure $ assertEquals (_.name <$> settings) (_.name <$> settingCases)
    }
  , { name: "Settings: a value a setting accepts is taken as typed, and changes no other setting"
    , test: quick_check 300 do
        chosen <- elements $ fromMaybe (NEA.singleton emptyCase) $ NEA.fromArray settingCases
        text <- chosen.accepted
        pure $ all_success $ Array.filter ((_ == chosen.name) <<< _.name) settings <#> \setting ->
          case setting.typed text defaults of
            Left reason -> Failed $ chosen.name <> " refused " <> show text <> ": " <> reason
            Right changed -> all_success
              $ [ assertEquals (setting.shown changed) text ]
              <> (Array.filter ((_ /= chosen.name) <<< _.name) settings <#> \other ->
                    assertEquals (other.shown changed) (other.shown defaults))
    }
  , { name: "Settings: a value outside what a setting accepts is refused with a reason"
    , test: quick_check 300 do
        chosen <- elements $ fromMaybe (NEA.singleton emptyCase) $ NEA.fromArray settingCases
        text <- chosen.refused
        pure $ all_success $ Array.filter ((_ == chosen.name) <<< _.name) settings <#> \setting ->
          case setting.typed text defaults of
            Left reason -> not (String.null reason) <?> chosen.name <> " refused " <> show text <> " without a reason"
            Right _ -> Failed $ chosen.name <> " accepted " <> show text
    }
  , { name: "Settings: the defaults are 200 lessons, 0.001, 0.001, 3 places and 10 games, and each says what it accepts"
    , test: pure $ all_success
        [ assertEquals ((\setting -> setting.shown defaults) <$> settings) [ "200", "0.001", "0.001", "3", "10" ]
        , all (\setting -> not (String.null setting.label) && not (String.null setting.accepted)) settings <?> "a setting lacks its label"
        ]
    }
  , { name: "Settings: saved settings holding a value no setting accepts are not read back"
    , test: pure $ all_success
        [ assertEquals (isLeft (readJson "{\"lessonsKept\":-1,\"smallestListed\":0.001,\"smallestStored\":0.001,\"decimalPlaces\":3,\"gamesPerPoint\":10}" :: Either String Preferences)) true
        , assertEquals (isLeft (readJson "{\"lessonsKept\":5,\"smallestListed\":0.001,\"smallestStored\":0.001,\"decimalPlaces\":11,\"gamesPerPoint\":10}" :: Either String Preferences)) true
        , assertEquals (lessonCount <<< lessonsKept <$> (readJson "{\"lessonsKept\":5,\"smallestListed\":0.001,\"smallestStored\":0.001,\"decimalPlaces\":3,\"gamesPerPoint\":10}" :: Either String Preferences)) (Right 5)
        ]
    }
  ]
  where
    emptyCase = { name: "", accepted: pure "", refused: pure "" }

-- ── Labels ──

glossary_tests :: Array EffectTest
glossary_tests =
  [ { name: "Labels: every feature the bot starts with has a label of its own"
    , test: pure $ all_success $ dimensions Pretrained.weights <#> \name ->
        (maybe false (\text -> not (String.null text) && text /= name) $ labelled name) <?> name <> " has no label"
    }
  , { name: "Labels: a name with a part nobody knows falls back to itself, and no label is empty"
    , test: quick_check 200 do
        known <- elements $ fromMaybe (NEA.singleton "buy.always") $ NEA.fromArray $ dimensions Pretrained.weights
        suffix <- elements $ NEA.cons' ".mystery" [ "*mystery", ".x.y.z", "*late*late" ]
        pure $ all_success
          [ assertEquals (label $ known <> suffix) (known <> suffix)
          , assertEquals (label "mystery") "mystery"
          , not (String.null $ label known) <?> known
          ]
    }
  , { name: "Labels: a label is built from the parts of the name"
    , test: pure $ all_success
        [ assertEquals (label "gain.isVictory") "Gaining a card that is a Victory"
        , assertEquals (label "gain.points*late") "Gaining a card worth more points, late in the game"
        , assertEquals (label "buy.unspent") "Buying with coins left over"
        , assertEquals (label "move.trashes.self.draws") "Trashing a card that lets you draw"
        , assertEquals (isJust $ labelled "react.done") true
        ]
    }
  ]

-- ── What the store holds ──

archive_tests :: Array EffectTest
archive_tests =
  [ { name: "Archive: a model, settings and lessons read back as they were stored"
    , test: quick_check 50 do
        model <- modelGen
        lessons <- arrayOf $ entryGen 0
        let
          preferences = keeping 4
          journal = foldl (\held lesson -> (record (lessonsKept preferences) (renumbered (nextSerial held) lesson) held).journal) noLessons lessons
          kept = restore $ [ modelRecord model, settingsRecord preferences ] <> (lessonRecord <$> entries journal)
        pure $ all_success
          [ assertEquals kept.model (Just model)
          , assertEquals kept.preferences preferences
          , assertEquals kept.journal journal
          , assertEquals kept.outdated []
          ]
    }
  , { name: "Archive: an empty store gives no model, the default settings and no lessons"
    , test: pure $ assertEquals (restore []) { model: Nothing, tuning: defaultTuning, preferences: defaults, journal: noLessons, outdated: [] }
    }
  , { name: "Archive: lessons the settings no longer keep, and lessons that can't be read, are named for deletion"
    , test: quick_check 50 do
        lessons <- vectorOf 5 $ entryGen 0
        let
          numbered = Array.mapWithIndex (\index -> renumbered $ index + 1) lessons
          kept = restore $ [ settingsRecord $ keeping 2, { key: lessonKey 9, value: "not a lesson" } ] <> (lessonRecord <$> numbered)
        pure $ all_success
          [ assertEquals (serialOf <$> entries kept.journal) [ 5, 4 ]
          , assertEquals (Array.sort kept.outdated) (Array.sort $ lessonKey <$> [ 1, 2, 3, 9 ])
          ]
    }
  , { name: "Archive: only a model this version can read counts as usable"
    , test: pure $ all_success
        [ assertEquals (usableModel $ writeJson initialModel) true
        , assertEquals (usableModel "{\"schema\":1,\"weights\":{},\"averageReward\":0,\"rewardDeviation\":0,\"gamesLearned\":0}") false
        , assertEquals (usableModel "nonsense") false
        ]
    }
  ]

-- ── The model view ──

model_view_tests :: Array EffectTest
model_view_tests =
  [ { name: "Model view: every weight is listed once with its start, its value now and the drift between them"
    , test: quick_check 50 do
        model <- foldl (flip learn) initialModel <$> arrayOf lessonGen
        sort <- elements $ NEA.cons' BySize [ ByDrift, ByName ]
        let rows = weightRows sort "" model
        pure $ all_success
          [ assertEquals (Array.sort $ _.name <$> rows)
              (Array.sort $ Array.nub $ dimensions (weights initialModel) <> dimensions (weights model))
          , all (\row -> row.now == component row.name (weights model) && row.start == component row.name (weights initialModel)
              && row.drift == row.now - row.start && row.atLimit == (abs row.now >= weightLimit)) rows <?> "a row misreports a weight"
          ]
    }
  , { name: "Model view: sorting is by size, by drift or by name, and the filter matches names and labels"
    , test: pure $ all_success
        [ assertEquals (abs <<< _.now <$> bySize) (Array.reverse $ Array.sort $ abs <<< _.now <$> bySize)
        , assertEquals (_.name <$> weightRows ByName "" initialModel) (Array.sort $ _.name <$> bySize)
        , all (String.contains (String.Pattern "gain.") <<< _.name) (weightRows BySize "GAIN." initialModel) <?> "the filter let another name through"
        , (Array.length (weightRows BySize "victory" initialModel) > 0) <?> "the filter doesn't match labels"
        , assertEquals (Array.length $ weightRows BySize "no such feature" initialModel) 0
        , Array.any _.atLimit bySize <?> "no starting weight is at the limit"
        ]
    }
  ]
  where
    bySize = weightRows BySize "" initialModel

-- ── The Storage tab ──

storage_panel_tests :: Array EffectTest
storage_panel_tests =
  [ { name: "Storage tab: the learning data is one entry, the Learning Bot's, among the preferences, with its size"
    , test: pure $ all_success
        [ assertEquals (classify context LearningData) LearningBot
        , assertEquals (groupOf context learning) Preferences
        , assertEquals (isDeletable learning) true
        , assertEquals ((_.size <$> _) <<< _.items <$> inventory context [ { locator: LearningData, size: Just 6012 } ]) [ [ Just 6012 ] ]
        , String.contains (String.Pattern "Learning Bot") (describeItem learning).label <?> (describeItem learning).label
        ]
    }
  , { name: "Storage tab: clearing the learning data, alone or with everything, reloads every page that holds the model"
    , test: pure $ all_success $ [ OneItem LearningData, WholeGroup Preferences, AllDomination ] <#> \selection ->
        let plan = removalPlan context [ learning ] selection
        in (map _.locator plan.items == [ LearningData ] && plan.reloadsThisPage && plan.advancesGeneration && not plan.touchesRoomSync)
          <?> show selection
    }
  ]
  where
    context = { room: GlobalRoom, version: "v0.51.0", scope: "https://example.test/" }
    learning = item context { locator: LearningData, size: Just 6012 }
