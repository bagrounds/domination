module Test.LearningBot
  ( Played
  , Quiet
  , learning_bot_tests
  , play_game
  , quietly
  , train
  ) where

import Prelude

import AppState (newConfig)
import AppState as AppState
import Data.Argonaut.Core (Json)
import Data.Argonaut.Decode.Class (decodeJson)
import Data.Argonaut.Encode.Class (encodeJson)
import Data.Array ((..))
import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Either (Either(..), isLeft)
import Control.Monad.Rec.Class (class MonadRec, Step(..), tailRecM)
import Data.Foldable (all, and, any, foldM, foldMap, foldl, sum)
import Data.Int (toNumber)
import Data.Lens.Setter (over)
import Data.List (List(..), (:))
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Number (abs, isFinite)
import Data.String as String
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Data.Unfoldable (replicateA)
import Domination.Capability.Log (class Log)
import Domination.Capability.Random (class Random, RandomM, randomBoolean, randomElement, randomIntBetween, runRandomM, shuffle)
import Domination.Data.AI (Bot)
import Domination.Data.AI as AI
import Domination.Data.AI.Learning (Decision, Experience, Lesson, Model, Option, Outcome(..), Verdict, averageReward, blankModel, decisionCount, drawnIndex, gamesLearned, initialModel, startingFrom, verdictFor, weights)
import Domination.Data.AI.Learning as Learning
import Domination.Data.AI.Learning.Checkpoint (Checkpoint(..), checkpoint, fingerprint, resume)
import Domination.Data.AI.Learning.Episode (Conclusion(..), Episode(..), Following, Gap(..), Moment, Report(..), begun, describe, forget, observe, record)
import Domination.Data.AI.Learning.Features (features)
import Domination.Data.AI.Learning.Tuning (defaultTuning)
import Domination.Data.AI.Learning.Vector (Vector, clampedTo, component, dimensions, dot, fromEntries, largest, minus, scale, shortenedTo, toEntries)
import Domination.Data.AI.Strategy (Strategy(..), allStrategies, botName)
import Domination.Data.Card (Card)
import Domination.Data.Card as Card
import Domination.Data.Cards as Cards
import Domination.Data.Choice (Choice(..))
import Domination.Data.Constraint (Constraint(..))
import Domination.Data.Filter as Filter
import Domination.Data.Game (Game)
import Domination.Data.Game as Game
import Domination.Data.Game.Engine as Engine
import Domination.Data.Phase (Phase(..))
import Domination.Data.Pile as Pile
import Domination.Data.Play (Play(..))
import Domination.Data.Room (Room(..))
import Domination.Data.Player as Player
import Domination.Data.Reaction (Reaction(..))
import Domination.Data.Result (Result(..)) as Game
import Domination.Data.StorageKey (DeviceKey(..), RoomKey(..), StorageKey(..), allDeviceKeys, parseKey, printKey)
import Domination.Data.Undo (historySlots)
import Effect (Effect)
import Test.QuickCheck (Result(..), assertEquals, (<?>))
import Test.QuickCheck.Gen (Gen, arrayOf, chooseInt, elements, vectorOf)
import Test.Room (all_success, quick_check)
import Util (readJson, writeJson)

type EffectTest = { name :: String, test :: Effect Result }

learning_bot_tests :: Array EffectTest
learning_bot_tests =
  vector_tests
    <> policy_tests
    <> learning_tests
    <> feature_tests
    <> candidate_tests
    <> episode_tests
    <> checkpoint_tests
    <> roster_tests
    <> storage_tests
    <> simulation_tests

-- ── The bot under its default tuning ──

likelihoods :: Model -> NEA.NonEmptyArray Vector -> NEA.NonEmptyArray Number
likelihoods = Learning.likelihoods defaultTuning

decideWith :: forall a. Model -> NEA.NonEmptyArray (Option a) -> Number -> Decision a
decideWith = Learning.decideWith defaultTuning

reward :: Verdict -> Number
reward = Learning.reward defaultTuning

learn :: Lesson -> Model -> Model
learn = Learning.learn defaultTuning

-- ── Vectors ──

vector_tests :: Array EffectTest
vector_tests =
  [ { name: "Vector: adding is associative and commutative, and adding nothing changes nothing"
    , test: quick_check 200 do
        a <- vectorGen
        b <- vectorGen
        c <- vectorGen
        pure $ all_success
          [ assertEquals ((a <> b) <> c) (a <> (b <> c))
          , assertEquals (a <> b) (b <> a)
          , assertEquals (a <> mempty) a
          ]
    }
  , { name: "Vector: a vector less itself is nothing"
    , test: quick_check 200 $ vectorGen <#> \a -> assertEquals (a `minus` a) mempty
    }
  , { name: "Vector: the dot product is linear in each vector"
    , test: quick_check 200 do
        a <- vectorGen
        b <- vectorGen
        c <- vectorGen
        factor <- toNumber <$> chooseInt (-5) 5
        pure $ all_success
          [ assertEquals (dot (a <> b) c) (dot a c + dot b c)
          , assertEquals (dot (scale factor a) c) (factor * dot a c)
          , assertEquals (dot a c) (dot c a)
          ]
    }
  , { name: "Vector: entries naming the same dimension add up, and unnamed dimensions are zero"
    , test: pure $ all_success
        [ assertEquals (component "a" $ fromEntries [ Tuple "a" 1.0, Tuple "a" 2.0 ]) 3.0
        , assertEquals (component "b" $ fromEntries [ Tuple "a" 1.0 ]) 0.0
        , assertEquals (fromEntries [ Tuple "a" 1.0, Tuple "a" (-1.0) ]) mempty
        ]
    }
  , { name: "Vector: clamping holds every component within the limit"
    , test: quick_check 200 do
        a <- vectorGen
        limit <- toNumber <$> chooseInt 0 6
        pure $ all (\(Tuple _ value) -> abs value <= limit) (toEntries $ clampedTo limit a)
          <?> show a <> " clamped to " <> show limit
    }
  , { name: "Vector: shortening keeps the direction and reaches no further than the limit"
    , test: quick_check 200 do
        a <- vectorGen
        limit <- toNumber <$> chooseInt 1 6
        let shortened = shortenedTo limit a
        pure $ all_success
          [ (largest shortened <= limit + 1.0e-9) <?> show shortened
          , (largest a > limit || shortened == a) <?> "a vector within the limit changed"
          , (abs (dot shortened a * largest a - dot a a * largest shortened) < 1.0e-6) <?> "the direction changed"
          ]
    }
  , { name: "Vector: survives being saved and read back"
    , test: quick_check 200 $ vectorGen <#> \a ->
        assertEquals (readJson $ writeJson a) (Right a)
    }
  ]

vectorGen :: Gen Vector
vectorGen = fromEntries <$> arrayOf do
  dimension <- elements $ NEA.cons' "a" [ "b", "c", "d", "e" ]
  value <- toNumber <$> chooseInt (-9) 9
  pure $ Tuple dimension value

-- ── The policy ──

policy_tests :: Array EffectTest
policy_tests =
  [ { name: "Policy: the untrained bot is equally likely to make any play"
    , test: quick_check 100 $ optionsGen <#> \options ->
        assertEquals
          (likelihoods blankModel $ _.features <$> options)
          (options $> one / toNumber (NEA.length options))
    }
  , { name: "Policy: likelihoods are finite, never negative, and sum to one"
    , test: quick_check 300 do
        model <- modelGen
        options <- optionsGen
        let chances = likelihoods model $ _.features <$> options
        pure $ (all isFinite chances && all (_ >= zero) chances && abs (sum chances - one) < 1.0e-9)
          <?> show chances
    }
  , { name: "Policy: a play that scores higher is never less likely"
    , test: quick_check 300 do
        model <- modelGen
        options <- optionsGen
        let
          scores = dot (weights model) <<< _.features <$> options
          chances = likelihoods model $ _.features <$> options
          ordered = NEA.zip scores chances
        pure $ and
          ( do
              Tuple scoreA chanceA <- NEA.toArray ordered
              Tuple scoreB chanceB <- NEA.toArray ordered
              pure $ scoreA <= scoreB || chanceA >= chanceB
          ) <?> show ordered
    }
  , { name: "Policy: a draw picks the play whose share of the unit interval holds it"
    , test: pure $ all_success
        [ assertEquals (drawnIndex 0.0 thirds) 0
        , assertEquals (drawnIndex 0.24 thirds) 0
        , assertEquals (drawnIndex 0.26 thirds) 1
        , assertEquals (drawnIndex 0.74 thirds) 1
        , assertEquals (drawnIndex 0.76 thirds) 2
        , assertEquals (drawnIndex 0.999999 thirds) 2
        ]
    }
  , { name: "Policy: every draw picks one of the plays on offer, later draws later plays"
    , test: quick_check 300 do
        chances <- chancesGen
        a <- drawGen
        b <- drawGen
        let
          low = drawnIndex (min a b) chances
          high = drawnIndex (max a b) chances
        pure $ (low >= 0 && low <= high && high < NEA.length chances)
          <?> show { chances, a, b }
    }
  , { name: "Policy: a decision is one of the plays on offer"
    , test: quick_check 300 do
        model <- modelGen
        options <- optionsGen
        draw <- drawGen
        let decision = decideWith model options draw
        pure $ any (_.option >>> eq decision.chosen) options <?> show decision.chosen
    }
  , { name: "Policy: a lone play teaches nothing"
    , test: quick_check 100 do
        model <- modelGen
        features <- vectorGen
        draw <- drawGen
        pure $ assertEquals
          (decideWith model (NEA.singleton { option: 0, features }) draw).experience
          mempty
    }
  , { name: "Policy: a decision among several plays counts once"
    , test: quick_check 100 do
        model <- modelGen
        options <- severalOptionsGen
        draw <- drawGen
        pure $ assertEquals (decisionCount (decideWith model options draw).experience) 1
    }
  ]
  where
    thirds = NEA.cons' 0.25 [ 0.5, 0.25 ]

type TestOption = { option :: Int, features :: Vector }

optionsGen :: Gen (NEA.NonEmptyArray TestOption)
optionsGen = do
  first <- vectorGen
  rest <- arrayOf vectorGen
  pure $ NEA.mapWithIndex (\option features -> { option, features }) $ NEA.cons' first rest

-- | Each play has a feature of its own, so no two score alike by accident.
severalOptionsGen :: Gen (NEA.NonEmptyArray TestOption)
severalOptionsGen = do
  count <- chooseInt 2 6
  shared <- vectorOf count vectorGen
  pure $ fromMaybe (NEA.singleton { option: 0, features: mempty })
    $ NEA.fromArray
    $ Array.mapWithIndex
        (\option features -> { option, features: features <> fromEntries [ Tuple ("own" <> show option) one ] })
        shared

-- | Plays as a game offers them: close enough that one game's learning is
-- | a small step.
slightlyDifferentOptionsGen :: Gen (NEA.NonEmptyArray TestOption)
slightlyDifferentOptionsGen =
  map (\option -> option { features = scale 0.01 option.features }) <$> severalOptionsGen

chancesGen :: Gen (NEA.NonEmptyArray Number)
chancesGen = do
  model <- modelGen
  likelihoods model <<< map _.features <$> optionsGen

drawGen :: Gen Number
drawGen = (\n -> toNumber n / 1000.0) <$> chooseInt 0 999

modelGen :: Gen Model
modelGen = foldl (flip learn) blankModel <$> arrayOf lessonGen

lessonGen :: Gen { verdict :: Verdict, experience :: Experience }
lessonGen = do
  verdict <- verdictGen
  options <- severalOptionsGen
  draw <- drawGen
  pure { verdict, experience: (decideWith blankModel options draw).experience }

verdictGen :: Gen Verdict
verdictGen = do
  outcome <- elements $ NEA.cons' Won [ Tied, Lost ]
  score <- chooseInt (-30) 120
  pure { outcome, score }

-- ── Learning ──

learning_tests :: Array EffectTest
learning_tests =
  [ { name: "Learning: every finished game counts as one game learned"
    , test: quick_check 100 $ arrayOf lessonGen <#> \lessons ->
        assertEquals
          (gamesLearned $ foldl (flip learn) blankModel lessons)
          (Array.length lessons)
    }
  , { name: "Learning: the first game only tells the model what to expect"
    , test: quick_check 100 do
        lesson <- lessonGen
        starting <- vectorGen
        pure $ all_success
          [ assertEquals (weights $ learn lesson blankModel) mempty
          , assertEquals (weights $ learn lesson $ startingFrom starting) (weights $ startingFrom starting)
          , assertEquals (weights $ learn lesson initialModel) (weights initialModel)
          ]
    }
  , { name: "Learning: a new bot starts from its practice games, with no games of its own"
    , test: pure $ all_success
        [ assertEquals (gamesLearned initialModel) 0
        , assertEquals (averageReward initialModel) 0.0
        , (weights initialModel /= mempty) <?> "the starting weights are blank"
        ]
    }
  , { name: "Learning: no one game moves any weight further than one"
    , test: quick_check 300 do
        model <- modelGen
        lesson <- lessonGen
        pure $ (largest (weights (learn lesson model) `minus` weights model) <= 1.0 + 1.0e-9)
          <?> show (weights (learn lesson model) `minus` weights model)
    }
  , { name: "Learning: a better game than usual makes its plays more likely, a worse one less"
    , test: quick_check 300 do
        options <- slightlyDifferentOptionsGen
        draw <- drawGen
        score <- chooseInt 0 20
        let chances = chances_after_learning (expecting score blankModel) options draw score
        pure $ (chances.won > chances.before && chances.before > chances.lost) <?> show chances
    }
  , { name: "Learning: however a model's games have gone, a better one never makes its plays less likely, a worse one never more"
    , test: quick_check 300 do
        model <- modelGen
        options <- slightlyDifferentOptionsGen
        draw <- drawGen
        verdict <- verdictGen
        let
          decision = decideWith model options draw
          before = chance_of decision.chosen options model
          after = chance_of decision.chosen options
            $ learn { verdict, experience: decision.experience } model
        pure $ (if reward verdict > averageReward model then after >= before else after <= before)
          <?> show { before, after, reward: reward verdict, usual: averageReward model }
    }
  , { name: "Learning: a game just like the usual one changes no weights"
    , test: quick_check 100 do
        lesson <- lessonGen
        let settled = learn lesson blankModel
        pure $ assertEquals (weights $ learn lesson settled) (weights settled)
    }
  , { name: "Learning: no weight ever leaves its limit or stops being a number"
    , test: quick_check 100 $ modelGen <#> \model ->
        all (\(Tuple _ weight) -> isFinite weight && abs weight <= 8.0) (toEntries $ weights model)
          <?> show model
    }
  , { name: "Learning: winning is worth more than tying, tying more than losing"
    , test: quick_check 100 $ chooseInt (-30) 120 <#> \score ->
        (reward { outcome: Won, score } > reward { outcome: Tied, score }
          && reward { outcome: Tied, score } > reward { outcome: Lost, score })
          <?> show score
    }
  , { name: "Learning: a higher score is worth more, and every reward is within -1 and 1"
    , test: quick_check 300 do
        verdict <- verdictGen
        more <- chooseInt 1 20
        let
          lower = reward verdict
          higher = reward verdict { score = verdict.score + more }
        pure $ (lower < higher && lower >= -one && higher <= one) <?> show { verdict, lower, higher }
    }
  , { name: "Learning: the verdict is the Learning Bot's own, whichever seat it holds"
    , test: pure $ all_success
        [ assertEquals (_.outcome <$> verdictFor 0 (finished $ Game.Victory 0)) (Just Won)
        , assertEquals (_.outcome <$> verdictFor 1 (finished $ Game.Victory 0)) (Just Lost)
        , assertEquals (_.outcome <$> verdictFor 1 (finished $ Game.Tie [ 0, 1 ])) (Just Tied)
        , assertEquals (_.outcome <$> verdictFor 2 (finished $ Game.Tie [ 0, 1 ])) (Just Lost)
        , assertEquals (_.score <$> verdictFor 1 (finished $ Game.Victory 0)) (Just 3)
        ]
    }
  , { name: "Learning: an unfinished game and an empty seat have no verdict"
    , test: pure $ all_success
        [ assertEquals (verdictFor 0 $ Game.new 3 Cards.cardMap false) Nothing
        , assertEquals (verdictFor 3 $ finished $ Game.Victory 0) Nothing
        ]
    }
  , { name: "Learning: a model survives being saved and read back"
    , test: quick_check 100 $ modelGen <#> \model ->
        assertEquals (readJson $ writeJson model) (Right model)
    }
  , { name: "Learning: a model saved under another schema, or damaged, is not read back"
    , test: pure $ all_success
        [ assertEquals (isLeft $ readModel $ withSchema 0) true
        , assertEquals (isLeft $ readModel $ encodeJson { weights: "none" }) true
        , assertEquals (isLeft (readJson "not json" :: Either String Model)) true
        ]
    }
  ]
  where
    expecting score = learn { verdict: { outcome: Tied, score }, experience: mempty }
    finished result = (Game.new 3 Cards.cardMap false) { result = Just result }
    readModel :: Json -> Either String Model
    readModel = readJson <<< writeJson
    withSchema schema = encodeJson
      { schema
      , weights: (mempty :: Vector)
      , averageReward: 0.0
      , rewardDeviation: 0.0
      , gamesLearned: 0
      }

-- | How likely the play a model decides on is before the game it is made
-- | in, and after learning from that game lost or won.
chances_after_learning
  :: Model
  -> NEA.NonEmptyArray TestOption
  -> Number
  -> Int
  -> { lost :: Number, before :: Number, won :: Number }
chances_after_learning model options draw score =
  { lost: chanceUnder $ after Lost
  , before: chanceUnder model
  , won: chanceUnder $ after Won
  }
  where
    decision = decideWith model options draw
    chanceUnder = chance_of decision.chosen options
    after outcome = learn { verdict: { outcome, score }, experience: decision.experience } model

chance_of :: Int -> NEA.NonEmptyArray TestOption -> Model -> Number
chance_of option options model = fromMaybe zero
  $ NEA.index (likelihoods model $ _.features <$> options) option

-- ── Features ──

feature_tests :: Array EffectTest
feature_tests =
  [ { name: "Features: buying a card is described the same whatever the card is called"
    , test: quick_check 200 do
        stackIndex <- chooseInt 0 (Array.length buying.supply - 1)
        let play = Purchase { playerIndex: 0, stackIndex }
        pure $ assertEquals
          (features (over (Game._stack stackIndex) (\stack -> stack { card = renamed stack.card }) buying) play)
          (features buying play)
    }
  , { name: "Features: playing a card is described the same whatever the card is called"
    , test: quick_check 200 do
        card <- elements actionCards
        let play = PlayCard { playerIndex: 0, cardIndex: 0 }
        pure $ assertEquals
          (features (holding [ renamed card, copper ]) play)
          (features (holding [ card, copper ]) play)
    }
  , { name: "Features: every card on offer gets features to be bought by"
    , test: pure $ all_success $ Array.mapWithIndex
        (\stackIndex stack -> (not $ Array.null $ dimensions $ features buying $ Purchase { playerIndex: 0, stackIndex })
          <?> stack.card.name)
        buying.supply
    }
  , { name: "Features: every way to act in a turn is told apart"
    , test: pure $ all_success
        [ told_apart "action phase" acting
            [ PlayCard { playerIndex: 0, cardIndex: 0 }
            , PlayCard { playerIndex: 0, cardIndex: 1 }
            , EndPhase { playerIndex: 0 }
            ]
        , told_apart "buy phase" buying
            [ Purchase { playerIndex: 0, stackIndex: 0 }
            , Purchase { playerIndex: 0, stackIndex: 1 }
            , Purchase { playerIndex: 0, stackIndex: 4 }
            , Purchase { playerIndex: 0, stackIndex: 8 }
            , EndPhase { playerIndex: 0 }
            ]
        , told_apart "reaction" attacked
            [ React { playerIndex: 1, reaction: Just BlockAttack }
            , DoneReacting { playerIndex: 1 }
            ]
        ]
    }
  , { name: "Features: every way to resolve a card's choice is told apart"
    , test: all_success <$> traverse resolutions_told_apart
        [ Tuple "choose one" Cards.stewardChoice
        , Tuple "choose two" Cards.pawnChoice
        , Tuple "you may" accept_or_decline
        , Tuple "trash up to four" Cards.chapelChoice
        , Tuple "discard down to three" Cards.discardDownTo3
        , Tuple "put a card on the deck" put_on_deck
        , Tuple "gain a card" gain_silver_or_estate
        , Tuple "discard any number" $ special_choice Cards.cellar
        , Tuple "trash to gain" $ special_choice Cards.remodel
        ]
    }
  , { name: "Features: cards a choice moves are described by where they go"
    , test: all_success <$> traverse moves_cards
        [ { label: "trash up to four", choice: Cards.chapelChoice, movement: "move.trashes." }
        , { label: "discard down to three", choice: Cards.discardDownTo3, movement: "move.discards." }
        , { label: "put a card on the deck", choice: put_on_deck, movement: "move.returns." }
        , { label: "discard any number", choice: special_choice Cards.cellar, movement: "move.discards." }
        , { label: "trash to gain", choice: special_choice Cards.remodel, movement: "move.trashes." }
        ]
    }
  , { name: "Features: a play by a seat nobody holds has no features"
    , test: pure $ assertEquals (features buying $ EndPhase { playerIndex: 9 }) mempty
    }
  ]
  where
    renamed = _ { name = "A card nobody has heard of" }

told_apart :: String -> Game -> Array Play -> Result
told_apart label game plays =
  (Array.length (Array.nubEq described) == Array.length plays && Array.length plays > 1)
    <?> label <> ": " <> show described
  where
    described = features game <$> plays

resolutions_told_apart :: Tuple String Choice -> Effect Result
resolutions_told_apart (Tuple label choice) =
  quietly (AI.choiceResolutions Learning 0 choosing choice) <#> \resolutions ->
    told_apart label choosing $ (\resolved -> ResolveChoice { playerIndex: 0, choice: resolved }) <$> resolutions

-- | Every resolution that selects cards names the movement, and nothing else.
moves_cards :: { label :: String, choice :: Choice, movement :: String } -> Effect Result
moves_cards { label, choice, movement } =
  quietly (AI.choiceResolutions Learning 0 choosing choice) <#> \resolutions ->
    let
      named = resolutions >>= \resolved ->
        dimensions $ features choosing $ ResolveChoice { playerIndex: 0, choice: resolved }
    in
      (not (Array.null named) && all (String.stripPrefix (String.Pattern movement) >>> isJust) named)
        <?> label <> ": " <> show (Array.nub named)

special_choice :: Card.CardSpec -> Choice
special_choice spec = maybe Cards.emptyChoice (\{ command: Card.Choose choice } -> choice) (Card._card spec).special

accept_or_decline :: Choice
accept_or_decline = Option { choice: Cards.gain4Cash, resolution: Nothing, attack: false }

put_on_deck :: Choice
put_on_deck = MoveFromTo
  { n: Exactly 1
  , filter: Filter.Any
  , source: Pile.Hand
  , destination: Pile.Deck
  , resolution: Nothing
  , attack: false
  }

gain_silver_or_estate :: Choice
gain_silver_or_estate = GainCard
  { filter: Filter.CostUpTo 3 `Filter.And` Filter.CostUpTo 3
  , destination: Pile.Discard
  , resolution: Nothing
  , attack: false
  }

copper :: Card
copper = Card._card Cards.copper

estate :: Card
estate = Card._card Cards.estate

village :: Card
village = Card._card Cards.village

smithy :: Card
smithy = Card._card Cards.smithy

moat :: Card
moat = Card._card Cards.moat

actionCards :: NEA.NonEmptyArray Card
actionCards = fromMaybe (NEA.singleton village) $ NEA.fromArray $ Array.filter Card.isAction Cards.cardMap

table :: Game
table = Game.new 2 Cards.cardMap false

-- | Seat 0 holds these cards on its turn.
holding :: Array Card -> Game
holding hand = over (Game._player 0) _ { hand = hand } table

acting :: Game
acting = holding [ village, smithy, copper, estate ]

buying :: Game
buying = (holding [ copper, copper, copper, copper, copper ]) { phase = BuyPhase }

-- | Seat 0 can afford little.
poor :: Game
poor = (holding [ copper ]) { phase = BuyPhase }

choosing :: Game
choosing = holding [ copper, copper, estate, village, smithy ]

-- | Seat 1 is attacked while holding a card that blocks attacks.
attacked :: Game
attacked = over (Game._player 1)
  (Player.gainChoice Cards.gainCurse <<< _ { hand = [ moat, copper, copper, estate, estate ] })
  table

-- ── Candidates ──

candidate_tests :: Array EffectTest
candidate_tests =
  [ { name: "Candidates: the Learning Bot may play each different action card, or none"
    , test: quietly (AI.candidatePlays learner $ holding [ village, village, smithy, copper ]) <#> \plays ->
        assertEquals plays
          [ PlayCard { playerIndex: 0, cardIndex: 0 }
          , PlayCard { playerIndex: 0, cardIndex: 2 }
          , EndPhase { playerIndex: 0 }
          ]
    }
  , { name: "Candidates: the Learning Bot may buy from any stack that has cards, or nothing"
    , test: quietly (AI.candidatePlays learner buying) <#> \plays ->
        assertEquals (Array.length plays) (Array.length buying.supply + 1)
    }
  , { name: "Candidates: the Learning Bot may react to an attack, or not"
    , test: quietly (AI.candidatePlays learner { playerIndex = 1 } attacked) <#> \plays ->
        assertEquals plays
          [ React { playerIndex: 1, reaction: Just BlockAttack }
          , DoneReacting { playerIndex: 1 }
          ]
    }
  , { name: "Candidates: the untrained Learning Bot makes every play on offer sooner or later"
    , test: all_success <$> traverse makes_every_play [ acting, poor, attacked ]
    }
  , { name: "Candidates: few cards offer every selection that names different cards"
    , test: selections (UpTo 4) [ copper, copper, estate ] <#> \offered ->
        assertEquals (Array.sort $ named [ copper, copper, estate ] <$> offered)
          [ [], [ "Copper" ], [ "Copper", "Copper" ], [ "Copper", "Copper", "Estate" ], [ "Copper", "Estate" ], [ "Estate" ] ]
    }
  , { name: "Property: selections are allowed, differ in the cards they name, and number at most 32"
    , test: all_success <$> replicateA 200 do
        hand <- quietly handGen
        constraint <- quietly constraintGen
        offered <- selections constraint hand
        pure $ all_success
          [ (Array.length offered <= 32 && not (Array.null offered)) <?> show (Array.length offered) <> " selections"
          , all (\selection -> selection == Array.nub (Array.sort selection)) offered <?> "an index repeats"
          , all (all \index -> index >= 0 && index < Array.length hand) offered <?> "an index is outside the hand"
          , all (Array.length >>> allowed constraint (Array.length hand)) offered
              <?> show constraint <> " of " <> show (Array.length hand) <> ": " <> show (Array.length <$> offered)
          , (Array.length (Array.nub $ named hand <$> offered) == Array.length offered) <?> "two selections name the same cards"
          , (not (allowed constraint (Array.length hand) 0) || Array.elem [] offered) <?> "selecting nothing is missing"
          ]
    }
  ]
  where
    learner = { playerIndex: 0, strategy: Learning }
    selections constraint hand = quietly $ AI.cardSelections Learning constraint Filter.Any hand
    named hand = Array.sort <<< Array.mapMaybe (map _.name <<< Array.index hand)
    allowed constraint handSize size = case constraint of
      UpTo n -> size <= n
      Exactly n -> size == min n handSize
      DownTo n -> size == max 0 (handSize - n)
      Unlimited -> true

makes_every_play :: Game -> Effect Result
makes_every_play game = quietly do
  offered <- AI.candidatePlays bot game >>= Array.filterA (AI.isProgressingPlay game)
  made <- replicateA 200 $ map _.chosen <$> AI.generateBotDecision defaultTuning blankModel bot game
  pure $ (Array.length offered > 1 && all (\play -> Array.elem (Right play) made) offered)
    <?> "of " <> show (Array.length offered) <> " plays, made " <> show (Array.length $ Array.nubEq made)
  where
    bot = { playerIndex: AI.actingPlayerIndex game, strategy: Learning }

handGen :: Quiet (Array Card)
handGen = do
  size <- randomIntBetween 0 14
  Array.catMaybes <$> replicateA size (randomElement [ copper, estate, village, smithy, moat ])

constraintGen :: Quiet Constraint
constraintGen = do
  n <- randomIntBetween 0 6
  fromMaybe Unlimited <$> randomElement [ UpTo n, Exactly n, DownTo n, Unlimited ]

-- ── Episodes ──

episode_tests :: Array EffectTest
episode_tests =
  [ { name: "Episode: a finished game the page never saw in progress says nothing"
    , test: quick_check 100 do
        moment <- momentGen
        pure $ assertEquals
          (observe moment { over = true } NothingSeen)
          { episode: NothingSeen, conclusion: Nothing }
    }
  , { name: "Episode: a new game is followed from its first state, whatever came before"
    , test: quick_check 200 do
        episode <- episodeGen
        seat <- chooseInt 0 3
        pure $ assertEquals
          (observe { step: 0, seat: Just seat, over: false } episode)
          { episode: Followed
              { step: 0, seat, settled: { before: 0, plays: 0, experience: mempty }, decisions: [] }
          , conclusion: Nothing
          }
    }
  , { name: "Episode: a game with no Learning Bot is neither followed nor concluded"
    , test: quick_check 200 do
        episode <- episodeGen
        moment <- momentGen
        pure $ assertEquals
          (observe moment { seat = Nothing } episode)
          { episode: NothingSeen, conclusion: Nothing }
    }
  , { name: "Episode: a game followed one play at a time is learned once, whole, the moment it ends"
    , test: quick_check 200 do
        seat <- chooseInt 0 3
        first <- experienceGen
        steps <- chooseInt 0 30
        rest <- vectorOf steps experienceGen
        let
          experiences = Array.cons first rest
          ended = playedThrough seat experiences
        pure $ all_success
          [ assertEquals ended
              { episode: NothingSeen
              , conclusion: Just $ Learned { seat, experience: foldl (<>) mempty experiences }
              }
          , assertEquals
              (observe { step: Array.length experiences, seat: Just seat, over: true } ended.episode)
              { episode: NothingSeen, conclusion: Nothing }
          ]
    }
  , { name: "Property: however long a game runs, its episode holds no more decisions than Undo can take back"
    , test: quick_check 100 do
        seat <- chooseInt 0 3
        steps <- chooseInt 1 60
        experiences <- vectorOf steps experienceGen
        let
          held = Array.mapMaybe (_.episode >>> following)
            $ Array.scanl (\{ episode } -> played seat episode) (begunAt seat)
            $ Array.mapWithIndex Tuple experiences
        pure $ all_success $ held <#> \followed ->
          (Array.length followed.decisions <= historySlots && followed.settled.before >= followed.step - historySlots)
            <?> show followed
    }
  , { name: "Episode: other seats' plays move the game on without teaching anything"
    , test: quick_check 200 $ followedGen <#> \followed ->
        case observe { step: followed.step + 1, seat: Just followed.seat, over: false } $ Followed followed of
          { episode: Followed moved, conclusion: Nothing } -> all_success
            [ assertEquals moved.step (followed.step + 1)
            , assertEquals moved.seat followed.seat
            , assertEquals (lessonOf moved) (lessonOf followed)
            ]
          moved -> Failed $ "Not followed: " <> show moved
    }
  , { name: "Episode: showing the same state again changes nothing"
    , test: quick_check 200 $ followedGen <#> \followed ->
        assertEquals
          (observe { step: followed.step, seat: Just followed.seat, over: false } $ Followed followed)
          { episode: Followed followed, conclusion: Nothing }
    }
  , { name: "Episode: undoing drops the decisions made since the state returned to, and no others"
    , test: quick_check 300 do
        followed <- followedGen
        step <- chooseInt followed.settled.before followed.step
        pure $ assertEquals
          (observe { step, seat: Just followed.seat, over: false } $ Followed followed)
          { episode: Followed followed
              { step = step, decisions = Array.filter (_.step >>> (_ < step)) followed.decisions }
          , conclusion: Nothing
          }
    }
  , { name: "Episode: a long game undone as far as Undo reaches is learned from the plays that stood"
    , test: quick_check 200 do
        seat <- chooseInt 0 3
        steps <- chooseInt 1 40
        experiences <- vectorOf steps experienceGen
        back <- chooseInt 1 (min steps (historySlots - 1))
        replayed <- experienceGen
        let
          step = steps - back
          reached = Array.foldl (\{ episode } -> played seat episode) (begunAt seat)
            $ Array.mapWithIndex Tuple experiences
          undone = observe { step, seat: Just seat, over: false } reached.episode
          ended = observe { step: step + 1, seat: Just seat, over: true }
            $ record { step, seat } replayed undone.episode
        pure $ assertEquals ended.conclusion
          (Just $ Learned { seat, experience: foldl (<>) mempty $ Array.snoc (Array.take step experiences) replayed })
    }
  , { name: "Episode: undoing further back than Undo reaches ends the following, and the game then says why"
    , test: quick_check 200 do
        followed <- followedGen <#> \followed -> followed
          { step = followed.step + 2, settled = followed.settled { before = followed.settled.before + 2 } }
        step <- chooseInt 1 (followed.settled.before - 1)
        over <- elements $ NEA.cons' true [ false ]
        pure $ assertEquals
          (observe { step, seat: Just followed.seat, over } $ Followed followed)
          (stopped over RewoundPastUndo)
    }
  , { name: "Episode: a game replayed after an undo is learned from the plays that stood"
    , test: quick_check 200 do
        seat <- chooseInt 0 3
        kept <- experienceGen
        undone <- experienceGen
        replayed <- experienceGen
        let
          at step over = observe { step, seat: Just seat, over }
          afterUndo = (at 1 false $ record { step: 1, seat } undone $ (at 1 false $ record { step: 0, seat } kept $ (at 0 false NothingSeen).episode).episode).episode
        pure $ assertEquals
          (at 2 true $ record { step: 1, seat } replayed afterUndo).conclusion
          (Just $ Learned { seat, experience: kept <> replayed })
    }
  , { name: "Episode: skipped plays or a change of seat end the following, and the game then says which"
    , test: quick_check 300 do
        followed <- followedGen
        skipped <- chooseInt 2 9
        otherSeat <- chooseInt 0 3 <#> \seat -> if seat == followed.seat then (seat + 1) `mod` 4 else seat
        over <- elements $ NEA.cons' true [ false ]
        let
          skippedAhead = observe { step: followed.step + skipped, seat: Just followed.seat, over } $ Followed followed
          movedSeat = observe { step: followed.step + 1, seat: Just otherSeat, over } $ Followed followed
        pure $ all_success
          [ assertEquals skippedAhead $ stopped over SkippedPlays
          , assertEquals movedSeat $ stopped over ChangedSeats
          ]
    }
  , { name: "Episode: a page that joins a game late doesn't follow it, and says so when it ends"
    , test: quick_check 200 do
        step <- chooseInt 1 12
        seat <- chooseInt 0 3
        pure $ all_success
          [ assertEquals
              (observe { step, seat: Just seat, over: false } NothingSeen)
              (stopped false JoinedLate)
          , assertEquals
              (observe { step: step + 1, seat: Just seat, over: true } $ Unfollowed JoinedLate)
              (stopped true JoinedLate)
          ]
    }
  , { name: "Episode: once the following ends, only a new game starts it again, and the first reason stands"
    , test: quick_check 200 do
        gap <- gapGen
        moments <- arrayOf $ momentGen <#> \moment -> moment { step = moment.step + 1, over = false }
        experience <- experienceGen
        pure $ assertEquals
          ( record { step: 1, seat: 0 } experience
              $ foldl (\episode moment -> (observe moment episode).episode) (Unfollowed gap)
              $ moments <#> \moment -> moment { seat = Just 0 }
          )
          (Unfollowed gap)
    }
  , { name: "Episode: a play recorded for another state or seat ends the following"
    , test: quick_check 300 do
        followed <- followedGen
        step <- chooseInt 0 12
        seat <- chooseInt 0 3
        experience <- experienceGen
        let episode = record { step, seat } experience $ Followed followed
        pure $
          if step == followed.step && seat == followed.seat
          then assertEquals episode
            $ Followed followed { decisions = Array.snoc followed.decisions { step, experience } }
          else assertEquals episode $ Unfollowed SkippedPlays
    }
  , { name: "Episode: a followed game the Learning Bot decided nothing in isn't learned"
    , test: quick_check 100 $ followedGen <#> \followed ->
        assertEquals
          (observe { step: followed.step, seat: Just followed.seat, over: true }
            $ Followed followed { settled { plays = 0, experience = mempty }, decisions = [] })
          (stopped true NothingDecided)
    }
  , { name: "Episode: resetting the bot's learning ends the following of a game it has decided in"
    , test: quick_check 200 do
        followed <- followedGen
        gap <- gapGen
        pure $ all_success
          [ assertEquals (forget $ Followed followed)
              $ if Array.null followed.decisions && followed.settled.plays == 0
                then Followed followed
                else Unfollowed ForgotMidGame
          , assertEquals (forget $ Unfollowed gap) (Unfollowed gap)
          , assertEquals (forget NothingSeen) NothingSeen
          ]
    }
  , { name: "Episode: every way a game ends for the bot is told in its own words"
    , test: pure $ all_success
        [ assertEquals (Array.length $ Array.nub told) (Array.length reports)
        , all (String.contains (String.Pattern "didn't learn")) (Array.drop 1 told) <?> show told
        , assertEquals (Array.head told) (Just "The Learning Bot learned from this game.")
        ]
    }
  , { name: "Property: an episode reads back from JSON as it was written"
    , test: quick_check 300 $ episodeGen <#> \episode ->
        assertEquals (readJson (writeJson episode)) (Right episode)
    }
  , { name: "Episode: JSON no version of Domination writes isn't read as an episode"
    , test: pure $ all_success $
        [ "{}", "{\"seen\":true}", "{\"unfollowed\":\"Bored\"}", "[]", "null" ] <#> \json ->
          isLeft (readJson json :: Either String Episode) <?> json
    }
  ]
  where
    stopped over gap =
      if over
      then { episode: NothingSeen, conclusion: Just $ NotLearned gap }
      else { episode: Unfollowed gap, conclusion: Nothing }
    reports = [ Counted ] <> (NotCounted <$> gaps)
    told = describe <$> reports
    begunAt seat = observe { step: 0, seat: Just seat, over: false } NothingSeen
    played seat episode (Tuple step experience) = observe
      { step: step + 1, seat: Just seat, over: false }
      (record { step, seat } experience episode)
    playedThrough seat experiences =
      let
        reached = Array.foldl (\{ episode } -> played seat episode) (begunAt seat)
          $ Array.mapWithIndex Tuple experiences
      in
        observe { step: Array.length experiences, seat: Just seat, over: true } reached.episode
    following = case _ of
      Followed followed -> Just followed
      _ -> Nothing
    lessonOf followed =
      (observe { step: followed.step, seat: Just followed.seat, over: true } $ Followed followed).conclusion

gaps :: Array Gap
gaps = [ JoinedLate, SkippedPlays, ChangedSeats, ForgotMidGame, NothingDecided, RewoundPastUndo ]

gapGen :: Gen Gap
gapGen = elements $ NEA.cons' JoinedLate gaps

momentGen :: Gen Moment
momentGen = do
  step <- chooseInt 0 12
  seat <- chooseInt 0 3
  over <- elements $ NEA.cons' true [ false ]
  pure { step, seat: Just seat, over }

experienceGen :: Gen Experience
experienceGen = do
  options <- severalOptionsGen
  draw <- drawGen
  pure (decideWith blankModel options draw).experience

-- | A game followed to `step`, the bot having decided at some earlier
-- | steps, those before Undo's reach settled.
followedGen :: Gen Following
followedGen = do
  step <- chooseInt 0 30
  seat <- chooseInt 0 3
  before <- chooseInt (max 0 (step - historySlots)) step
  decided <- traverse (\decisionStep -> { step: decisionStep, experience: _ } <$> experienceGen)
    $ Array.filter (\decisionStep -> decisionStep `mod` 2 == seat `mod` 2 && decisionStep < step) $ Array.range 0 step
  let { yes, no } = Array.partition (_.step >>> (_ < before)) decided
  pure
    { step
    , seat
    , settled: { before, plays: Array.length yes, experience: foldl (<>) mempty $ _.experience <$> yes }
    , decisions: no
    }

episodeGen :: Gen Episode
episodeGen = do
  followed <- followedGen
  gap <- gapGen
  elements $ NEA.cons' NothingSeen [ Followed followed, Unfollowed gap ]

-- ── Checkpoints ──

checkpoint_tests :: Array EffectTest
checkpoint_tests =
  [ { name: "Checkpoint: a page following no game has its room keep nothing"
    , test: quick_check 100 $ shownGen <#> \shown ->
        assertEquals (checkpoint shown NothingSeen) Idle
    }
  , { name: "Property: a page reloaded at the state it saved at takes the game up where it was left"
    , test: quick_check 300 do
        shown <- shownGen
        episode <- episodeGen
        pure $ assertEquals
          (resume shown <$> readJson (writeJson $ checkpoint shown episode))
          (Right episode)
    }
  , { name: "Property: a checkpoint is taken up at no other step, game state, or count of games learned"
    , test: quick_check 300 do
        shown <- shownGen
        episode <- episodeGen
        elsewhere <- elements $ NEA.cons'
          (shown { step = shown.step + 1 })
          [ shown { gamesLearned = shown.gamesLearned + 1 }
          , shown { game = if shown.game == table then acting else table }
          ]
        pure $ all_success
          [ assertEquals (resume elsewhere $ checkpoint shown episode) NothingSeen
          , assertEquals (resume shown Idle) NothingSeen
          ]
    }
  , { name: "Checkpoint: a game state is told apart from others, and known again after a round trip through JSON"
    , test: pure $ all_success
        [ assertEquals (Array.length $ Array.nubEq $ fingerprint <$> games) (Array.length games)
        , assertEquals (map fingerprint <$> traverse (readJson <<< writeJson) games) (Right $ fingerprint <$> games)
        ]
    }
  , { name: "Checkpoint: one saved under another model schema isn't read"
    , test: quick_check 100 $ shownGen <#> \shown ->
        let
          saved = writeJson $ checkpoint shown $ begun 0
          other = String.replace (String.Pattern $ "\"schema\":" <> show Learning.schema) (String.Replacement "\"schema\":0") saved
        in
          all_success
            [ isLeft (readJson other :: Either String Checkpoint) <?> other
            , (other /= saved) <?> saved
            ]
    }
  , { name: "Storage: the Learning Bot's game is kept in the room it is played in"
    , test: pure $ all_success
        [ assertEquals (printKey $ InRoom GlobalRoom LearnerCheckpoint) "learning_checkpoint"
        , assertEquals (parseKey "learning_checkpoint") (Just $ InRoom GlobalRoom LearnerCheckpoint)
        ]
    }
  ]
  where
    games = [ table, acting, buying, poor, choosing, attacked ]
    shownGen = do
      step <- chooseInt 0 60
      game <- elements $ NEA.cons' table [ acting, buying, poor, choosing, attacked ]
      gamesLearned <- chooseInt 0 1000
      pure { step, game, gamesLearned }

-- ── Roster ──

roster_tests :: Array EffectTest
roster_tests =
  [ { name: "Roster: the Learning Bot is one of the bots on offer"
    , test: pure $ all_success
        [ assertEquals allStrategies [ BigMoney, Random, Learning ]
        , assertEquals (botName Learning) "Learning Bot"
        ]
    }
  , { name: "Roster: a second Learning Bot is turned away, leaving the table as it was"
    , test: pure $ assertEquals
        (seats $ AppState.addBot Learning $ AppState.addBot Learning newConfig)
        (seats $ AppState.addBot Learning newConfig)
    }
  , { name: "Property: no table ever seats more than one Learning Bot"
    , test: quick_check 300 do
        strategies <- arrayOf $ elements $ NEA.cons' BigMoney [ Random, Learning ]
        removals <- arrayOf $ chooseInt 0 5
        let
          roster = foldl (flip AppState.removeBot)
            (foldl (flip AppState.addBot) newConfig strategies)
            removals
          rejoined = AppState.addBot Learning roster
        pure $ all_success
          [ (learners roster <= 1) <?> show roster.botStrategies
          , assertEquals (learners rejoined) 1
          , assertEquals (AI.learnerSeat (bots rejoined) # isNothing) false
          ]
    }
  , { name: "Roster: the Learning Bot's seat is the one its strategy holds"
    , test: pure $ all_success
        [ assertEquals (AI.learnerSeat $ AI.assignBotIndices 0 [ BigMoney, Learning ]) (Just 2)
        , assertEquals (AI.learnerSeat $ AI.assignBotIndices 1 [ Learning, Random ]) (Just 0)
        , assertEquals (AI.learnerSeat $ AI.assignBotIndices 0 [ BigMoney, Random ]) Nothing
        ]
    }
  ]
  where
    seats roster = { players: roster.nextPlayerCount, bots: roster.botStrategies }
    learners roster = Array.length $ Array.filter (eq Learning) roster.botStrategies
    bots roster = AI.assignBotIndices roster.nextPlayerIndex roster.botStrategies

-- ── Storage ──

storage_tests :: Array EffectTest
storage_tests =
  [ { name: "Storage: the model has a device key of its own, outside every room"
    , test: pure $ all_success
        [ assertEquals (printKey $ OnDevice LearningModel) "learning_model"
        , assertEquals (parseKey "learning_model") (Just $ OnDevice LearningModel)
        , assertEquals (Array.elem LearningModel allDeviceKeys) true
        ]
    }
  , { name: "Storage: a saved untrained model reads back as the untrained model"
    , test: pure $ assertEquals
        (decodeJson (encodeJson blankModel) # either_to_maybe)
        (Just blankModel)
    }
  ]
  where
    either_to_maybe = case _ of
      Right model -> Just model
      Left _ -> Nothing

-- ── Whole games ──

simulation_tests :: Array EffectTest
simulation_tests =
  [ { name: "Game: the untrained Learning Bot finishes a game against Big Money with only legal plays"
    , test: finishes [ Learning, BigMoney ]
    }
  , { name: "Game: the untrained Learning Bot finishes a game against Random from the second seat"
    , test: finishes [ Random, Learning ]
    }
  , { name: "Game: the untrained Learning Bot finishes a four player game"
    , test: finishes [ BigMoney, Random, Learning, Random ]
    }
  , { name: "Game: the Learning Bot plays actions, buys cards and resolves choices, deciding as it goes"
    , test: play_game blankModel [ Learning, Random ] step_limit <#> case _ of
        Left err -> Failed err
        Right { learnerPlays, experience } -> all_success
          [ any is_played_card learnerPlays <?> "it never played an action card"
          , any is_purchase learnerPlays <?> "it never bought a card"
          , any is_resolution learnerPlays <?> "it never resolved a choice"
          , (decisionCount experience > 0) <?> "it never decided anything"
          ]
    }
  , { name: "Game: the Learning Bot learns once from each game, and what it learns changes how it plays"
    , test: train [ Learning, BigMoney ] 6 blankModel <#> case _ of
        Left err -> Failed err
        Right { model, verdicts } -> all_success
          [ assertEquals (gamesLearned model) 6
          , assertEquals (Array.length verdicts) 6
          , (weights model /= mempty) <?> "six games changed no weight"
          , (likelihoods model buy_options /= likelihoods blankModel buy_options)
              <?> "the trained bot buys just as the untrained one does"
          , assertEquals (readJson $ writeJson model) (Right model)
          ]
    }
  ]
  where
    finishes strategies = play_game blankModel strategies step_limit <#> case _ of
      Left err -> Failed err
      Right { game } -> (game.result /= Nothing) <?> "the game has no result"
    buy_options = fromMaybe (NEA.singleton mempty) $ NEA.fromArray
      $ Array.mapWithIndex (\stackIndex _ -> features buying $ Purchase { playerIndex: 0, stackIndex }) buying.supply
    is_played_card = case _ of
      PlayCard _ -> true
      _ -> false
    is_purchase = case _ of
      Purchase _ -> true
      _ -> false
    is_resolution = case _ of
      ResolveChoice _ -> true
      _ -> false

step_limit :: Int
step_limit = 100000

-- | A finished game, and what the Learning Bot did in it.
type Played =
  { game :: Game
  , experience :: Experience
  , learnerPlays :: List Play
  }

-- | Plays a whole game between bots, one per seat, every play checked as
-- | the browser checks it: accepted by the rules and changing the game,
-- | with no card appearing or vanishing.
play_game :: Model -> Array Strategy -> Int -> Effect (Either String Played)
play_game model strategies maxSteps = quietly do
  started <- Engine.makeAutoPlay newGame $ Game.new playerCount Cards.cardMap false
  case started of
    Left err -> pure $ Left $ "setup failed: " <> err
    Right game -> play_steps model (seated strategies) (card_count game) maxSteps
      { game, experience: mempty, learnerPlays: Nil }
  where
    playerCount = Array.length strategies
    newGame = NewGame { playerCount, supply: Cards.cardMap, longGame: false }

seated :: Array Strategy -> Array Bot
seated = Array.mapWithIndex \playerIndex strategy -> { playerIndex, strategy }

card_count :: Game -> Int
card_count game =
  sum (Array.length <<< Player.allCards <$> game.players)
    + sum (_.count <$> game.supply)
    + Array.length game.trash

play_steps :: Model -> Array Bot -> Int -> Int -> Played -> Quiet (Either String Played)
play_steps model bots cards maxSteps = tailRecM play_step <<< { remaining: maxSteps, played: _ }
  where
    stop = pure <<< Done
    play_step { remaining, played: played@{ game } } =
      case game.result, AI.findBotToAct bots game of
        Just _, _ -> stop $ Right played
        Nothing, Nothing -> stop $ Left "no bot found for the acting player"
        Nothing, Just _ | remaining <= 0 -> stop $ Left "the game did not finish within the step limit"
        Nothing, Just bot -> AI.generateBotDecision defaultTuning model bot game >>= case _ of
          Left err -> stop $ Left err
          Right decision -> Engine.makeAutoPlay decision.chosen game >>= case _ of
            Left err -> stop $ Left $ "the rules refused " <> show decision.chosen <> ": " <> err
            Right game'
              | game' == game -> stop $ Left $ "no progress from " <> show decision.chosen
              | card_count game' /= cards -> stop $ Left $ "cards appeared or vanished after " <> show decision.chosen
              | otherwise -> pure $ Loop
                  { remaining: remaining - 1
                  , played:
                      { game: game'
                      , experience: played.experience <> decision.experience
                      , learnerPlays:
                          if bot.strategy == Learning
                          then decision.chosen : played.learnerPlays
                          else played.learnerPlays
                      }
                  }

-- | Plays `games` games in a row, the model learning from each as the
-- | browser has it learn: one step per finished game.
train
  :: Array Strategy
  -> Int
  -> Model
  -> Effect (Either String { model :: Model, verdicts :: Array Verdict })
train strategies games model = foldM trained (Right { model, verdicts: [] }) (1 .. games)
  where
    trained progress _ = case progress of
      Left err -> pure $ Left err
      Right { model: current, verdicts } ->
        play_game current strategies step_limit <#> case _ of
          Left err -> Left err
          Right { game, experience } -> maybe (Left "the Learning Bot has no verdict") Right do
            seat <- AI.learnerSeat $ seated strategies
            verdict <- verdictFor seat game
            Just
              { model: learn { verdict, experience } current
              , verdicts: Array.snoc verdicts verdict
              }

-- | Bot games without the play-by-play in the console, however long.
newtype Quiet a = Quiet (Effect a)

derive newtype instance functorQuiet :: Functor Quiet
derive newtype instance applyQuiet :: Apply Quiet
derive newtype instance applicativeQuiet :: Applicative Quiet
derive newtype instance bindQuiet :: Bind Quiet
derive newtype instance monadQuiet :: Monad Quiet
derive newtype instance monadRecQuiet :: MonadRec Quiet

instance logQuiet :: Log Quiet where
  log = const $ pure unit
  error = const $ pure unit

instance randomQuiet :: Random Quiet where
  shuffle = randomly <<< shuffle
  randomElement = randomly <<< randomElement
  randomIntBetween a = randomly <<< randomIntBetween a
  randomBoolean = randomly randomBoolean

randomly :: RandomM ~> Quiet
randomly = Quiet <<< runRandomM

quietly :: Quiet ~> Effect
quietly (Quiet m) = m
