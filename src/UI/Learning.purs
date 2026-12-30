-- | Settings → Learning: what the Learning Bot's last game changed, the
-- | lessons it has kept, every weight of its model, the numbers that
-- | govern it, copying and importing, and the tab's own settings.
module Domination.UI.Learning
  ( WeightRow
  , moral
  , render
  , weightRows
  ) where

import Prelude

import AppAction (AppAction(..))
import AppState (Learning, ModelSort(..), Refusal, TransferOutcome(..))
import Control.Alt ((<|>))
import Data.Array (filter, length, null, nub, sortWith)
import Data.Foldable (foldMap, maximum)
import Data.Int (toNumber)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isNothing, maybe)
import Data.Number (abs)
import Data.Number.Format (toString)
import Data.String (Pattern(..), contains, joinWith, toLower, trim)
import Data.String (null) as String
import Domination.Data.AI.Learning (Model, Outcome(..), averageReward, gamesLearned, initialModel, rewardDeviation, smallestDeviation, weights)
import Domination.Data.AI.Learning.Episode (Report(..), describe)
import Domination.Data.AI.Learning.Glossary (label)
import Domination.Data.AI.Learning.Journal (Change, Entry(..), Journal, changeSize, entries, latest, lessonNumbered, rewards, serialOf, split, winBlocks)
import Domination.Data.AI.Learning.Preferences (DecimalPlaces, Preferences, decimalPlaces, defaults, fixed, gamesPerPoint, settings, smallestListed)
import Domination.Data.AI.Learning.Tuning (Tuning, defaultTuning, learningRate, parameters, weightLimit)
import Domination.Data.AI.Learning.Tuning (shown) as Tuning
import Domination.Data.AI.Learning.Vector (component, dimensions)
import Halogen.HTML (HTML)
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP

classed :: forall r i. String -> HH.IProp (class :: String | r) i
classed = HP.class_ <<< HH.ClassName

attribute :: forall r i. String -> String -> HH.IProp r i
attribute = HP.attr <<< HH.AttrName

render :: forall w. Learning -> HTML w AppAction
render learning = HH.div
  [ classed "learning-tab" ]
  $ foldMap (pure <<< renderNotKept) learning.notKept
  <> foldMap renderUncounted learning.lastGame
  <> maybe [ renderNoLesson ] (pure <<< renderLesson learning) shown
  <> [ renderJournal learning (serialOf <$> shown)
     , renderModel learning
     , renderTuning learning
     , renderTransfer learning
     , renderSettings learning
     ]
  where
    shown = (learning.opened >>= flip lessonNumbered learning.journal) <|> latest learning.journal

renderNotKept :: forall w i. String -> HTML w i
renderNotKept reason = HH.p
  [ classed "learning-note", attribute "role" "status" ]
  [ HH.text $ "Lesson history, tuning and this tab's settings last only until this page closes: this browser's game database can't be used (" <> reason <> ")." ]

renderUncounted :: forall w i. Report -> Array (HTML w i)
renderUncounted = case _ of
  Counted -> []
  uncounted -> [ HH.p [ classed "learning-note" ] [ HH.text $ "Last game: " <> describe uncounted ] ]

renderNoLesson :: forall w i. HTML w i
renderNoLesson = HH.section
  [ classed "learning-lesson" ]
  [ HH.h3_ [ HH.text "Last lesson" ]
  , HH.p_ [ HH.text "No lesson yet. The Learning Bot learns the moment a game it played ends." ]
  ]

signed :: DecimalPlaces -> Number -> String
signed places number = (if number > zero then "+" else "") <> fixed places number

outcomeText :: Outcome -> String
outcomeText = case _ of
  Won -> "Won"
  Tied -> "Tied"
  Lost -> "Lost"

pointsText :: Int -> String
pointsText = case _ of
  1 -> "1 point"
  score -> show score <> " points"

countOf :: String -> Int -> String
countOf noun = case _ of
  1 -> "1 " <> noun
  count -> show count <> " " <> noun <> "s"

renderLesson :: forall w. Learning -> Entry -> HTML w AppAction
renderLesson learning lesson@(Entry kept) = HH.section
  [ classed "learning-lesson", attribute "data-lesson" $ show kept.serial ]
  $ [ HH.h3_ [ HH.text $ (if isLatest then "Last lesson" else "Lesson") <> " · game " <> show kept.game ]
    , HH.p_ [ HH.text $ outcomeText kept.outcome <> " with " <> pointsText kept.score <> "." ]
    , HH.table [ classed "learning-working" ] [ HH.tbody_ $ working <#> \{ what, value } ->
        HH.tr_ [ HH.th_ [ HH.text what ], HH.td_ [ HH.text value ] ] ]
    , HH.p [ classed "learning-moral" ] [ HH.text $ moral lesson ]
    ]
  <> (if null listed then [] else [ renderChanges places largest listed ])
  <> ( if null smaller then [] else
        [ HH.details
          [ classed "learning-smaller" ]
          [ HH.summary_ [ HH.text $ "Show " <> countOf "smaller change" (length smaller) ]
          , renderChanges places largest smaller
          ]
        ]
     )
  <> (if unstored > zero then [ HH.p [ classed "learning-note" ] [ HH.text $ countOf "more change" unstored <> " too small to store." ] ] else [])
  <> ( if null kept.pinned then [] else
        [ HH.p [ classed "learning-note" ] [ HH.text $ "At the weight limit afterwards: " <> joinWith ", " kept.pinned <> "." ] ]
     )
  <> [ renderLessonTuning kept.tuning ]
  <> ( if isLatest then [] else
        [ HH.button [ HE.onClick \_ -> OpenLesson Nothing ] [ HH.text "Back to the last lesson" ] ]
     )
  where
    places = decimalPlaces learning.preferences
    isLatest = (serialOf <$> latest learning.journal) == Just kept.serial
    { listed, smaller } = split (smallestListed learning.preferences) lesson
    unstored = kept.moved - length kept.changes
    largest = fromMaybe one $ maximum $ changeSize <$> kept.changes
    isFirst = kept.game == one
    direction amount = if amount >= zero then "better" else "worse"
    working =
      [ { what: "Reward for this game", value: fixed places kept.reward }
      , { what: "What it expected", value: fixed places kept.expected }
      , { what: "How far its games usually land", value: fixed places kept.typicalSurprise <> " from that" }
      ]
      <> ( if isFirst then [] else
            [ { what: "So this game went"
              , value: fixed places (abs kept.advantage.wanted) <> " typical games " <> direction kept.advantage.wanted
              }
            ]
         )
      <> ( if kept.advantage.wanted == kept.advantage.used then [] else
            [ { what: "Counted as"
              , value: fixed places (abs kept.advantage.used) <> " " <> direction kept.advantage.used <> " (advantage limit)"
              }
            ]
         )
      <> [ { what: "Decisions in the game", value: show kept.decisions } ]
      <> (if kept.stepShortened then [ { what: "Size of the step", value: "shortened to the step limit" } ] else [])

-- | What moved the weights, in a sentence or two. Weights already past the
-- | weight limit the lesson was learned under are brought back to it whether
-- | or not the game teaches anything.
moral :: Entry -> String
moral (Entry kept) = whatItTaught <> whatTheLimitDid
  where
    isFirst = kept.game == one
    taughtNothing = isFirst || learningRate kept.tuning == zero || kept.advantage.used == zero
    pastLimit = length $ filter (\{ before } -> abs before > weightLimit kept.tuning) kept.changes
    broughtBack = if taughtNothing then kept.moved else pastLimit
    movedByGame = kept.moved - broughtBack
    whatItTaught
      | isFirst = "This was its first game on this device. It now knows what to expect"
          <> (if broughtBack == zero then ", and no weight moved." else ".")
      | learningRate kept.tuning == zero = "It learned nothing from how the game went: the learning rate is 0."
      | kept.moved == zero && taughtNothing = "No weight moved: the game went as it expected."
      | taughtNothing = "The game went as it expected."
      | movedByGame == zero = "How the game went moved no weight."
      | kept.advantage.used > zero = "It moved toward the plays it made: " <> countOf "weight" movedByGame <> " moved."
      | otherwise = "It moved away from the plays it made: " <> countOf "weight" movedByGame <> " moved."
    whatTheLimitDid = case broughtBack of
      0 -> ""
      1 -> " 1 weight was brought back to the weight limit."
      count -> " " <> show count <> " weights were brought back to the weight limit."

-- | The tuning a lesson was learned under, naming what wasn't the default.
renderLessonTuning :: forall w i. Tuning -> HTML w i
renderLessonTuning tuning = HH.details
  [ classed "learning-lesson-tuning" ]
  [ HH.summary_ [ HH.text $ "Learned under " <> if null changed then "the default tuning" else joinWith ", " (described <$> changed) ]
  , HH.table [ classed "learning-working" ] [ HH.tbody_ $ parameters <#> \parameter ->
      HH.tr
        [ attribute "data-parameter" parameter.name ]
        [ HH.th_ [ HH.text parameter.label ], HH.td_ [ HH.text $ Tuning.shown parameter tuning ] ] ]
  ]
  where
    changed = filter (\{ get } -> get tuning /= get defaultTuning) parameters
    described parameter = toLower parameter.label <> " " <> Tuning.shown parameter tuning

renderChanges :: forall w i. DecimalPlaces -> Number -> Array Change -> HTML w i
renderChanges places largest changes = HH.table
  [ classed "learning-changes" ]
  [ renderHeadings [ "Before", "After", "Change", "" ]
  , HH.tbody_ $ changes <#> \change ->
      HH.tr
        [ classed "learning-change"
        , attribute "data-feature" change.name
        , attribute "data-before" $ show change.before
        , attribute "data-after" $ show change.after
        ]
        [ renderFeature change.name
        , HH.td_ [ HH.text $ fixed places change.before ]
        , HH.td_ [ HH.text $ fixed places change.after ]
        , HH.td_ [ HH.text $ signed places $ change.after - change.before ]
        , HH.td
          [ classed "learning-bar-cell" ]
          [ HH.div
            [ classed $ if change.after >= change.before then "learning-bar learning-bar-up" else "learning-bar learning-bar-down"
            , attribute "style" $ "width: " <> percent (changeSize change / largest)
            ]
            []
          ]
        ]
  ]

renderHeadings :: forall w i. Array String -> HTML w i
renderHeadings headings = HH.thead_
  [ HH.tr_ $ [ HH.th [ classed "learning-feature" ] [ HH.text "Feature" ] ] <> (HH.th_ <<< pure <<< HH.text <$> headings) ]

renderFeature :: forall w i. String -> HTML w i
renderFeature name = HH.td
  [ classed "learning-feature" ]
  [ HH.span_ [ HH.text $ label name ]
  , HH.code_ [ HH.text name ]
  ]

percent :: Number -> String
percent share = show (clamp zero 100.0 $ share * 100.0) <> "%"

renderJournal :: forall w. Learning -> Maybe Int -> HTML w AppAction
renderJournal { journal, preferences } shown = HH.section
  [ classed "learning-journal" ]
  $ [ HH.h3_ [ HH.text $ "History · " <> countOf "lesson" (length kept) <> " kept" ] ]
  <> (if null kept then [] else [ renderRewardChart journal, renderWinsChart preferences journal ])
  <> [ HH.ol [ classed "learning-lessons" ] $ kept <#> \(Entry lesson) ->
        HH.li_
          [ HH.button
            [ classed $ if shown == Just lesson.serial then "learning-lesson-link learning-lesson-shown" else "learning-lesson-link"
            , attribute "data-lesson" $ show lesson.serial
            , HE.onClick \_ -> OpenLesson $ Just lesson.serial
            ]
            [ HH.text $ "Game " <> show lesson.game <> " · " <> outcomeText lesson.outcome <> ", " <> pointsText lesson.score
                <> " · reward " <> fixed places lesson.reward <> " · " <> countOf "weight" lesson.moved <> " moved"
            ]
          ]
    ]
  where
    kept = entries journal
    places = decimalPlaces preferences

renderRewardChart :: forall w i. Journal -> HTML w i
renderRewardChart journal = HH.figure
  [ classed "learning-chart" ]
  [ HH.figcaption_ [ HH.text "Reward of each game, oldest first, from −1 to 1" ]
  , HH.div
    [ classed "learning-chart-plot learning-chart-signed", attribute "role" "img", attribute "aria-label" "Reward of each kept game" ]
    $ rewards journal <#> \reward -> HH.div
        [ classed "learning-chart-column" ]
        [ HH.div
          [ classed $ if reward >= zero then "learning-chart-bar learning-chart-gain" else "learning-chart-bar learning-chart-loss"
          , attribute "style" $ (if reward >= zero then "bottom: 50%; height: " else "top: 50%; height: ") <> percent (abs reward / 2.0)
          ]
          []
        ]
  ]

renderWinsChart :: forall w i. Preferences -> Journal -> HTML w i
renderWinsChart preferences journal = HH.figure
  [ classed "learning-chart" ]
  [ HH.figcaption_ [ HH.text $ "Share of games won in each block of games, oldest first: " <> joinWith ", " (described <$> blocks) ]
  , HH.div
    [ classed "learning-chart-plot", attribute "role" "img", attribute "aria-label" "Games won in each block of kept games" ]
    $ blocks <#> \{ games, wins } -> HH.div
        [ classed "learning-chart-column" ]
        [ HH.div
          [ classed "learning-chart-bar learning-chart-gain"
          , attribute "style" $ "bottom: 0; height: " <> percent (toNumber wins / toNumber (max one games))
          ]
          []
        ]
  ]
  where
    blocks = winBlocks (gamesPerPoint preferences) journal
    described { games, wins } = show wins <> " of " <> show games

-- | One weight of the model: where it started, where it is, and how far it
-- | has drifted.
type WeightRow = { name :: String, start :: Number, now :: Number, drift :: Number, atLimit :: Boolean }

-- | Every weight the model or its starting point names, filtered by text
-- | found in its name or label, in the order asked for.
weightRows :: Tuning -> ModelSort -> String -> Model -> Array WeightRow
weightRows tuning sort text model = ordered $ filter matches $ row <$> names
  where
    started = weights initialModel
    current = weights model
    names = nub $ dimensions started <> dimensions current
    row name =
      { name
      , start: component name started
      , now: component name current
      , drift: component name current - component name started
      , atLimit: abs (component name current) >= weightLimit tuning
      }
    wanted = toLower text
    matches { name } = contains (Pattern wanted) (toLower name) || contains (Pattern wanted) (toLower $ label name)
    ordered = case sort of
      BySize -> sortWith (negate <<< abs <<< _.now)
      ByDrift -> sortWith (negate <<< abs <<< _.drift)
      ByName -> sortWith _.name

renderModel :: forall w. Learning -> HTML w AppAction
renderModel { model, tuning, preferences, sort, filter: text } = HH.section
  [ classed "learning-model" ]
  [ HH.h3_ [ HH.text "Model" ]
  , HH.p
    [ classed "learning-model-summary" ]
    [ HH.text $ countOf "game" (gamesLearned model) <> " learned · average reward " <> fixed places (averageReward model)
        <> " · games vary by " <> fixed places (rewardDeviation model)
    ]
  , HH.div
    [ classed "learning-model-controls" ]
    $ [ HH.span_ [ HH.text "Sort: " ] ]
    <> (sortButton <$> [ { by: BySize, name: "largest" }, { by: ByDrift, name: "most changed" }, { by: ByName, name: "name" } ])
    <> [ HH.label_
          [ HH.text " Filter: "
          , HH.input
            [ HP.type_ HP.InputText
            , classed "learning-filter"
            , HP.value text
            , HE.onValueInput FilterModel
            ]
          ]
       ]
  , HH.p [ classed "learning-note" ] [ HH.text $ countOf "weight" (length rows) <> " shown." ]
  , HH.table
    [ classed "learning-weights" ]
    [ renderHeadings [ "Start", "Now", "Drift" ]
    , HH.tbody_ $ rows <#> \weight ->
        HH.tr
          [ classed "learning-weight", attribute "data-feature" weight.name ]
          [ renderFeature weight.name
          , HH.td_ [ HH.text $ fixed places weight.start ]
          , HH.td_ $ [ HH.text $ fixed places weight.now ]
              <> (if weight.atLimit then [ HH.span [ classed "learning-at-limit" ] [ HH.text " at limit" ] ] else [])
          , HH.td_ [ HH.text $ signed places weight.drift ]
          ]
    ]
  ]
  where
    places = decimalPlaces preferences
    rows = weightRows tuning sort text model
    sortButton { by, name } = HH.button
      [ classed $ if by == sort then "learning-sort learning-sort-active" else "learning-sort"
      , attribute "aria-pressed" $ show $ by == sort
      , HE.onClick \_ -> SortModel by
      ]
      [ HH.text name ]

-- | A number the player can type: where it stands, what it stands at unless
-- | changed, and what was last typed if that was refused.
type Field =
  { name :: String
  , label :: String
  , explanation :: Array String
  , accepted :: String
  , current :: String
  , standard :: String
  , refusal :: Maybe Refusal
  , typed :: String -> AppAction
  }

renderField :: forall w. Field -> HTML w AppAction
renderField field = HH.div
  [ classed "learning-setting" ]
  $ [ HH.label_
      [ HH.text $ field.label <> ": "
      , HH.input
        [ HP.type_ HP.InputText
        , attribute "inputmode" "decimal"
        , attribute "data-setting" field.name
        , HP.value $ maybe field.current _.text field.refusal
        , HE.onValueChange field.typed
        ]
      ]
    , HH.button
      [ HP.disabled $ field.current == field.standard && isNothing field.refusal
      , HE.onClick \_ -> field.typed field.standard
      ]
      [ HH.text "Restore default" ]
    ]
  <> foldMap (\{ reason } -> [ renderRefusal reason ]) field.refusal
  <> (HH.p_ <<< pure <<< HH.text <$> field.explanation)
  <> [ HH.span [ classed "learning-accepted" ] [ HH.text $ "Accepts " <> field.accepted <> "." ] ]

renderRefusal :: forall w i. String -> HTML w i
renderRefusal reason = HH.p
  [ classed "learning-refusal", attribute "role" "alert" ]
  [ HH.text $ "Not changed. " <> reason ]

renderTuning :: forall w. Learning -> HTML w AppAction
renderTuning { tuning, tuningRefused } = HH.section
  [ classed "learning-tuning" ]
  $ [ HH.h3_ [ HH.text "How it plays and learns" ]
    , HH.p
      [ classed "learning-note" ]
      [ HH.text "A change applies from its next play, and to the next game that ends. What it has learned stays." ]
    ]
  <> (tuningField <$> parameters)
  <> [ HH.p
        [ classed "learning-note" ]
        [ HH.text $ "One number is fixed, because it only guards a division: its games are taken to vary by at least "
            <> toString smallestDeviation <> "."
        ]
     , HH.button
        [ HP.disabled $ tuning == defaultTuning && Map.isEmpty tuningRefused
        , HE.onClick \_ -> RestoreDefaultTuning
        ]
        [ HH.text "Restore default tuning" ]
     ]
  where
    tuningField parameter = renderField
      { name: parameter.name
      , label: parameter.label
      , explanation: [ parameter.explanation ]
      , accepted: "any number " <> parameter.accepted
      , current: Tuning.shown parameter tuning
      , standard: Tuning.shown parameter defaultTuning
      , refusal: Map.lookup parameter.name tuningRefused
      , typed: TypeTuning parameter.name
      }

renderTransfer :: forall w. Learning -> HTML w AppAction
renderTransfer { transfer: { pasted, told } } = HH.section
  [ classed "learning-transfer" ]
  $ [ HH.h3_ [ HH.text "Copy and import" ]
    , HH.p_ [ HH.text "Copy puts its model and tuning on the clipboard as text, to keep or to import on another device." ]
    , HH.button [ HE.onClick \_ -> CopyLearning ] [ HH.text "Copy" ]
    , HH.label_
      [ HH.text "Text to import: "
      , HH.textarea
        [ classed "learning-pasted"
        , HP.rows 3
        , HP.value pasted
        , HE.onValueInput WritePastedLearning
        ]
      ]
    , HH.p
      [ classed "learning-note" ]
      [ HH.text "Importing replaces the model and tuning on this device. The lesson history stays." ]
    , HH.button
      [ HP.disabled $ String.null $ trim pasted, HE.onClick \_ -> ImportLearning ]
      [ HH.text "Import" ]
    ]
  <> case told of
      NothingYet -> []
      Copied -> [ renderDone "Copied." ]
      Imported -> [ renderDone "Imported. It plays with that model and tuning from its next play." ]
      ImportRefused reason -> [ renderRefusal reason ]
  where
    renderDone text = HH.p [ classed "learning-transferred", attribute "role" "status" ] [ HH.text text ]

renderSettings :: forall w. Learning -> HTML w AppAction
renderSettings { preferences, refused } = HH.section
  [ classed "learning-settings" ]
  $ [ HH.h3_ [ HH.text "Settings for this tab" ] ] <> (settingField <$> settings)
  where
    settingField setting = renderField
      { name: setting.name
      , label: setting.label
      , explanation: []
      , accepted: setting.accepted
      , current: setting.shown preferences
      , standard: setting.shown defaults
      , refusal: Map.lookup setting.name refused
      , typed: TypeLearningSetting setting.name
      }
