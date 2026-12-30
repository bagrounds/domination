--| ## AI Generated Module Summary (llama3.2:3b)
--|
--| ### Description
--| Module implements game state management for a card-based strategy game, handling player actions, supply toggle, and auto-playing turns.
--|
--| ### Key Concepts
--| * **Audio Context Management**: The module manages an AudioContext to play sounds for various game events.
--| * **Game State Updates**: The module updates the game state through Halogen's `H.modify_` and `H.raise` functions, which allow for efficient, immutable updates to the game state.
--| * **Playmaking Logic**: The module implements the logic for making plays (e.g., buying cards, playing actions) using a combination of conditional statements, pattern matching, and data transformations.

module Domination.UI.Domination where

import Prelude

import AppAction (CardSpecSelection)
import AppState (Config)
import AppState as AppState
import Audio.WebAudio.Types (AudioContext)
import Data.Array (filter, findIndex, uncons, (:))
import Data.Array.NonEmpty ((!!))
import Data.Either (Either(..))
import Control.Alt ((<|>))
import Data.Foldable (foldMap, for_, length)
import Data.FunctorWithIndex (mapWithIndex)
import Data.Generic.Rep (class Generic)
import Data.Lens.Fold ((^?))
import Data.Lens.Setter ((%~), (.~))
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Tuple (Tuple(..), fst)
import Data.Int (toNumber)
import Domination.Capability.Audio (class Audio, beep)
import Domination.Capability.Audio as Sound
import Domination.Capability.Dom (class Dom)
import Domination.Capability.Log (class Log, log)
import Domination.Capability.Random (class Random)
import Domination.Capability.Storage (class Storage)
import Domination.Data.Card (Card, _card, passFilter)
import Domination.Data.Card (isAction) as Card
import Domination.Data.Choice (Choice(..))
import Domination.Data.Game (Game)
import Domination.Data.Game (choicesOutstanding, isAttacked, isBenefitted, new) as Game
import Domination.Data.Game.Engine (choiceTurn, makeAutoPlay) as Game
import Domination.Data.Phase (Phase(..))
import Domination.Data.Play (Play(..))
import Domination.Data.Play as Play
import Domination.Data.Player (Player)
import Domination.Data.Player as Player
import Domination.Data.SelectCards (SelectCards(..))
import Domination.Data.Stack (Stack, stackCards)
import Domination.Data.Standings (standings)
import Domination.Data.StackEvaluation (StackExpression(..))
import Domination.Data.Supply (negativePoints, nonEmptyStacks, positivePoints)
import Domination.Data.Var (Var(..))
import Domination.UI.Card (render) as Card
import Domination.UI.ChoiceMoveFromTo as MoveFromTo
import Domination.UI.ChooseCards as ChooseCards
import Domination.UI.ChooseFromSupply as ChooseFromSupply
import Domination.UI.Css as Css
import Domination.UI.DomSlot (Area(..), DomSlot(..))
import Domination.UI.Domination.Action (Action(..))
import Domination.Data.AI as AI
import Domination.Data.AI.Learning (Model, gamesLearned, verdictFor)
import Domination.Data.AI.Learning.Checkpoint (Checkpoint, Shown, checkpoint, resume)
import Domination.Data.AI.Learning.Episode (Conclusion(..), Episode(..), Gap(..), Report, describe, forget, observe, record, report)
import Domination.Data.AI.Learning.Tuning (Tuning)
import Domination.Data.AI.Strategy (Strategy(..))
import Domination.Data.Problem (Problem(..))
import Domination.UI.Domination.ActiveState (ActiveState, BotConfig, ComponentState, PendingBotPlay, isPendingFor, mkComponentState, _active, _i, _playerIndex, _showSupply, _state)
import Domination.UI.Domination.GameEvent (GameEvent(..))
import Domination.UI.Hud as Hud
import Domination.UI.Icons as Icons
import Domination.UI.PickN as PickN
import Domination.UI.RenderText (renderText)
import Domination.UI.Standings as Standings
import Domination.Data.Chat (logPlay)
import Domination.UI.Util (acknowledge, chooseOne, h1__)
import Halogen as H
import Halogen.Component (ComponentSlot)
import Halogen.Data.Slot (Slot)
import Halogen.HTML (HTML)
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Halogen.Query.HalogenM (HalogenM)
import Effect.Aff (Milliseconds(..), delay)
import Effect.Aff.Class (class MonadAff, liftAff)
import Type.Proxy (Proxy(..))
import Web.UIEvent.MouseEvent (MouseEvent)

data GameQuery a
  = LoadActiveState ActiveState a
  | ReceiveGame { state :: Game, i :: Int } a
  | StartNewGameRequest AppState.Config a
  | ConfigureBots BotConfig a
  | UseLearningModel Model a
  | UseLearningTuning Tuning a
  | ForgetLearning { model :: Model, tuning :: Tuning } a
  | ResumeLearning Checkpoint a

derive instance genericGameQuery :: Generic (GameQuery a) _

_component :: Proxy "Domination"
_component = Proxy

type Component query r m action =
  ComponentSlot
  ( "Domination" :: Slot query GameEvent DomSlot
  , "description" :: H.Slot query Unit DomSlot
  | r
  )
  m
  action

component
  :: forall input m
  . Log m
  => Storage m
  => Dom m
  => Random m
  => Audio m
  => MonadAff m
  => Config
  -> AudioContext
  -> H.Component GameQuery input GameEvent m
component config audioContext =
  H.mkComponent { initialState, render, eval }
  where
  initialState _ = mkComponentState
    { botStrategies: config.botStrategies, botDelay: config.botDelay }
    { i: zero
    , playerIndex: config.nextPlayerIndex
    , playerCount: config.nextPlayerCount
    , state: Game.new one kingdom config.longGame
    , showSupply: true
    }
  kingdom = (_.cardSpec >>> _card) <$> _.selected `filter` config.kingdom
  render = renderPlayerN
  eval = H.mkEval H.defaultEval
    { handleAction = handleAction audioContext
    , handleQuery = handleQuery audioContext
    }

updateShowSupply :: ActiveState -> Game -> Boolean
updateShowSupply activeState { turn: nextTurn, phase } =
  case activeState, activeState.playerIndex, nextTurn, phase of
  { state: { turn } }, me, nt, BuyPhase
    | me == turn && me /= nt -> false
    | me == nt -> true
  _, me, nt, ActionPhase
    | me == nt -> false
  { showSupply }, _, _, _ -> showSupply


handleQuery
  :: forall slots m a
  . Log m
  => Storage m
  => Audio m
  => Random m
  => MonadAff m
  => AudioContext
  -> GameQuery a
  -> H.HalogenM ComponentState Action slots GameEvent m (Maybe a)
handleQuery audioContext = case _ of
  ReceiveGame { state, i } a -> do
    cs <- H.get
    let activeGame = cs.active

    if Game.isAttacked activeGame.playerIndex state
    then beep audioContext Sound.Attacked
    else if Game.isBenefitted activeGame.playerIndex state
    then beep audioContext Sound.Benefitted
    else
      if activeGame.state.turn /= activeGame.playerIndex
      && state.turn == activeGame.playerIndex
      then beep audioContext Sound.YourTurn
      else pure unit

    let
      previousI = activeGame.i
      expectedI = previousI + one
    log $ "Expected i = " <> (show expectedI)
      <> ". Received i = " <> (show i)

    let
      newShowSupply = updateShowSupply activeGame state
      newActiveState =
        { playerIndex: activeGame.playerIndex
        , playerCount: length state.players
        , state
        , i
        , showSupply: newShowSupply
        }
    H.modify_ $ _active .~ newActiveState
    H.raise $ SaveGame newActiveState
    gameShown audioContext
    pure $ Just a

  LoadActiveState activeState@{ state } a -> do
    cs <- H.get
    let
      newShowSupply = updateShowSupply cs.active state

    H.modify_ $ _active .~ ((_showSupply .~ newShowSupply) activeState)
    gameShown audioContext
    pure $ Just a

  StartNewGameRequest config' a -> do
    let
      { kingdom
      , nextPlayerIndex: playerIndex
      , nextPlayerCount: playerCount
      , longGame
      , botStrategies
      , botDelay
      } = config'

    cancelPendingBotPlay
    H.modify_ $ (_active <<< _playerIndex .~ playerIndex)
      >>> _ { botConfig = { botStrategies, botDelay } }
    let (selecteds :: Array CardSpecSelection) = _.selected `filter` kingdom
    let (f :: CardSpecSelection -> Card) = (_.cardSpec >>> _card)
    let (supply :: Array Card) = f <$> selecteds
    playAndReport
      playerIndex
      (NewGame { playerCount, supply, longGame })
      audioContext
      (byPlayer audioContext)
    pure $ Just a

  ConfigureBots botConfig a -> do
    cancelPendingBotPlay
    H.modify_ _ { botConfig = botConfig }
    gameShown audioContext
    pure $ Just a

  UseLearningModel model a -> do
    H.modify_ _ { learner { model = model } }
    pure $ Just a

  -- A play already announced was chosen under the old tuning.
  UseLearningTuning tuning a -> do
    cancelPendingBotPlay
    H.modify_ _ { learner { tuning = tuning } }
    playBotTurns audioContext
    pure $ Just a

  ForgetLearning { model, tuning } a -> do
    cancelPendingBotPlay
    H.modify_ \cs -> cs { learner { model = model, tuning = tuning, episode = forget cs.learner.episode } }
    keepEpisode
    playBotTurns audioContext
    pure $ Just a

  ResumeLearning saved a -> do
    H.modify_ _ { learner { episode = NothingSeen, saved = saved } }
    pure $ Just a

type ChildComponents query r m =
  ComponentSlot
  ( "MoveFromTo" :: H.Slot query Choice DomSlot
  , "PickN" :: H.Slot query (Array Choice) DomSlot
  , "description" :: H.Slot query Unit DomSlot
  , "ChooseFromSupply" :: H.Slot query (Maybe String) DomSlot
  , "ChooseCards" :: H.Slot query (Array Int) DomSlot
  | r
  )
  m
  Action

renderPlayerN
  :: forall query r m
  . Dom m
  => Log m
  => ComponentState
  -> HTML (ChildComponents query r m) Action
renderPlayerN cs = HH.div
  [ HP.class_ Css.domination ] $
  ( case activeState.state.result of
    Nothing -> renderPlayers activeState
    Just result ->
      [ Standings.render activeState.playerIndex result
          (foldMap (pure <<< renderLearningReport cs.learner.model) cs.learner.report)
          $ standings activeState.state.players
      ]
  ) <> renderBotOverlay cs
  where
  activeState = cs.active

-- | Under the standings: whether the Learning Bot learned from the game.
renderLearningReport :: forall w. Model -> Report -> HTML w Action
renderLearningReport model gameReport = HH.p
  [ HP.class_ $ HH.ClassName "learning-report"
  , HP.attr (HH.AttrName "role") "status"
  ]
  [ HH.text $ describe gameReport <> " Games learned on this device: " <> show (gamesLearned model) <> ". "
  , HH.button
    [ HP.class_ $ HH.ClassName "learning-report-link"
    , HE.onClick \_ -> SeeLesson
    ]
    [ HH.text "See what changed" ]
  ]

renderBotOverlay :: forall w. ComponentState -> Array (HTML w Action)
renderBotOverlay { botConfig: { botDelay }, pendingBotPlay } =
  case pendingBotPlay of
    Just pending | botDelay > zero ->
      [ HH.keyed
        (HH.ElemName "div")
        [ HP.class_ $ HH.ClassName "bot-play-overlay"
        , HP.attr (HH.AttrName "role") "status"
        , HP.attr (HH.AttrName "aria-live") "polite"
        ]
        [ Tuple (show pending.i) $ HH.div
          [ HP.class_ $ HH.ClassName "bot-play-card" ]
          [ renderCountdown botDelay
          , HH.div
            [ HP.class_ $ HH.ClassName "bot-play-message" ]
            [ HH.span
              [ HP.class_ $ HH.ClassName "bot-play-name" ]
              [ HH.text $ AI.botLabel pending.bot <> ": " ]
            , HH.span
              [ HP.class_ $ HH.ClassName "play-made" ]
              [ fromMaybe (HH.text $ "ends the " <> phaseName pending.state.phase)
                $ renderText <$> logPlay pending.state pending.play
              ]
            ]
          ]
        ]
      ]
    _ -> []

phaseName :: Phase -> String
phaseName = case _ of
  ActionPhase -> "action phase"
  BuyPhase -> "buy phase"
  CleanupPhase -> "cleanup phase"

renderCountdown :: forall w i. Int -> HTML w i
renderCountdown botDelay = HH.elementNS svgNamespace (HH.ElemName "svg")
  [ svgClass "bot-play-countdown"
  , HP.attr (HH.AttrName "viewBox") "0 0 36 36"
  , HP.attr (HH.AttrName "aria-hidden") "true"
  ]
  [ HH.elementNS svgNamespace (HH.ElemName "circle")
    [ svgClass "bot-play-countdown-ring"
    , HP.attr (HH.AttrName "cx") "18"
    , HP.attr (HH.AttrName "cy") "18"
    , HP.attr (HH.AttrName "r") "15"
    , HP.attr (HH.AttrName "pathLength") "100"
    , HP.attr (HH.AttrName "style") $ "animation-duration: " <> show botDelay <> "ms"
    ]
    []
  ]
  where
    svgNamespace = HH.Namespace "http://www.w3.org/2000/svg"
    svgClass = HP.attr (HH.AttrName "class")

renderSupply'
  :: forall query r m
  . Dom m
  => Log m
  => ActiveState
  -> Player
  -> HTML (ChildComponents query r m) Action
renderSupply' cs@{ showSupply, state, playerIndex } player =
  let
    activity =
      if state.turn == playerIndex
      && state.phase == BuyPhase
      then Css.active
      else Css.inactive
  in
  if not showSupply
  then HH.div
    [ HP.classes $ [ Css.supply, Css.collapsed, activity ] ]
    []
  else HH.div
    [ HP.classes $
      [ Css.supply
      , Css.showing
      , activity
      ] <> if player.buys < one
        then [ Css.waiting ]
        else []
    ]
    [ HH.ul
      [ HP.class_ Css.stats ]
      [ HH.li
        [ HP.class_ Css.stat ]
        [ HH.text $ "+"
        , renderText $ positivePoints cs.state.supply
        ]
      , HH.li
        [ HP.class_ Css.stat ]
        [ renderText $ negativePoints cs.state.supply
        ]
      ]
    , HH.ul_ $ renderSupply player cs
    ]

renderSupply
  :: forall query r m
  . Dom m
  => Log m
  => Player
  -> ActiveState
  -> Array (HTML (ChildComponents query r m) Action)
renderSupply player { playerIndex, state } =
  renderStackI `mapWithIndex` state.supply
  where
    renderStackI stackIndex =
      renderStack onClick player (CardSlot SupplyArea stackIndex)
      where
        onClick _ =
          MakePlay $ Purchase { playerIndex, stackIndex }

renderDeck :: forall widget. Player -> HTML widget Action
renderDeck player = HH.button
  [ HE.onClick (const DoNothing), HP.class_ Css.deck ]
  [ HH.ul_
    [ HH.li [] [ HH.text "Discard" ]
    , HH.li [] [ HH.text $ show $ (length player.discard :: Int)]
    ]
  ]

renderDiscard :: forall widget. Player -> HTML widget Action
renderDiscard player = HH.button
  [ HE.onClick (const DoNothing), HP.class_ Css.discard ]
  [ HH.ul_
    [ HH.li [] [ HH.text "Deck" ]
    , HH.li [] [ HH.text $ show $ (length player.deck :: Int) ]
    ]
  ]

renderCard
  :: forall query r m
  . Dom m
  => Log m
  => (MouseEvent -> Action)
  -> Player
  -> Card
  -> DomSlot
  -> HTML (ChildComponents query r m) Action
renderCard onClick player card slotNumber =
  Card.render onClick extraClasses card slotNumber
  where
    extraClasses =
      [ if player.actions > zero
        && Card.isAction card
        then Css.canPlay
        else Css.cantPlay
      ]

renderStack
  :: forall query r m
  . Dom m
  => Log m
  => (MouseEvent -> Action)
  -> Player
  -> DomSlot
  -> Stack
  -> HTML (ChildComponents query r m) Action
renderStack onClick player slotNumber stack =
  HH.li
    [ HP.class_ Css.stack ]
    [ HH.ul_
      [ HH.li
        [ HP.class_ Css.stackCount ]
        [ HH.text $ show stack.count ]
      , HH.li
        [ HP.classes
          [ Css.stackCard
          , if player.buys > zero
            && Player.cash player >= stack.card.cost
            && stack.count > zero
            then Css.canBuy
            else Css.cantBuy
          ]
        ]
        [ renderCard onClick player stack.card slotNumber ]
      ]
    ]

renderPlayers
  :: forall query r m
  . Dom m
  => Log m
  => ActiveState
  -> Array (HTML (ChildComponents query r m) Action)
renderPlayers cs@{ playerIndex, state } =
  case state.players !! playerIndex of
    Nothing ->
      [ HH.text $ "You cannot be player " <> show (playerIndex + 1)
        <> " in a " <> show (length state.players :: Int)
        <> " player game."
      ]
    Just player -> renderPlayer cs player

renderPlayer
  :: forall query r m
  . Dom m
  => Log m
  => ActiveState
  -> Player
  -> Array (HTML (ChildComponents query r m) Action)
renderPlayer cs@{ state, playerIndex } player =
  [ Hud.render cs
  , if Player.hasChoices player
    && playerIndex == Game.choiceTurn state
    then HH.div [ HP.class_ Css.dialogue ] $ fromMaybe [] $
      let
        choice = Player.firstChoice player
        isAttacked = Game.isAttacked playerIndex state
      in
      pure <$> if isAttacked && Player.hasReaction player
      then Just renderReactions
      else renderChoice (CardSlot ChoiceArea) choice
    else HH.div_ []
  , case state.players !! state.turn of
      Nothing -> h1__ $ "No player (" <> show state.turn <> ") in "
        <> show state.players
      Just currentPlayer -> HH.div
        ( if state.turn /= playerIndex
          || Game.choicesOutstanding state
          then [ HP.class_ Css.waiting ]
          else []
        )
        [ renderSupply' cs player
        , HH.div
          [ HP.class_ Css.table ]
          [ renderAtPlay currentPlayer
          , renderBuying currentPlayer
          ]
        , renderHand player cs
        , Hud.renderHandInfos cs
        , HH.div
          [ HP.class_ Css.controls ]
          [ HH.button
            [ HP.class_ Css.undo
            , HE.onClick \_ -> UndoRequest cs
            ]
            [ HH.text "Undo" ]
          , HH.button
            [ HP.class_ Css.supplyToggle
            , HE.onClick \_ -> ToggleSupply
            ]
            [ HH.text "Supply" ]
          , renderNextPhaseButton cs
          ]
        ]
  ]
    where
      renderReactions :: HTML (ChildComponents query r m) Action
      renderReactions =
        let reactions = player.pendingReactions
        in chooseOne (HH.text "Choose a reaction")
          $ { clickEvent: MakePlay $ DoneReacting { playerIndex }
            , text: HH.text "Done reacting"
            }
          : ( ( \reaction ->
                { clickEvent: MakePlay $
                  React { playerIndex, reaction: Just $ fst reaction }
                , text: renderText reaction
                }
              ) <$> reactions
            )

      renderChoice
        :: (Int -> DomSlot)
        -> Maybe Choice
        -> Maybe (HTML (ChildComponents query r m) Action)
      renderChoice baseSlotNumber = map \choice -> case choice of
          StackChoice x@{ expression } ->
            case uncons expression of
              Nothing ->
                h1__ "Something has gone terribly wrong!!!"

              Just
                { head: StackChooseCards
                  y@{ cards: Unbound
                  , filter: Bound filter
                  , from: Bound pile
                  , n: Bound constraint
                  }
                , tail
                } -> HH.div_
                [ HH.slot
                  (Proxy :: Proxy "ChooseCards")
                  (AreaSlot ChoiceArea)
                  ( ChooseCards.component
                    { state
                    , playerIndex
                    , baseSlotNumber
                    , pile
                    , constraint
                    , filter
                    }
                  )
                  unit
                  $ MakePlay
                  <<< ResolveChoice
                  <<< ({ playerIndex, choice: _ })
                  <<< StackChoice
                  <<< (x { expression = _ })
                  <<< (_ : tail)
                  <<< StackChooseCards
                  <<< (y { cards = _ })
                  <<< Bound
                ]

              Just
                { head: StackChooseCards { cards: Bound cards } } ->
                  h1__ $ "Domination: StackChooseCards:"
                    <> " cards already chosen: " <> show cards

              Just
                { head: StackChooseCardFromSupply
                  { cardName: Bound cardName }
                } -> h1__ $ "Domination: StackChooseCardFromSupply:"
                  <> " card already chosen: " <> show cardName

              Just
                { head: StackChooseCardFromSupply
                  y@{ cardName: Unbound
                  , filter: Bound cardFilter
                  }
                , tail
                } ->
                  let
                    predicate :: Card -> Boolean
                    predicate = passFilter cardFilter
                    unfiltered :: Array Card
                    unfiltered = _.card
                      <$> nonEmptyStacks state.supply
                    cards :: Array Card
                    cards = predicate `filter` unfiltered
                  in HH.div_
                    [ HH.slot
                      (Proxy :: Proxy "ChooseFromSupply")
                      (AreaSlot ChoiceArea)
                      ( ChooseFromSupply.component
                        { cards, baseSlotNumber }
                      )
                      unit
                      $ MakePlay
                      <<< ResolveChoice
                      <<< ({ playerIndex, choice: _ })
                      <<< StackChoice
                      <<< (x { expression = _ })
                      <<< (_ : tail)
                      <<< StackChooseCardFromSupply
                      <<< (y { cardName = _ })
                      <<< Bound
                      <<< fromMaybe "couldn't find card in supply"
                    ]

              Just
                { head: StackOption (Bound b)
                } -> h1__ $ "Domination: StackOption:"
                  <> " decision already made: " <> show b

              Just { head: StackOption Unbound, tail } ->
                chooseOne (HH.text x.description)
                  [ { clickEvent: MakePlay $ ResolveChoice
                      { playerIndex
                      , choice: StackChoice x
                        { expression = (StackOption $ Bound $ true)
                          : tail
                        }
                      }
                    , text: HH.text "Yes"
                    }
                  , { clickEvent: MakePlay $ ResolveChoice
                      { playerIndex
                      , choice: StackChoice x
                        { expression = (StackOption $ Bound $ false)
                          : tail
                        }
                      }
                    , text: HH.text "No"
                    }
                  ]

              Just _ ->
                acknowledge
                  (renderText choice)
                  ( MakePlay $ ResolveChoice
                    { playerIndex
                    , choice: StackChoice x
                    }
                  )

          If x ->
            acknowledge (renderText choice) (playEvent If x unit)

          And x ->
            acknowledge (renderText choice) (playEvent And x unit)

          Or x@{ choices } -> chooseOne (HH.text "Choose one")
            $ choices <#> \choice' ->
              { clickEvent: playEvent Or x choice'
              , text: renderText choice'
              }

          PickN x@{ n, choices } -> HH.div_
            [ HH.slot
              (Proxy :: Proxy "PickN")
              (AreaSlot ChoiceArea)
              ( PickN.component
                { title: "Choose " <> show n, n, choices }
              )
              unit
              $ MakePlay
              <<< ResolveChoice
              <<< ({ playerIndex, choice: _ })
              <<< PickN
              <<< (x { resolution = _ })
              <<< Just
            ]

          Option x ->
            chooseOne (renderText x.choice)
              [ { clickEvent: MakePlay $ ResolveChoice
                  { playerIndex
                  , choice: Option x { resolution = Just true }
                  }
                , text: HH.text "Yes"
                }
              , { clickEvent: MakePlay $ ResolveChoice
                  { playerIndex
                  , choice: Option x { resolution = Just false }
                  }
                , text: HH.text "No"
                }
              ]

          MoveFromTo _ -> HH.div_
            [ HH.slot
              (Proxy :: Proxy "MoveFromTo")
              (AreaSlot ChoiceArea)
              ( MoveFromTo.component
                state
                player
                playerIndex
                choice
                baseSlotNumber
              )
              unit
              $ MakePlay
              <<< ResolveChoice
              <<< { playerIndex, choice: _ }
            ]

          GainCards x -> acknowledge
            (renderText choice)
            (playEvent GainCards x unit)

          GainCard x@{ filter: cardFilter } ->
            let
              predicate :: Card -> Boolean
              predicate = passFilter cardFilter
              unfiltered :: Array Card
              unfiltered = _.card <$> nonEmptyStacks state.supply
              cards :: Array Card
              cards = predicate `filter` unfiltered
            in HH.div_
              [ HH.slot
                (Proxy :: Proxy "ChooseFromSupply")
                (AreaSlot ChoiceArea)
                (ChooseFromSupply.component { cards, baseSlotNumber })
                unit
                $ MakePlay
                <<< ResolveChoice
                <<< { playerIndex, choice: _ }
                <<< GainCard
                <<< (x { resolution = _ })
              ]

          GainActions x -> acknowledge
            (renderText choice)
            (playEvent GainActions x unit)

          GainBuys x -> acknowledge
            (renderText choice)
            (playEvent GainBuys x unit)

          Discard x@{ selection: SelectAll } ->
            acknowledge (renderText choice) (playEvent Discard x unit)

          Draw x ->
            acknowledge
            (renderText choice)
            (playEvent Draw x unit)

          GainBonus x ->
            acknowledge
            (renderText choice)
            (playEvent GainBonus x unit)

        where
          playEvent
            :: forall a r2
            . ({ resolution :: Maybe a | r2 } -> Choice)
            -> { resolution :: Maybe a | r2 }
            -> a
            -> Action
          playEvent mk x r = MakePlay $ ResolveChoice
            { playerIndex, choice: mk x { resolution = Just r } }

renderNextPhaseButton
  :: forall w
  . ActiveState
  -> HTML w Action
renderNextPhaseButton { playerIndex, state } =
  HH.button
    [ HP.class_ Css.nextPhase
    , HE.onClick $ const $ MakePlay $ EndPhase { playerIndex }
    ]
    [ HH.span_
      if Game.choicesOutstanding state
      then
        if Game.choiceTurn state == playerIndex
        then waitingForYouToChoose
        else waitingForPlayerToChoose
      else
        if state.turn == playerIndex
        then
          case state.phase of
            ActionPhase -> completeActionPhase
            BuyPhase -> competeBuyPhase
            CleanupPhase -> completeTurn
        else waitingForPlayerTurn
    ]
  where
    completeActionPhase :: Array (HTML w Action)
    completeActionPhase = [HH.text "Complete ", Icons.actions, HH.text " Phase"]
    competeBuyPhase :: Array (HTML w Action)
    competeBuyPhase = [HH.text "Complete ", Icons.buys, HH.text " Phase"]
    completeTurn :: Array (HTML w Action)
    completeTurn = pure $ HH.text "Complete Turn"
    waitingForPlayerTurn :: Array (HTML w Action)
    waitingForPlayerTurn =
      [ HH.text
      $ "Waiting for Player " <> show (state.turn + one) <> " | "
      , renderText state.phase
      ]
    waitingForPlayerToChoose :: Array (HTML w Action)
    waitingForPlayerToChoose =
      [ HH.text
      $ "Waiting for Player "
      <> show (Game.choiceTurn state + one)
      <> " to Choose"
      ]
    waitingForYouToChoose :: Array (HTML w Action)
    waitingForYouToChoose = [HH.text "Waiting for you to Choose"]

renderAtPlay
  :: forall query r m
  . Dom m
  => Log m
  => Player
  -> HTML (ChildComponents query r m) Action
renderAtPlay currentPlayer =
  HH.ul [ HP.class_ Css.play ] $ title : stacks
  where
    title = HH.li
      [ HP.class_ Css.playTitle ]
      [ HH.text "At Play" ]
    stacks =
      ( renderStack (const DoNothing) currentPlayer
      <<< (CardSlot AtPlayArea)
      ) `mapWithIndex` stackCards currentPlayer.atPlay

renderBuying
  :: forall query r m
  . Dom m
  => Log m
  => Player
  -> HTML (ChildComponents query r m) Action
renderBuying currentPlayer =
  HH.ul [ HP.class_ Css.buying ] $ title : stacks
  where
    title = HH.li
      [ HP.class_ Css.buyingTitle ]
      [ HH.text "Buying" ]
    stacks =
      ( renderStack (const DoNothing) currentPlayer
      <<< (CardSlot BuyingArea)
      ) `mapWithIndex` stackCards currentPlayer.buying

renderHand
  :: forall query r m
  . Dom m
  => Log m
  => Player
  -> ActiveState
  -> HTML (ChildComponents query r m) Action
renderHand player { playerIndex, state } = HH.ul
  [ HP.classes $
    [ Css.hand
    , if state.turn == playerIndex
      && state.phase == ActionPhase
      then Css.active
      else Css.inactive
    ] <>
    if player.actions < one
    || (length $ Card.isAction `filter` player.hand) < 1
    then [ Css.waiting ]
    else []
  ] $ title :
    ( \i s ->
      renderStack
        (onClick s player.hand)
        player
        (CardSlot HandArea i)
        s
    ) `mapWithIndex` (stackCards player.hand)
  where
    title = HH.li
      [ HP.class_ Css.handTitle ]
      [ HH.text "Hand" ]
    onClick stack hand = const $ MakePlay
      $ PlayCard { playerIndex,  cardIndex }
      where
        cardIndex = fromMaybe (-one)
          $ findIndex ((_ == stack.card.name) <<< _.name) hand

handleAction
  :: forall s m
  . Log m
  => Random m
  => Audio m
  => MonadAff m
  => AudioContext
  -> Action
  -> HalogenM ComponentState Action s GameEvent m Unit
handleAction audioContext = case _ of
  MakePlay play -> do
    let playerIndex = fromMaybe zero $ play ^? Play._playerIndex
    playAndReport playerIndex play audioContext $ byPlayer audioContext
  UndoRequest as -> do
    cancelPendingBotPlay
    H.raise $ Undo as
  ToggleSupply -> H.modify_ $ _active <<< _showSupply %~ not
  ExecutePendingBotPlay -> do
    cs <- H.get
    case cs.pendingBotPlay of
      Just pending | isPendingFor cs.active pending -> do
        H.modify_ _ { pendingBotPlay = Nothing, botTimer = Nothing }
        playAndReport pending.bot.playerIndex pending.play audioContext
          { refused: reportBotStuck pending.bot
          , committed: recordExperience pending
          }
      _ -> pure unit
  SeeLesson -> H.raise LessonRequested
  DoNothing -> pure unit

-- | What follows a play, told before the new game state is announced:
-- | `refused` when the rules turn it down, `committed` when they accept it.
type PlayOutcome s m =
  { refused :: String -> HalogenM ComponentState Action s GameEvent m Unit
  , committed :: HalogenM ComponentState Action s GameEvent m Unit
  }

byPlayer
  :: forall s m
  . Log m
  => Audio m
  => AudioContext
  -> PlayOutcome s m
byPlayer audioContext = { refused: refuse audioContext, committed: pure unit }

playAndReport
  :: forall s m
  . Log m
  => Random m
  => Audio m
  => Int
  -> Play
  -> AudioContext
  -> PlayOutcome s m
  -> HalogenM ComponentState Action s GameEvent m Unit
playAndReport playerIndex play audioContext outcome = do
  cs <- H.get
  let activeState = cs.active
  let { state, showSupply } = activeState
  let
    lastPhase = state.phase
    lastTurn = state.turn
  result <- Game.makeAutoPlay play activeState.state
  case result of
    Left e -> outcome.refused e
    Right gameState -> do
      outcome.committed
      case play of
        Purchase _ -> beep audioContext Sound.Purchase
        _ -> beep audioContext Sound.Acknowledge
      let
        phase = gameState.phase
        turn = gameState.turn
        newShowSupply =
          case play, playerIndex, lastPhase, phase, lastTurn, turn of
          NewGame _, me, _, _, _, t
            | me == t -> true
          _, me, BuyPhase, _, lt, t
            | me == lt && me /= t -> false
          _, me, _, ActionPhase, _, t
            | me == t -> false
          _, _, _, _, _, _ -> showSupply
        playMade = case play of
          EndPhase _ -> Nothing
          _ -> Just
            { play
            , playerIndex
            , state: activeState.state
            }
        newI = case play of
          NewGame _ -> zero
          _ -> activeState.i + one
      H.modify_ $ _active %~
        ( (_playerIndex .~ activeState.playerIndex)
        >>> (_i .~ newI)
        >>> (_showSupply .~ newShowSupply)
        )
      H.raise $ NewState
        (((_i .~ newI) >>> (_state .~ gameState)) activeState)
        playMade

-- | The rules refused what the player asked for: expected, so not a problem.
refuse
  :: forall s m
  . Log m
  => Audio m
  => AudioContext
  -> String
  -> HalogenM ComponentState Action s GameEvent m Unit
refuse audioContext reason = do
  beep audioContext Sound.Error
  log $ "Refused: " <> reason

-- | A bot that can't choose a play, or chooses one the rules refuse, leaves
-- | the game waiting for it: a fault, unlike a refused human click.
reportBotStuck
  :: forall s m
  . AI.Bot
  -> String
  -> HalogenM ComponentState Action s GameEvent m Unit
reportBotStuck bot detail = H.raise $ ProblemOccurred $ BotStuck { bot: AI.botLabel bot, detail }

playBotTurns
  :: forall s m
  . Log m
  => Random m
  => Audio m
  => MonadAff m
  => AudioContext
  -> HalogenM ComponentState Action s GameEvent m Unit
playBotTurns audioContext = do
  cs <- H.get
  let
    alreadyScheduled = maybe false (isPendingFor cs.active) cs.pendingBotPlay
    botToAct = AI.findBotToAct (seatedBots cs) cs.active.state
  unless alreadyScheduled do
    cancelPendingBotPlay
    for_ botToAct \bot ->
      AI.generateBotDecision cs.learner.tuning cs.learner.model bot cs.active.state >>= case _ of
        Left e -> reportBotStuck bot e
        Right { chosen: play, experience } -> scheduleBotPlay audioContext
          { bot, play, i: cs.active.i, state: cs.active.state, experience }

-- | The bots this page plays for: none while its player has no seat.
seatedBots :: ComponentState -> Array AI.Bot
seatedBots { active, botConfig } =
  if active.playerIndex < length active.state.players
  then AI.assignBotIndices active.playerIndex botConfig.botStrategies
  else []

-- | Every game state the page comes to show passes through here.
gameShown
  :: forall s m
  . Log m
  => Random m
  => Audio m
  => MonadAff m
  => AudioContext
  -> HalogenM ComponentState Action s GameEvent m Unit
gameShown audioContext = do
  learnFromGame
  playBotTurns audioContext

-- | Follows the Learning Bot's game. The moment it ends, tells whether
-- | the bot learned from it, handing over the lesson when it did.
learnFromGame
  :: forall s m
  . HalogenM ComponentState Action s GameEvent m Unit
learnFromGame = do
  cs <- H.get
  let
    over = isJust cs.active.state.result
    learnerSeat = AI.learnerSeat $ seatedBots cs
    followed = case cs.learner.episode, shownState cs <$ learnerSeat of
      NothingSeen, Just state -> resume state cs.learner.saved
      unresumable, _ -> unresumable
    { episode, conclusion } = observe { step: cs.active.i, seat: learnerSeat, over } followed
    concluded = conclusion <#> case _ of
      Learned { seat, experience } ->
        maybe (GameNotLearned NothingDecided) (GameLearned <<< { verdict: _, experience })
          $ verdictFor seat cs.active.state
      NotLearned gap -> GameNotLearned gap
    shown = (report <$> conclusion) <|> (if over then cs.learner.report else Nothing)
  H.modify_ _ { learner { episode = episode, report = shown } }
  for_ concluded H.raise
  keepEpisode

-- | The game state shown, as a checkpoint marks it.
shownState :: ComponentState -> Shown
shownState cs =
  { step: cs.active.i, game: cs.active.state, gamesLearned: gamesLearned cs.learner.model }

-- | Has the room keep what the page now follows of the Learning Bot's game,
-- | so a reload takes it up from here.
keepEpisode
  :: forall s m
  . HalogenM ComponentState Action s GameEvent m Unit
keepEpisode = do
  cs <- H.get
  let saved = checkpoint (shownState cs) cs.learner.episode
  when (saved /= cs.learner.saved) do
    H.modify_ _ { learner { saved = saved } }
    H.raise $ SaveCheckpoint saved

recordExperience
  :: forall s m
  . PendingBotPlay
  -> HalogenM ComponentState Action s GameEvent m Unit
recordExperience { bot, i, experience } =
  when (bot.strategy == Learning) $ H.modify_ \cs -> cs
    { learner
      { episode = record { step: i, seat: bot.playerIndex } experience cs.learner.episode }
    }

scheduleBotPlay
  :: forall s m
  . Log m
  => Random m
  => Audio m
  => MonadAff m
  => AudioContext
  -> PendingBotPlay
  -> HalogenM ComponentState Action s GameEvent m Unit
scheduleBotPlay audioContext pending = do
  delayMs <- H.gets $ _.botConfig.botDelay >>> max zero >>> toNumber
  H.modify_ _ { pendingBotPlay = Just pending }
  log $ AI.botLabel pending.bot <> " will play " <> show pending.play
    <> " in " <> show delayMs <> "ms"
  botTimer <- H.fork do
    liftAff $ delay $ Milliseconds delayMs
    handleAction audioContext ExecutePendingBotPlay
  H.modify_ _ { botTimer = Just botTimer }

cancelPendingBotPlay
  :: forall s m
  . HalogenM ComponentState Action s GameEvent m Unit
cancelPendingBotPlay = do
  { botTimer } <- H.get
  for_ botTimer H.kill
  H.modify_ _ { pendingBotPlay = Nothing, botTimer = Nothing }
