--| ## AI Generated Module Summary (llama3.2:3b)
--|
--| ### Description
--| Initialize a chat application with a game that can be played by multiple players using a WebSockets-based architecture, implementing features such as game state management, player management, and error handling.
--|
--| ### Key Concepts
--| * **Halogen**: A functional programming framework for building reactive user interfaces in Haskell.
--| * **State Management**: The module uses Halogen's state management system to manage the application's state and interact with its components.
--| * **Event Handling**: The module defines a `HandleGameEvent` function that handles game events, such as new states, saving games, and undoing moves.

module Main where

import Prelude

import AppAction (AppAction(..))
import AppState (AppState, CardSpecSelection, MailboxSession, SettingsTab(..), TransferOutcome(..), _settingsTab, _botDelay, _mailbox, _mailboxUrl, defaultMailboxUrl, _chatNumber, _connectedClients, _connectionCount, _debugReport, _dominationConfig, _id, _inviteBaseUrl, _kingdom, _longGame, _maybeAudioContext, _maybeBroadcaster, _message, _relayReachable, _messages, _renameProposals, _serverUrl, _showMenu, _username, _usernames, addBot, arrived, clampBotDelay, defaultKingdom, defaultServerUrl, knowing, newApp, normalizeRoster, removeBot, setPlayerCount, setPlayerIndex, upgradeSelection)
import DebugLog as DebugLog
import Audio.WebAudio.Types (AudioContext)
import Control.Monad.State (class MonadState)
import Data.Argonaut (class DecodeJson, class EncodeJson)
import Data.Array (elem, length, take)
import Data.Array as Array
import Data.Foldable (for_, traverse_)
import Data.Foldable as Foldable
import Data.Bifunctor (rmap)
import Data.Either (Either(..), either, hush, isRight)
import Data.HashMap as HashMap
import Data.Map as Map
import Data.String as String
import Effect.Aff.Class (class MonadAff, liftAff)
import Data.Lens.Getter (view)
import Data.Lens.Prism (review)
import Data.Lens.Setter (over, set, (%~), (.~))
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Tuple (Tuple(..))
import Domination.AppM (runAppM)
import Domination.Capability.Audio (class Audio, newAudioContext, runAudioM)
import Domination.Capability.ClearGeneration as ClearGeneration
import Domination.Capability.StorageInspector as StorageInspector
import Domination.Capability.Broadcast (class Broadcast, broadcast, maybeCreateBroadcaster, reopen)
import Domination.Capability.Broadcast.WebSocket (WebSocketBroadcaster)
import Domination.Capability.Clock (class Clock, now)
import Domination.Capability.Dom (class Dom, locationHash, pageBaseUrl, reload, runDomM, setLocationHash, window)
import Domination.Capability.GenUuid (class GenUuid, genUuid)
import Domination.Capability.Log (class Log, error, log)
import Domination.Capability.Mailbox (class Mailbox, isDocumentVisible, requestMailbox, wallClock)
import Domination.Capability.Random (class Random, randomElement, randomIntBetween, shuffle)
import Domination.Capability.RoomStore (RoomStore)
import Domination.Capability.LearningStore (LearningStore)
import Domination.Capability.Storage (class LearningStorage, class Storage, databaseFault, keptRooms, lateFailures, learningFault, learningFound, load, openLearningStore, openRoomStore, save, writeLearning)
import Domination.Capability.Timer (class Timer, createTimer)
import Domination.Capability.WireCodec (class WireCodec, readWire, writeWire)
import Domination.Data.Backoff as Backoff
import Domination.Data.BugForm as BugForm
import Domination.Data.Card (CardSpec)
import Domination.Data.Chat (ChatEntry(..), chatLimits, emptyChat, record, recordPlay)
import Domination.Data.Game (Game)
import Domination.Data.Home (listed)
import Domination.Data.LogicalClock (Verdict(..), judge, savedBeforeVersions, senderVersion, tick, versionSender)
import Domination.Data.Notices (dismiss, notice, showing, summary)
import Domination.Data.Problem (Problem(..), headline, consequence, loadProblem, message, saveProblem)
import Domination.Data.StorageError (DatabaseFault, Fallback(..), LoadError, SaveError, printLoadError)
import Domination.Data.StorageInventory (Locator(..), WebStorage(..), discoveredEntries, item, removalPlan, storageSummary)
import Domination.Data.StorageKey (DeviceKey(..), RoomKey(..), StorageKey(..), undoStep)
import Domination.Data.Undo (UndoOutcome(..), recordSaveAttempt, undoOutcome)
import Domination.Data.Mailbox (Delivery(..), Dirty(..), PullOutcome(..), Settlement(..), Stamp(..), Status(..), Sync, deliveryStamp, initialSync, interpretDelivery, interpretPull, isClean, mailboxBackoff, mailboxRoomUrl, overtakes, ownChange, printRevisionTag, pullCursor, receiveFrame, senderStamp, settleDelivery, settlePull, stampSender, status)
import Domination.Data.Resync (Occasion(..), Reaction(..), clockAt, hiddenFor, initialMarks, reactions)
import Domination.Data.Resync as Resync
import Domination.Data.Retheme (Proposals, proposeRename, renameMapping)
import Domination.Data.Room (Admission(..), Header(..), Room(..), admission, channelName, generateRoomCode, headerSender, isGameRoom, parseHeader, printHeader)
import Domination.Data.Route (Arrival, Route(..), arrive, invitation, routeHash, routeRoom)
import Domination.Data.SavedGame (SavedGame, seatTaken)
import Domination.Env (env)
import Domination.UI.Chat as Chat
import Domination.UI.Css as Css
import Domination.UI.DomSlot (Area(..), DomSlot(..))
import Domination.Data.AI.Learning (gamesLearned, initialModel, study)
import Domination.Data.AI.Learning.Archive (lessonKey, lessonRecord, modelRecord, restore, settingsRecord, tuningChanges)
import Domination.Data.AI.Learning.Journal (entries, entry, lessonNumbered, nextSerial, record, serialOf, shorten) as Journal
import Domination.Data.AI.Learning.Preferences (lessonsKept, settings, smallestStored)
import Domination.Data.AI.Learning.Transfer (exported, imported)
import Domination.Data.AI.Learning.Tuning (defaultTuning, parameters, typed)
import Domination.Data.LearningRecord (noChanges)
import Domination.Data.AI.Learning.Episode (Report(..), describe)
import Domination.Data.AI.Learning.Checkpoint (Checkpoint(..))
import Domination.UI.Domination (GameQuery(..))
import Domination.UI.Domination as Domination
import Domination.UI.Domination.ActiveState (_playerIndex)
import Domination.UI.Domination.ActiveState as ActiveState
import Domination.UI.Domination.GameEvent (GameEvent(GameLearned, GameNotLearned, NewState, SaveCheckpoint, SaveGame, Undo))
import Domination.UI.Domination.GameEvent as GameEvent
import Domination.UI.Domination.ActiveState (ActiveState)
import Domination.UI.Home as Home
import Domination.UI.Icons as Icons
import Domination.UI.Settings as Settings
import Domination.UI.Storage as Storage
import Effect (Effect)
import Effect.Aff (Aff, launchAff_)
import Effect.Aff as Aff
import Effect.Class (class MonadEffect, liftEffect)
import Emojis (emojis)
import FFI as FFI
import Halogen (Component)
import Halogen as H
import Halogen.Aff as HA
import Halogen.HTML (HTML)
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Halogen.Query.Event (eventListener)
import Halogen.Query.HalogenM (HalogenM)
import Halogen.VDom.Driver (runUI)
import Message (RemoteMessage(..), WireEnvelope)
import Message as Message
import Web.Event.Event (EventType(..))
import Web.HTML.Event.BeforeUnloadEvent.EventTypes as ET
import Web.HTML.HTMLDocument as HTMLDocument
import Web.HTML.HTMLElement as HTMLElement
import Web.UIEvent.KeyboardEvent as KeyboardEvent
import Web.HTML.Window (document, toEventTarget)

remoteMessageTarget :: String
remoteMessageTarget = "remote-message-target"

mailboxTimeoutMs :: Int
mailboxTimeoutMs = 5000

caughtUpNotice :: String
caughtUpNotice = "(caught up: the game changed while you were away)"

notAppliedNotice :: String
notAppliedNotice = "(another move arrived first; yours was not applied)"

-- | The room's mailbox address, when async play is on: only in game rooms,
-- | and only with a mailbox URL.
mailboxTarget :: AppState -> Maybe String
mailboxTarget { room, mailboxUrl } = case room of
  GameRoom code | mailboxUrl /= "" -> Just $ mailboxRoomUrl mailboxUrl code
  _ -> Nothing

gameOf :: RemoteMessage -> Maybe Game
gameOf = case _ of
  GameMessage { state } -> Just state
  _ -> Nothing

main :: Effect Unit
main = launchAff_ $ do
  liftEffect $ DebugLog.install ClearGeneration.isCurrent
  liftEffect $ FFI.registerServiceWorker
  audioContext <- liftEffect $ runAudioM newAudioContext
  -- The room is read here, before the game starts, so no later load waits.
  arrival <- liftEffect $ arrive <$> runDomM locationHash
  roomStore <- openRoomStore $ routeRoom arrival.route
  learningStore <- openLearningStore
  HA.awaitLoad
  body <- HA.awaitBody
  void $ runUI (root roomStore learningStore arrival audioContext) unit body

root :: forall s query o. RoomStore -> LearningStore -> Arrival -> AudioContext -> Component query o s Aff
root roomStore learningStore arrival audioContext =
  H.hoist (runAppM $ env roomStore learningStore) (component arrival audioContext)

component
  :: forall m s query o
  . Storage m
  => LearningStorage m
  => Dom m
  => Log m
  => Random m
  => Clock m
  => GenUuid m
  => Broadcast WebSocketBroadcaster m
  => WireCodec m
  => Audio m
  => Timer m
  => Mailbox m
  => MonadAff m
  => Arrival
  -> AudioContext
  -> Component query o s m
component arrival audioContext =
  H.mkComponent { eval, initialState, render: render audioContext }
  where
  eval = H.mkEval H.defaultEval
    { handleAction = handleAction audioContext
    , initialize = Just Initialize
    , finalize = Just Finalize
    }
  initialState _ = arrived arrival newApp

render
  :: forall c m
  . Log m
  => Audio m
  => Storage m
  => Dom m
  => Random m
  => MonadAff m
  => AudioContext
  -> AppState
  -> HTML (Domination.Component GameQuery c m AppAction) AppAction
render audioContext state = HH.main
  [ HP.classes $ screenClasses state.route ]
  [ HH.div
    [ HP.id $ remoteMessageTarget
    , HE.handler (EventType "purescript") ReceiveRemoteMessage
    , HE.handler (EventType "disconnected") (const RelayLost)
    , HE.handler (EventType "reconnected") (const RelayRegained)
    ]
    []
  , if state.showMenu
    then Settings.render state
    else Settings.renderEmpty
  , renderHomeButton state.route
  , renderSettingsButton
  , renderHome state
  , HH.slot
      Domination._component
      (AreaSlot GameArea)
      (Domination.component state.dominationConfig audioContext)
      unit
      HandleGameEvent
  , Chat.render
    { sendEvent: SendMessage
    , onInput: Write _message
    , nothing: DoNothing
    , state
    }
  , renderMailboxStatus state
  , renderConnections state
  , renderProblem state
  ]

-- | The dialog for the first problem waiting, if any (Domination.Data.Notices).
renderProblem :: forall w. AppState -> HTML w AppAction
renderProblem { notices, problemLink } = maybe (HH.text "") dialog (showing notices)
  where
    dialog shown = HH.div
      [ HP.class_ Css.problemBackdrop ]
      [ HH.div
        [ HP.class_ Css.problemDialog
        , HP.id "problem-dialog"
        , HH.attr (H.AttrName "role") "alertdialog"
        , HH.attr (H.AttrName "aria-modal") "true"
        , HH.attr (H.AttrName "aria-labelledby") "problem-headline"
        , HH.attr (H.AttrName "aria-describedby") "problem-consequence"
        , HE.onKeyDown \event -> if KeyboardEvent.key event == "Escape" then DismissProblem else DoNothing
        ]
        [ HH.div
          [ HP.class_ Css.problemHeader ]
          [ HH.h2 [ HP.id "problem-headline" ] [ HH.text $ headline shown.problem ]
          , HH.button
            [ HP.class_ Css.problemClose
            , HH.attr (H.AttrName "aria-label") "Dismiss"
            , HE.onClick \_ -> DismissProblem
            ]
            [ HH.text "×" ]
          ]
        , HH.p [ HP.id "problem-consequence" ] [ HH.text $ consequence shown.problem ]
        , HH.pre [ HP.class_ Css.problemMessage ] [ HH.text $ message shown.problem ]
        , maybe (HH.text "") (HH.p [ HP.class_ Css.problemSummary ] <<< pure <<< HH.text) (summary shown)
        , HH.div
          [ HP.class_ Css.problemActions ]
          [ HH.a
            [ HP.class_ Css.bugFormLink
            , HP.href problemLink
            , HP.target "_blank"
            , HP.rel "noopener noreferrer"
            ]
            [ HH.text "Report bug on GitHub" ]
          , HH.button
            [ HP.class_ Css.copyLogButton
            , HE.onClick \_ -> CopyBugReport
            ]
            [ HH.text "Copy bug report" ]
          , HH.button
            [ HP.ref dismissProblemRef
            , HE.onClick \_ -> DismissProblem
            ]
            [ HH.text "Dismiss" ]
          ]
        ]
      ]

renderMailboxStatus :: forall w i. AppState -> HTML w i
renderMailboxStatus state = maybe (HH.text "") (const mark) (mailboxTarget state)
  where
    mark = case status { sync: state.mailbox.sync, unreachable: state.mailbox.unreachable } of
      Synced -> render' [] "☁ ✓"
        "Saved in the room mailbox: players who are away will get this game"
      Pending -> render' [] "☁ …" "Saving the game to the room mailbox"
      Offline -> render' [ Css.offline ] "☁ ✗"
        "The room mailbox is unreachable; retrying"
    render' classes text title = HH.i
      [ HP.classes $ [ Css.mailboxStatus ] <> classes, HP.title title ]
      [ HH.text text ]

renderConnections :: forall w i. AppState -> HTML w i
renderConnections { relayReachable, connectionCount }
  | relayReachable = HH.i
      [ HP.class_ Css.connections ]
      [ HH.text $ show connectionCount ]
  | otherwise = HH.i
      [ HP.classes [ Css.connections, Css.offline ]
      , HP.title "Offline: reconnecting to the server"
      ]
      [ HH.text "…" ]

-- | Home covers the game the page still holds: the game stays where it is
-- | on the page, and only stops being shown.
screenClasses :: Route -> Array H.ClassName
screenClasses = case _ of
  Home -> [ Css.atHome ]
  Into _ -> []

renderHome :: forall w. AppState -> HTML w AppAction
renderHome state = case state.route of
  Home -> Home.render state
  Into _ -> HH.text ""

renderHomeButton :: forall w i. Route -> HTML w i
renderHomeButton = case _ of
  Home -> HH.text ""
  Into _ -> HH.a
    [ HP.class_ Css.homeButton
    , HP.href $ routeHash Home
    , HP.title "Home"
    , HH.attr (H.AttrName "aria-label") "Home"
    ]
    [ Icons.home ]

renderSettingsButton :: forall w. HTML w AppAction
renderSettingsButton = HH.button
  [ HP.class_ Css.settingsButton
  , HH.attr (H.AttrName "aria-label") "Settings"
  , HE.onClick \_ -> ToggleMenu
  ]
  [ Icons.settings ]

type ChildComponents o r q1 o1 =
  ( "Domination" :: H.Slot GameQuery o DomSlot
  , "description" :: H.Slot q1 o1 DomSlot
  | r
  )

saveChat
  :: forall m r messages
  . Monad m
  => MonadState { messages :: messages, room :: Room | r } m
  => Storage m
  => EncodeJson messages
  => DecodeJson messages
  => Log m
  => m (Either SaveError Unit)
saveChat = do
  { messages, room } <- H.get
  result <- save (InRoom room Chat) messages
  log "saved chat messages"
  pure result


handleAction
  :: forall output m t1 r o1 q1
  . Audio m
  => Storage m
  => LearningStorage m
  => Log m
  => GenUuid m
  => Random m
  => Clock m
  => Broadcast WebSocketBroadcaster m
  => WireCodec m
  => Timer m
  => Dom m
  => Mailbox m
  => MonadAff m
  => AudioContext
  -> AppAction
  -> HalogenM AppState AppAction (ChildComponents t1 r o1 q1) output m Unit
handleAction audioContext = case _ of
  Initialize -> do
    log "Initialize"
    page <- toEventTarget <$> window
    H.subscribe' \_ ->
      eventListener
        (EventType DebugLog.problemEvent)
        page
        \event -> Just $ ProblemOccurred $ Unexpected { detail: FFI.detail event }
    -- Heard from the start, so that a link followed while the page is
    -- still starting leads somewhere.
    H.subscribe' \_ ->
      eventListener
        (EventType "hashchange")
        page
        \_ -> Just RouteChanged
    void $ H.subscribe <<< map SaveFailed =<< lateFailures
    eUuid <- load (OnDevice PlayerId)
    uuid <- case eUuid of
      Left e -> do
        log $ "Initialize: no existing uuid found, generating a new one."
          <> " error: " <> printLoadError e
        uuid <- genUuid
        save (OnDevice PlayerId) uuid >>= reportSaveFailure
        pure $ show uuid
      Right uuid -> pure uuid

    eUsername <- load (OnDevice Username)
    username <- case eUsername of
      Left e -> do
        log $ "Initialize: no existing username found, using default."
          <> " error: " <> printLoadError e
        emoji <- fromMaybe ":)" <$> randomElement emojis
        pure $ emoji <> "lurker" <> emoji
      Right u -> pure u

    { room, roomNotice } <- H.get
    inviteBaseUrl <- pageBaseUrl
    traverse_ (log <<< append "Initialize: ignoring invalid room link: ") roomNotice
    log $ "Initialize: room: " <> show room
    H.modify_ $ _inviteBaseUrl .~ inviteBaseUrl
    fault <- databaseFault
    H.modify_ _ { databaseFault = fault }
    traverse_ (reportProblem <<< GameDatabaseUnavailable) fault

    eKingdom <- load (OnDevice Kingdom)
    kingdom <- case eKingdom of
      Left e -> do
        log $ "Initialize: Failed to load kingdom. Falling back to default."
          <> "Error: " <> printLoadError e
        pure defaultKingdom
      Right k ->
        if length k == length defaultKingdom
        then pure $ upgradeSelection <$> k
        else pure defaultKingdom

    ePlayerIndex <- load (OnDevice PlayerIndex)
    nextPlayerIndex <- case ePlayerIndex of
      Left e -> do
        log $ "Initialize: Failed to load playerIndex. Falling back to default."
          <> "Error: " <> printLoadError e
        pure 0
      Right i -> pure i

    ePlayerCount <- load (OnDevice PlayerCount)
    nextPlayerCount <- case ePlayerCount of
      Left e -> do
        log $ "Initialize: Failed to load playerCount. Falling back to default."
          <> "Error: " <> printLoadError e
        pure 1
      Right i -> pure i

    eBotStrategies <- load (OnDevice BotStrategies)
    botStrategies <- case eBotStrategies of
      Left e -> do
        log $ "Initialize: Failed to load botStrategies. Falling back to default."
          <> "Error: " <> printLoadError e
        pure []
      Right s -> pure s

    eBotDelay <- load (OnDevice BotDelay)
    botDelay <- case eBotDelay of
      Left e -> do
        log $ "Initialize: Failed to load botDelay. Falling back to default."
          <> "Error: " <> printLoadError e
        pure 2000
      Right d -> pure $ clampBotDelay d

    eRenameProposals <- load (OnDevice RenameProposals)
    renameProposals <- case eRenameProposals of
      Left e -> do
        log $ "Initialize: no rename proposals found. Error: " <> printLoadError e
        pure Map.empty
      Right p -> pure p

    eMessages <- load (InRoom room Chat)
    messages <- case eMessages of
      Left e -> do
        log $ "Initialize: Failed to load messages. Error: " <> printLoadError e
        pure emptyChat
      Right m -> pure m

    log "Initialize: modify a bunch of stuff..."
    H.modify_ $ (_id .~ uuid)
      >>> (_username .~ username)
      >>> (_usernames %~ HashMap.insert uuid username)
      >>> (_dominationConfig <<< _kingdom .~ kingdom)
      >>> (_dominationConfig %~ \config -> normalizeRoster config
        { nextPlayerIndex = nextPlayerIndex
        , nextPlayerCount = nextPlayerCount
        , botStrategies = botStrategies
        })
      >>> (_dominationConfig <<< _botDelay .~ botDelay)
      >>> (_maybeAudioContext .~ Just audioContext)
      >>> (_messages .~ messages)
      >>> (_renameProposals .~ renameProposals)
    takeSeat
    log "Initialize: done modifying a bunch of stuff..."
    -- Rewrites a chat saved in the old format, which held a game per play.
    when (isRight eMessages) $ saveChat >>= reportSaveFailure

    eMailboxUrl <- load (OnDevice MailboxUrl)
    mailboxUrl <- either
      (const $ pure defaultMailboxUrl)
      pure
      eMailboxUrl
    eSync <- load (InRoom room MailboxSync)
    let (sync :: Sync) = either (const initialSync) identity eSync
    H.modify_ $ (_mailboxUrl .~ mailboxUrl) >>> (_mailbox %~ _ { sync = sync })

    kept <- restore <$> learningFound
    notKept <- learningFault
    when (isNothing kept.model)
      $ log "Initialize: no usable learning model, so the Learning Bot starts from its practice games."
    H.modify_ _ { learning { preferences = kept.preferences, journal = kept.journal, notKept = notKept } }
    unless (Array.null kept.outdated)
      $ writeLearning noChanges { deletes = kept.outdated } >>= reportSaveFailure
    useLearningModel $ fromMaybe initialModel kept.model
    useLearningTuning kept.tuning

    log "Initialize: load game..."
    restored <- restoreGame CurrentGame
    eVersion <- load (InRoom room GameVersion)
    let version = either (const $ savedBeforeVersions <<< _.i <$> restored) Just eVersion
    H.modify_ $ _mailbox %~ _ { outbox = toGameMessage <$> restored, version = version }
    when (isGameRoom room && isNothing restored) $ H.modify_
      $ (_showMenu .~ true) >>> (_settingsTab .~ GameSetupTab)
    resumeLearning
    configureBots
    log "Initialize: done loading game..."
    -- Read beside the rest of startup, which doesn't wait for it.
    void $ H.fork showHome

    eServerUrl <- load (OnDevice ServerUrl)
    serverUrl <- case eServerUrl of
      Left e -> do
        log $ "Initialize: no existing server URL found, using default."
          <> " error: " <> printLoadError e
        pure $ defaultServerUrl
      Right u -> pure u

    log $ "Initialize: server URL: " <> serverUrl
    H.modify_ (_serverUrl .~ serverUrl)

    startedAt <- wallClock
    H.modify_ _ { resync = initialMarks startedAt }

    maybeBroadcaster <- maybeCreateBroadcaster
      (channelName room) remoteMessageTarget serverUrl

    log $ "Initialize: broadcaster: " <> show maybeBroadcaster

    H.modify_ (_maybeBroadcaster .~ maybeBroadcaster)

    broadcaster <- H.gets _.maybeBroadcaster

    log $ "Initialize: broadcaster: " <> show broadcaster

    interval <- H.gets _.heartbeatInterval
    _ <- H.subscribe =<< createTimer { interval } HeartbeatTick

    w <- window
    H.subscribe' \_ ->
      eventListener
        ET.beforeunload
        (toEventTarget w)
        \_ -> Just Finalize

    H.subscribe' \_ ->
      eventListener
        (EventType "unload")
        (toEventTarget w)
        \_ -> Just Finalize

    H.subscribe' \_ ->
      eventListener
        (EventType "storage")
        (toEventTarget w)
        \_ -> Just StorageChanged

    H.subscribe' \_ ->
      eventListener
        (EventType "online")
        (toEventTarget w)
        \_ -> Just NetworkRegained

    doc <- liftEffect $ document w
    H.subscribe' \_ ->
      eventListener
        (EventType "visibilitychange")
        (HTMLDocument.toEventTarget doc)
        \_ -> Just VisibilityChanged

    log "Initialize completed"
    resync Started

  Finalize -> do
    clientId <- H.gets _.id
    timestamp <- now
    sendMessage $ LeaveMessage { clientId, timestamp }
    pure unit

  ToggleMenu -> do
    H.modify_ $ _showMenu %~ not
    void refreshDebugReport
    showHome

  WritePlayerIndex index -> updateRoster $ setPlayerIndex index

  WritePlayerCount count -> updateRoster $ setPlayerCount count

  RandomizeKingdom -> do
    { kingdom } <- H.gets _.dominationConfig
    shuffledKingdom <- shuffle kingdom
    let
      cardsToKeep = take 16 $ _.cardSpec <$> shuffledKingdom
      newKingdom = selectIfElement cardsToKeep <$> kingdom
    H.modify_ $ _dominationConfig <<< _kingdom .~ newKingdom
    save (OnDevice Kingdom) newKingdom >>= reportSaveFailure
    where
      selectIfElement :: Array CardSpec -> CardSpecSelection -> CardSpecSelection
      selectIfElement keepers { cardSpec } =
        { cardSpec, selected: cardSpec `elem` keepers }

  ChooseKingdom kingdom -> do
    save (OnDevice Kingdom) kingdom >>= reportSaveFailure
    H.modify_ $ _dominationConfig <<< _kingdom .~ kingdom

  ToggleLongGame ->
    H.modify_ $ _dominationConfig <<< _longGame %~ not

  AddBot strategy -> do
    updateRoster $ addBot strategy
    configureBots

  RemoveBot botIndex -> do
    updateRoster $ removeBot botIndex
    configureBots

  DoNothing -> pure unit

  WriteBotDelay delay -> do
    let botDelay = clampBotDelay delay
    H.modify_ $ _dominationConfig <<< _botDelay .~ botDelay
    save (OnDevice BotDelay) botDelay >>= reportSaveFailure
    configureBots

  AskToResetLearning -> H.modify_ _ { learning { confirmingReset = true } }

  CancelLearningReset -> H.modify_ _ { learning { confirmingReset = false } }

  ResetLearning -> do
    { journal, tuning } <- H.gets _.learning
    H.modify_ \st -> st
      { learning = (knowing initialModel)
          { tuning = tuning, preferences = st.learning.preferences, notKept = st.learning.notKept }
      }
    queryGame $ ForgetLearning { model: initialModel, tuning }
    writeLearning { puts: [ modelRecord initialModel ], deletes: lessonKey <<< Journal.serialOf <$> Journal.entries journal }
      >>= reportSaveFailure

  ShowLearning -> showLearning

  OpenLesson serial -> H.modify_ _ { learning { opened = serial } }

  SortModel sort -> H.modify_ _ { learning { sort = sort } }

  FilterModel text -> H.modify_ _ { learning { filter = text } }

  TypeLearningSetting name text -> do
    learning <- H.gets _.learning
    for_ (Array.find ((_ == name) <<< _.name) settings) \setting ->
      case setting.typed text learning.preferences of
        Left reason -> H.modify_ _ { learning { refused = Map.insert name { text, reason } learning.refused } }
        Right preferences -> do
          let shortened = Journal.shorten (lessonsKept preferences) learning.journal
          H.modify_ _
            { learning
              { preferences = preferences
              , journal = shortened.journal
              , refused = Map.delete name learning.refused
              }
            }
          writeLearning { puts: [ settingsRecord preferences ], deletes: lessonKey <$> shortened.dropped }
            >>= reportSaveFailure

  TypeTuning name text -> do
    { tuning, tuningRefused } <- H.gets _.learning
    for_ (Array.find ((_ == name) <<< _.name) parameters) \parameter ->
      case typed parameter text tuning of
        Left reason -> H.modify_ _ { learning { tuningRefused = Map.insert name { text, reason } tuningRefused } }
        Right changed -> do
          H.modify_ _ { learning { tuningRefused = Map.delete name tuningRefused } }
          keepTuning changed

  RestoreDefaultTuning -> do
    H.modify_ _ { learning { tuningRefused = Map.empty } }
    keepTuning defaultTuning

  CopyLearning -> do
    { model, tuning } <- H.gets _.learning
    liftEffect $ FFI.copyToClipboard $ exported { model, tuning }
    H.modify_ _ { learning { transfer { told = Copied } } }

  WritePastedLearning pasted -> H.modify_ _ { learning { transfer = { pasted, told: NothingYet } } }

  ImportLearning -> do
    { pasted } <- H.gets _.learning.transfer
    case imported pasted of
      Left reason -> H.modify_ _ { learning { transfer { told = ImportRefused reason } } }
      Right { model, tuning } -> do
        H.modify_ _
          { learning
            { model = model
            , tuning = tuning
            , confirmingReset = false
            , tuningRefused = Map.empty
            , transfer = { pasted: "", told: Imported }
            }
          }
        queryGame $ ForgetLearning { model, tuning }
        let changes = tuningChanges tuning
        writeLearning changes { puts = [ modelRecord model ] <> changes.puts } >>= reportSaveFailure

  SwitchSettingsTab tab -> do
    H.modify_ $ (_settingsTab .~ tab) >>> _ { learning { confirmingReset = false, transfer { told = NothingYet } } }
    void refreshDebugReport
    when (tab == StorageTab) refreshStorage

  CopyBugReport -> do
    { text } <- refreshDebugReport
    liftEffect $ FFI.copyToClipboard text

  ClearDebugLog -> do
    liftEffect DebugLog.clear
    void refreshDebugReport

  RefreshStorage -> refreshStorage

  StorageChanged -> do
    current <- liftEffect ClearGeneration.isCurrent
    { settingsTab, showMenu } <- H.get
    if not current then reload
    else when (showMenu && settingsTab == StorageTab) refreshStorage

  SaveFailed saveError -> reportSaveFailure $ Left saveError

  AskToRemove selection -> modifyStoragePanel _ { confirming = Just selection, outcomes = [] }

  CancelRemoval -> modifyStoragePanel _ { confirming = Nothing }

  ConfirmRemoval selection -> do
    { storagePanel, room } <- H.get
    for_ storagePanel.snapshot \{ discovery, scope } -> do
      let
        ctx = Storage.context room scope
        plan = removalPlan ctx (item ctx <$> discoveredEntries discovery) selection
        advanceGeneration = liftEffect $ when plan.advancesGeneration $ void ClearGeneration.advance
      advanceGeneration
      liftEffect $ traverse_ DebugLog.forget $ Array.mapMaybe (localKeyName <<< _.locator) plan.items
      outcomes <- liftAff $ StorageInspector.remove $ _.locator <$> plan.items
      advanceGeneration
      if plan.reloadsThisPage then reload else do
        liftEffect ClearGeneration.adopt
        modifyStoragePanel _ { confirming = Nothing, shown = Nothing, outcomes = outcomes }
        refreshStorage

  ShowStoredValue locator -> do
    value <- liftAff $ StorageInspector.readValue locator
    modifyStoragePanel _ { shown = Just { locator, text: maybe "(gone)" (String.take shownValueLength) value } }

  HideStoredValue -> modifyStoragePanel _ { shown = Nothing }

  CopyStoredValue locator ->
    liftAff (StorageInspector.readValue locator) >>= traverse_ (liftEffect <<< FFI.copyToClipboard)

  CreateRoom -> generateRoomCode >>= maybe
    (reportProblem RoomNotCreated)
    (follow <<< Into <<< GameRoom)

  LeaveRoom -> follow Home

  RouteChanged -> do
    current <- H.gets _.route
    arrival <- arrive <$> locationHash
    log $ "RouteChanged: " <> show current <> " -> " <> show arrival.route
    if routeRoom arrival.route /= routeRoom current
    then reload
    else do
      H.modify_ $ arrived arrival
      showHome

  CopyInviteLink room -> do
    inviteBaseUrl <- H.gets _.inviteBaseUrl
    liftEffect $ FFI.copyToClipboard $ inviteBaseUrl <> routeHash (Into room)
    H.modify_ _ { home { copied = Just room } }

  WriteInvite invite -> H.modify_ _ { home { invite = invite, inviteRefused = false } }

  AcceptInvite -> H.gets (invitation <<< _.home.invite) >>= maybe
    (H.modify_ _ { home { inviteRefused = true } })
    \room -> do
      H.modify_ _ { home { invite = "" } }
      follow $ Into room

  ProposeRename target text -> do
    { renameProposals } <- H.modify $ _renameProposals %~ proposeRename target text
    save (OnDevice RenameProposals) renameProposals >>= reportSaveFailure

  CopyRenameMapping -> do
    proposals <- H.gets _.renameProposals
    liftEffect $ FFI.copyToClipboard $ renameMapping proposals

  ClearRenameProposals -> do
    H.modify_ $ _renameProposals .~ Map.empty
    save (OnDevice RenameProposals) (Map.empty :: Proposals) >>= reportSaveFailure

  StartNewGame -> do
    config <- H.gets _.dominationConfig
    queryGame $ StartNewGameRequest config
    H.modify_ $ _showMenu .~ false
    showGame

  LoadGameRequest -> do
    loadGame CurrentGame
    H.modify_ $ _showMenu .~ false
    showGame

  WriteServerUrl serverUrl -> do
    save (OnDevice ServerUrl) serverUrl >>= reportSaveFailure
    log $ "saving server URL: " <> serverUrl
    H.modify_ $ set _serverUrl serverUrl

  WriteMailboxUrl mailboxUrl -> do
    save (OnDevice MailboxUrl) mailboxUrl >>= reportSaveFailure
    H.modify_ $ _mailboxUrl .~ mailboxUrl

  DeliverMailbox -> deliverMailbox

  MailboxRetryDue -> do
    modifySession _ { retryScheduled = false }
    resync RetryDue

  VisibilityChanged -> do
    visible <- isDocumentVisible
    at <- wallClock
    marks <- H.gets _.resync
    if visible
    then do
      H.modify_ _ { resync = Resync.shown marks }
      resync $ Shown $ hiddenFor at marks
      showHome
    else H.modify_ _ { resync = Resync.hidden at marks }

  NetworkRegained -> resync NetworkBack

  WriteUsername username -> do
    { id } <- H.get
    save (OnDevice Username) username >>= reportSaveFailure
    H.modify_ $ set _username username
      <<< over _usernames (HashMap.insert id username)
    sendMessage $ UsernameMessage { username, id }

  Write lens value -> H.modify_ $ set lens value
  SendMessage -> sendChatMessage

  ReceiveRemoteMessage customEvent -> do
    heardAt <- wallClock
    H.modify_ \st -> st { resync = Resync.heard heardAt st.resync }
    let detail = FFI.detail customEvent
    room <- H.gets _.room
    (eHeader :: Either String String) <- readWire detail
    case admission room <$> eHeader of
      Left e -> error $ "problem receiving message header: " <> e
      Right (ForeignRoom senderRoom) ->
        log $ "dropped message for " <> show senderRoom
      Right (Unsupported headerError) ->
        log $ "dropped message with unsupported header: " <> show headerError
      Right Admit -> do
        (eWireEnvelope :: Either String WireEnvelope) <- readWire detail
        case rmap (review Message._toWire) <$> eWireEnvelope of
          Left e -> reportProblem $ MoveNotReceived { detail: e }
          Right (Tuple header msg) -> receiveMessage header msg
  HandleGameEvent gameEvent -> case gameEvent of
    NewState activeState playMade -> do
      case playMade of
        Just x -> H.modify_ $ _messages %~ recordPlay x
        Nothing -> pure unit
      queryGame $ LoadActiveState activeState
      saveGame activeState
      publishGame $ GameMessage
        { state: activeState.state
        , i: activeState.i
        , playMade
        }
    SaveGame activeState -> saveGame activeState
    Undo { i } -> undo i
    GameEvent.ProblemOccurred problem -> reportProblem problem
    GameLearned lesson -> do
      { model: before, tuning, preferences, journal } <- H.gets _.learning
      Aff.Milliseconds learnedAt <- wallClock
      let
        studied = study tuning lesson before
        kept = Journal.entry (smallestStored preferences) { serial: Journal.nextSerial journal, learnedAt } before studied
        recorded = Journal.record (lessonsKept preferences) kept journal
        stillKept = isJust $ Journal.lessonNumbered (Journal.serialOf kept) recorded.journal
      H.modify_ _ { learning { journal = recorded.journal, opened = Nothing } }
      useLearningModel studied.model
      -- The game goes on whether or not the lesson could be saved.
      writeLearning
        { puts: [ modelRecord studied.model ] <> (if stillKept then [ lessonRecord kept ] else [])
        , deletes: lessonKey <$> recorded.dropped
        }
        >>= reportSaveFailure
      tellOfLastGame Counted
    GameEvent.LessonRequested -> showLearning
    GameNotLearned gap -> tellOfLastGame $ NotCounted gap
    -- The game goes on whether or not the checkpoint could be saved.
    SaveCheckpoint saved -> do
      room <- H.gets _.room
      save (InRoom room LearnerCheckpoint) saved >>= reportSaveFailure
  ProblemOccurred problem -> reportProblem problem
  DismissProblem -> do
    H.modify_ \st -> st { notices = dismiss st.notices }
    showProblem
  HeartbeatTick -> do
    { id: clientId, relayReachable, resync: marks } <- H.get
    timestamp <- now
    when relayReachable $
      sendMessage $ HeartbeatMessage { clientId, timestamp }
    visible <- isDocumentVisible
    at <- wallClock
    resync $ Ticked $ clockAt at { visible, relayOpen: relayReachable } marks
  RelayLost -> do
    log "RelayLost: queueing messages until the server is back"
    H.modify_ $ _relayReachable .~ false
  RelayRegained -> do
    log "RelayRegained: announcing ourselves again"
    H.modify_ $ _relayReachable .~ true
    resync RelayBack
  where
    -- When to look again for the room's latest game: Domination.Data.Resync.
    resync occasion = traverse_ react (reactions occasion)
    react = case _ of
      Announce -> do
        { id: clientId, username } <- H.get
        timestamp <- now
        sendMessage $ JoinMessage { clientId, timestamp }
        sendMessage $ UsernameMessage { username, id: clientId }
      OfferGame -> offerGame
      PullMailbox -> pullMailbox
      ReopenRelay -> do
        at <- wallClock
        H.modify_ \st -> st { resync = Resync.reopened at st.resync }
        log "Resync: reopening the relay socket"
        H.gets _.maybeBroadcaster >>= traverse_ reopen
    receiveMessage header msg = case msg of
        UsernameMessage { username, id } -> do
          log $ "username incoming: " <> username
          H.modify_ $ over _usernames
            $ HashMap.insert id username
        ChatMessage { username: sender, message, chatNumber } -> do
          H.modify_ $ _messages %~ record (Said { sender, text: message, chatNumber })
          saveChat >>= reportSaveFailure
          if message == "PING"
            then do
              H.modify_ $ _message .~ "PONG"
              sendChatMessage
            else pure unit
        GameMessage _ -> receiveGameFrame header msg
        PlayMadeMessage _ ->
          error "PlayMadeMessage should not be called"
        JoinMessage { clientId } -> do
          timestamp <- now
          let clientInfo = { timestamp, clientId }
          H.modify_ $ _connectedClients %~ HashMap.insert clientId clientInfo
          -- After updating connected clients, broadcast the new count
          clients <- H.gets _.connectedClients
          let count = HashMap.size clients
          H.modify_ $ _connectionCount .~ count
          log $ "Client joined: " <> clientId <> ", total clients: " <> show count
          resync PeerJoined
        LeaveMessage { clientId } -> do
          H.modify_ $ _connectedClients %~ HashMap.delete clientId
          -- After removing client, broadcast the new count
          clients <- H.gets _.connectedClients
          let count = HashMap.size clients
          H.modify_ $ _connectionCount .~ count
          log $ "Client left: " <> clientId <> ", total clients: " <> show count
        HeartbeatMessage { clientId } -> do
          timestamp <- now
          -- First get current state
          clients <- H.gets _.connectedClients
          let originalClientCount = HashMap.size clients
          timeout <- H.gets _.heartbeatTimeout

          -- Clean up stale clients first
          let activeClients = HashMap.filter (\info -> not $ (timestamp - info.timestamp) > timeout) clients
          let activeClientCount = HashMap.size activeClients

          -- Update the current client's heartbeat
          let updatedClients = HashMap.insert
                clientId
                { timestamp, clientId }
                activeClients
          let updatedClientCount = HashMap.size updatedClients

          -- Update state with clean list including current client
          H.modify_ $ _connectedClients .~ updatedClients
          H.modify_ $ _connectionCount .~ updatedClientCount

          { username, id } <- H.get
          sendMessage (UsernameMessage { username, id })

          log $ "Heartbeat from clientId(" <> clientId <> ")"
            <> "; Clients before cleanup: " <> show originalClientCount
            <> "; Clients after cleanup: " <> show activeClientCount
            <> "; Clients after new heartbeat: " <> show updatedClientCount
    loadGame key = restoreGame key >>= traverse_ shareGame
    restoreGame key = do
      room <- H.gets _.room
      loaded <- load $ InRoom room key
      case loaded of
        Left e -> do
          maybe (log $ printLoadError e) reportProblem (loadProblem e)
          pure Nothing
        Right activeState -> Just <$> applySaved activeState
    applySaved activeState = do
      { nextPlayerIndex } <- H.gets _.dominationConfig
      queryGame $ LoadActiveState
        $ ActiveState.upgrade
        $ (_playerIndex .~ nextPlayerIndex)
        $ activeState
      pure activeState
    -- Undo: Domination.Data.Undo tells refusals from faults.
    undo i = do
      { room, failedSaves } <- H.get
      (loaded :: Either LoadError ActiveState) <- load
        $ InRoom room $ undoStep (i - 1)
      case undoOutcome { i, failedSaves } loaded of
        Restore saved -> do
          restored <- applySaved saved
          saveGame restored
          shareGame restored
        NothingToUndo -> log "Refused: Undo: there is no earlier step"
        OutsideHistory -> log $ "Refused: Undo: step " <> show (i - 1)
          <> " is not in this device's history"
        HistoryLost step -> reportProblem $ UndoHistoryLost { step }
        HistoryUnreadable e -> maybe (log $ printLoadError e) reportProblem (loadProblem e)
    shareGame = publishGame <<< toGameMessage
    saveGame activeState = do
      room <- H.gets _.room
      historySave <- save (InRoom room $ undoStep activeState.i) activeState
      H.modify_ \st -> st { failedSaves = recordSaveAttempt activeState.i historySave st.failedSaves }
      reportSaveFailure historySave
      save (InRoom room CurrentGame) activeState >>= reportSaveFailure
      whenM atHome readSavedGame
    queryGame state = do
      _ <- H.query
        Domination._component
        (AreaSlot GameArea)
        (state unit)
      pure unit
    sendChatMessage = do
      { id, message, chatNumber: oldChatNumber } <- H.get
      let
        chatNumber = oldChatNumber + 1
        text = String.take chatLimits.maxTextChars message
        chat = ChatMessage { username: id, message: text, chatNumber }
      H.modify_
        $ (_message .~ "")
        <<< (_messages %~ record (Said { sender: id, text, chatNumber }))
        <<< (_chatNumber .~ chatNumber)
      saveChat >>= reportSaveFailure
      sendMessage chat
    reportSaveFailure = either (maybe reload reportProblem <<< saveProblem) pure
    modifyStoragePanel change = H.modify_ \st -> st { storagePanel = change st.storagePanel }
    refreshStorage = do
      discovery <- liftAff StorageInspector.discover
      scope <- liftEffect StorageInspector.serviceWorkerScope
      online <- liftEffect StorageInspector.isOnline
      modifyStoragePanel _ { snapshot = Just { discovery, scope, online } }
    updateRoster changeRoster = do
      H.modify_ $ _dominationConfig %~ changeRoster
      { room, dominationConfig: { nextPlayerIndex, nextPlayerCount, botStrategies } } <- H.get
      save (OnDevice PlayerIndex) nextPlayerIndex >>= reportSaveFailure
      save (OnDevice PlayerCount) nextPlayerCount >>= reportSaveFailure
      save (OnDevice BotStrategies) botStrategies >>= reportSaveFailure
      save (InRoom room Seat) nextPlayerIndex >>= reportSaveFailure
    -- A room keeps the seat this device takes in it, so that each of the
    -- games Home leads to is shown from its own seat: the seat chosen
    -- there, or else the seat of its saved game, or else the seat last
    -- chosen anywhere. A game room this device has sat down in is listed
    -- at Home, whether or not its game has begun.
    takeSeat = do
      room <- H.gets _.room
      chosen <- hush <$> load (InRoom room Seat)
      (game :: Maybe SavedGame) <- hush <$> load (InRoom room CurrentGame)
      traverse_ (\seat -> H.modify_ $ _dominationConfig %~ setPlayerIndex seat) $ seatTaken { chosen, game }
      seat <- H.gets _.dominationConfig.nextPlayerIndex
      when (chosen /= Just seat) $ save (InRoom room Seat) seat >>= reportSaveFailure
    follow = setLocationHash <<< routeHash
    atHome = H.gets $ eq Home <<< _.route
    -- A game started or loaded from Home is shown, in the room it is in.
    showGame = whenM atHome $ follow <<< Into =<< H.gets _.room
    -- Home is read again each time it comes into view: other pages save
    -- rooms too.
    showHome = whenM (H.gets \st -> st.route == Home && not st.showMenu) do
      readSavedGame
      readAt <- wallClock
      games <- liftAff $ listed <$> keptRooms
      H.modify_ _ { home { games = games, readAt = readAt, copied = Nothing } }
    readSavedGame = do
      room <- H.gets _.room
      here <- hush <$> load (InRoom room CurrentGame)
      H.modify_ _ { home { here = here } }
    configureBots = do
      { botStrategies, botDelay } <- H.gets _.dominationConfig
      queryGame $ ConfigureBots { botStrategies, botDelay }
    useLearningModel model = do
      H.modify_ _ { learning { model = model } }
      queryGame $ UseLearningModel model
    useLearningTuning tuning = do
      H.modify_ _ { learning { tuning = tuning } }
      queryGame $ UseLearningTuning tuning
    keepTuning tuning = do
      useLearningTuning tuning
      writeLearning (tuningChanges tuning) >>= reportSaveFailure
    -- Taken up once the Learning Bot is seated at the restored game.
    resumeLearning = do
      room <- H.gets _.room
      loaded <- load $ InRoom room LearnerCheckpoint
      saved <- case loaded of
        Left e -> do
          log $ "Initialize: no usable learning checkpoint. " <> printLoadError e
          pure Idle
        Right saved -> pure saved
      queryGame $ ResumeLearning saved
    showLearning = H.modify_
      $ (_showMenu .~ true) >>> (_settingsTab .~ LearningTab) >>> _ { learning { opened = Nothing } }
    -- Said in the game log too, where it stays once the next game begins.
    tellOfLastGame report = do
      H.modify_ _ { learning { lastGame = Just report } }
      games <- H.gets $ gamesLearned <<< _.learning.model
      notify $ describe report <> " Games learned on this device: " <> show games <> "."
    -- Async play: the room mailbox (design §6.4). The decisions live in
    -- Domination.Data.Mailbox; these helpers perform them.
    modifySession :: (MailboxSession -> MailboxSession) -> _
    modifySession f = H.modify_ $ _mailbox %~ f
    setSync sync = do
      modifySession _ { sync = sync }
      room <- H.gets _.room
      save (InRoom room MailboxSync) sync >>= reportSaveFailure
    markReachable = modifySession _ { failures = 0, unreachable = false }
    notify message = do
      H.modify_ $ _messages %~ record (Notice { text: message })
      saveChat >>= reportSaveFailure
    applyGame msg = case msg of
      GameMessage { i, state, playMade } -> do
        firstGame <- H.gets \st -> isGameRoom st.room && isNothing st.mailbox.outbox
        -- A room opened without a saved game shows game setup, and the game
        -- view still has its default seat; the first game to arrive takes
        -- the seat chosen in setup, as a restored game does.
        when firstGame do
          { nextPlayerIndex } <- H.gets _.dominationConfig
          queryGame $ LoadActiveState
            { i, state, playerIndex: nextPlayerIndex
            , playerCount: Foldable.length state.players, showSupply: true
            }
          H.modify_ $ _showMenu .~ false
        queryGame $ ReceiveGame { i, state }
        traverse_ (\x -> H.modify_ $ _messages %~ recordPlay x) playMade
        modifySession \session -> session
          { outbox = Just msg, adoptions = session.adoptions + 1 }
      _ -> pure unit
    differsFromOurs msg = do
      outbox <- H.gets _.mailbox.outbox
      pure $ (outbox >>= gameOf) /= gameOf msg
    -- Own changes go to the mailbox first and are broadcast once committed.
    -- Without a mailbox they are broadcast at once, versioned.
    publishGame msg = do
      enabled <- H.gets $ isJust <<< mailboxTarget
      modifySession \session -> session
        { outbox = Just msg, moves = session.moves + 1 }
      if enabled
      then do
        setSync <<< ownChange =<< H.gets _.mailbox.sync
        deliverMailbox
      else do
        { id, mailbox: { version } } <- H.get
        setVersion $ tick id version
        offerGame
    setVersion version = do
      modifySession _ { version = Just version }
      room <- H.gets _.room
      save (InRoom room GameVersion) version >>= reportSaveFailure
    -- Without a mailbox, the newest version wins (Domination.Data.LogicalClock):
    -- whoever joins and whoever sees them join offer their games, and each
    -- side takes only a game ahead of its own.
    offerGame = do
      enabled <- H.gets $ isJust <<< mailboxTarget
      { outbox, version } <- H.gets _.mailbox
      unless enabled $ traverse_ identity
        $ broadcastVersioned <$> version <*> outbox
    broadcastVersioned version msg = encodeEnvelope (versionSender version) msg
      >>= either reportNotSent broadcastWire
    receiveGameFrame header msg = do
      enabled <- H.gets $ isJust <<< mailboxTarget
      previous <- H.gets _.mailbox.sync
      let sender = either (const Nothing) (Just <<< headerSender) (parseHeader header)
      let stamp = senderStamp =<< sender
      if enabled then receiveStamped header msg previous stamp
      else do
        { id, mailbox: { version } } <- H.get
        case judge id version (senderVersion =<< sender) of
          TakeTheirs next -> do
            applyGame msg
            setVersion next
          SendOurs -> do
            log $ "Clock: answered a game behind ours " <> header
            offerGame
          AlreadyHave -> log $ "Clock: ignored the game we already have " <> header
    receiveStamped header msg previous stamp =
      case receiveFrame stamp previous of
        Nothing -> log $ "Mailbox: ignored an overtaken game frame " <> header
        Just next -> do
          differs <- differsFromOurs msg
          applyGame msg
          setSync next
          when (differs && overtakes previous next) $ notify notAppliedNotice
          unless (isClean next) deliverMailbox
    adoptEnvelope envelope = do
      room <- H.gets _.room
      (eHeader :: Either String String) <- readWire envelope
      case admission room <$> eHeader of
        Right Admit -> do
          (eWireEnvelope :: Either String WireEnvelope) <- readWire envelope
          case rmap (review Message._toWire) <$> eWireEnvelope of
            Right (Tuple _ msg@(GameMessage _)) -> do
              applyGame msg
              pure $ Just msg
            Right _ -> unreadable "the room mailbox held something other than a game"
            Left e -> unreadable $ "could not decode the stored game: " <> e
        other -> unreadable $ "stored game not admitted: " <> show other
      where
        unreadable detail = do
          reportProblem $ MailboxGameUnreadable { detail }
          pure Nothing
    broadcastGame stamp msg = encodeEnvelope (stampSender stamp) msg
      >>= either reportNotSent broadcastWire
    pullMailbox = do
      pulledAt <- wallClock
      H.modify_ \st -> st { resync = Resync.pulled pulledAt st.resync }
      state <- H.get
      let session = state.mailbox
      case mailboxTarget state of
        Nothing -> pure unit
        Just url
          | not (isClean session.sync) -> deliverMailbox
          | session.inFlight -> pure unit
          | otherwise -> do
              modifySession _ { inFlight = true }
              response <- requestMailbox
                { method: "GET"
                , url
                , ifMatch: Nothing
                , ifNoneMatch: pullCursor session.sync
                , body: Nothing
                , timeoutMs: mailboxTimeoutMs
                }
              modifySession _ { inFlight = false }
              after <- H.gets _.mailbox
              let pulled = interpretPull response
              log $ "Mailbox: GET " <> url <> " -> " <> show pulled
              if not (isClean after.sync)
              then deliverMailbox
              else case settlePull (isJust after.outbox) after.sync pulled of
                UpToDate -> markReachable
                CatchUp { sync, envelope } -> do
                  markReachable
                  adopted <- adoptEnvelope envelope
                  when (isJust adopted) do
                    setSync sync
                    notify caughtUpNotice
                Upload sync -> do
                  markReachable
                  setSync sync
                  deliverMailbox
                PullRetry e -> do
                  log $ "Mailbox: " <> e
                  modifySession _ { unreachable = true }
                  scheduleRetry
    deliverMailbox = do
      state <- H.get
      let session = state.mailbox
      case mailboxTarget state, session.outbox of
        Just url, Just outbox
          | not session.inFlight && not (isClean session.sync) -> do
              eEnvelope <- encodeEnvelope (stampSender $ deliveryStamp session.sync) outbox
              case eEnvelope of
                Left e -> reportNotSent e
                Right envelope -> do
                  let
                    -- While the mailbox is known to be down, live play does
                    -- not wait for it.
                    broadcastFirst = session.unreachable && session.sync.dirty == Moved
                    sent =
                      { base: session.sync.confirmed
                      , envelope
                      , moves: session.moves
                      , adoptions: session.adoptions
                      }
                  when broadcastFirst $ broadcastGame (Tentative sent.base) outbox
                  modifySession _ { inFlight = true }
                  response <- requestMailbox
                    { method: "PUT"
                    , url
                    , ifMatch: Just $ printRevisionTag sent.base
                    , ifNoneMatch: Nothing
                    , body: Just envelope
                    , timeoutMs: mailboxTimeoutMs
                    }
                  modifySession _ { inFlight = false }
                  after <- H.gets _.mailbox
                  let delivery = interpretDelivery response
                  log $ "Mailbox: PUT " <> url <> " -> " <> show delivery
                  mine <- case delivery, after.outbox of
                    Conflict r _, Just game ->
                      hush <$> encodeEnvelope (stampSender $ Committed r) game
                    _, _ -> pure Nothing
                  settleDelivered broadcastFirst
                    $ settleDelivery sent
                      { moves: after.moves, adoptions: after.adoptions }
                      mine
                      after.sync
                      delivery
        _, _ -> pure unit
    settleDelivered alreadyBroadcast = case _ of
      Stale -> do
        markReachable
        continueDelivery
      Accepted { sync, broadcast: envelope, replay, notApplied } -> do
        markReachable
        when replay $ void $ adoptEnvelope envelope
        setSync sync
        broadcastWire envelope
        when notApplied $ notify notAppliedNotice
        continueDelivery
      Adopt { sync, envelope, notApplied } -> do
        markReachable
        previous <- H.gets _.mailbox.outbox
        adopted <- adoptEnvelope envelope
        setSync sync
        when (notApplied && (previous >>= gameOf) /= (adopted >>= gameOf))
          $ notify notAppliedNotice
        continueDelivery
      Redeliver sync -> do
        markReachable
        setSync sync
        continueDelivery
      Retry { sync, broadcastTentative } -> do
        setSync sync
        modifySession _ { unreachable = true }
        when (broadcastTentative && not alreadyBroadcast)
          $ traverse_ (broadcastGame $ Tentative sync.confirmed)
          =<< H.gets _.mailbox.outbox
        scheduleRetry
    continueDelivery = do
      clean <- H.gets $ isClean <<< _.mailbox.sync
      unless clean deliverMailbox
    scheduleRetry = do
      session <- H.gets _.mailbox
      unless session.retryScheduled do
        let failures = session.failures + 1
        modifySession _ { retryScheduled = true, failures = failures }
        sample <- (_ / 1000.0) <<< toNumber <$> randomIntBetween 0 1000
        let wait = Backoff.delay mailboxBackoff failures sample
        log $ "Mailbox: unreachable; retrying in " <> show wait
        void $ H.fork do
          liftAff $ Aff.delay wait
          handleAction audioContext MailboxRetryDue
    refreshDebugReport = do
      report <- liftEffect <<< DebugLog.currentReport =<< liftEffect <<< storageFacts =<< H.get
      let debugReport = { text: DebugLog.renderReport report, bugFormUrl: BugForm.bugFormUrl report }
      H.modify_ $ _debugReport .~ debugReport
      pure debugReport

sendMessage
  :: forall t1 r o1 q1 output m
  . Log m
  => Broadcast WebSocketBroadcaster m
  => WireCodec m
  => MonadEffect m
  => RemoteMessage
  -> HalogenM AppState AppAction (ChildComponents t1 r o1 q1) output m Unit
sendMessage message = encodeEnvelope identity message >>= either reportNotSent broadcastWire

reportNotSent
  :: forall t1 r o1 q1 output m
  . Log m
  => MonadEffect m
  => String
  -> HalogenM AppState AppAction (ChildComponents t1 r o1 q1) output m Unit
reportNotSent detail = reportProblem $ MoveNotSent { detail }

-- | Logs a fault and queues it for the problem dialog
-- | (Domination.Data.Notices).
reportProblem
  :: forall t1 r o1 q1 output m
  . Log m
  => MonadEffect m
  => Problem
  -> HalogenM AppState AppAction (ChildComponents t1 r o1 q1) output m Unit
reportProblem problem = do
  error $ message problem
  before <- H.gets shownProblem
  after <- shownProblem <$> H.modify \st -> st { notices = notice problem st.notices }
  when (after /= before) showProblem
  where
    shownProblem = map _.problem <<< showing <<< _.notices

-- | Points the dialog's bug-report link at the shown problem and moves focus
-- | to the dialog, so keyboard and screen reader users meet it at once.
showProblem
  :: forall t1 r o1 q1 output m
  . MonadEffect m
  => HalogenM AppState AppAction (ChildComponents t1 r o1 q1) output m Unit
showProblem = H.gets (showing <<< _.notices) >>= traverse_ \{ problem } -> do
  report <- liftEffect <<< DebugLog.currentReport =<< liftEffect <<< storageFacts =<< H.get
  H.modify_ _ { problemLink = BugForm.problemFormUrl problem report }
  H.getHTMLElementRef dismissProblemRef >>= traverse_ (liftEffect <<< HTMLElement.focus)

-- | The bug report's lines about storage: localStorage's sizes by category
-- | only, and whether room state is in the game database.
storageFacts :: forall r. { room :: Room, databaseFault :: Maybe DatabaseFault | r } -> Effect (Array DebugLog.Fact)
storageFacts { room, databaseFault: fault } = do
  scope <- StorageInspector.serviceWorkerScope
  entries <- StorageInspector.localStorageEntries
  pure
    [ { label: "Storage", value: storageSummary (Storage.context room scope) entries }
    , { label: "Game database", value: maybe "in use" unavailable fault }
    ]
  where
    unavailable { detail, fallback } = "unavailable (" <> detail <> "); " <> case fallback of
      ToLocalStorage -> "rooms are kept in local storage"
      ToMemory -> "this page's room is not saved"

-- | How much of a stored value Show displays; Copy copies all of it.
shownValueLength :: Int
shownValueLength = 2000

localKeyName :: Locator -> Maybe String
localKeyName = case _ of
  WebStorageKey Local name -> Just name
  _ -> Nothing

dismissProblemRef :: H.RefLabel
dismissProblemRef = H.RefLabel "dismiss-problem"

toGameMessage :: forall r. { state :: Game, i :: Int | r } -> RemoteMessage
toGameMessage { state, i } = GameMessage { state, i, playMade: Nothing }

-- | Game envelopes carry a mailbox stamp or a version after the sender id
-- | (§6.4.3); `decorate` adds it.
encodeEnvelope
  :: forall t1 r o1 q1 output m
  . WireCodec m
  => (String -> String)
  -> RemoteMessage
  -> HalogenM AppState AppAction (ChildComponents t1 r o1 q1) output m (Either String String)
encodeEnvelope decorate message = do
  { room, id } <- H.get
  let sender = decorate id
  writeWire $ Tuple (printHeader $ V1Header room sender) (view Message._toWire message)

broadcastWire
  :: forall t1 r o1 q1 output m
  . Log m
  => Broadcast WebSocketBroadcaster m
  => String
  -> HalogenM AppState AppAction (ChildComponents t1 r o1 q1) output m Unit
broadcastWire string = do
  { room, maybeBroadcaster } <- H.get
  log $ "maybeBroadcaster: " <> show maybeBroadcaster

  serverUrl <- H.gets _.serverUrl

  maybeBroadcaster' <- case maybeBroadcaster of
    Nothing -> maybeCreateBroadcaster
      (channelName room) remoteMessageTarget serverUrl
    Just b -> pure (Just b)

  case maybeBroadcaster' of
    Nothing ->
      log "no broadcaster to send message"
    Just broadcaster -> do
      H.modify_ (_maybeBroadcaster .~ maybeBroadcaster')
      broadcast broadcaster string
