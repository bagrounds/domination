--| ## AI Generated Module Summary (llama3.2:3b)
--|
--| ### Description
--| Defines a data type for the application state of an online game or chat platform.
--|
--| ### Key Concepts
--| * **State Management**: The concept of managing state in the application.
--| * **Data Lensing**: The use of data lenses to abstractly access and manipulate values within complex data structures.
--| * **Configurable Game State**: The design of a game with configurable state (e.g., game mode, rules) using enums and functions.
module AppState where

import Prelude

import Audio.WebAudio.Types (AudioContext)
import Data.HashMap (HashMap)
import Data.HashMap as HashMap
import Data.Map as Map
import Data.Lens (lens')
import Data.Lens.Lens (Lens', Lens)
import Data.Lens.Record (prop)
import Data.Lens.Setter ((%~))
import Data.Array (deleteAt, elem, length, snoc)
import Data.Map (Map)
import Data.Maybe (Maybe(..), maybe)
import Type.Proxy (Proxy(..))
import Data.Tuple (Tuple(..))
import Effect.Aff (Milliseconds(..))
import Domination.Capability.Broadcast.WebSocket (WebSocketBroadcaster)
import Domination.Data.AI.Learning (Model, initialModel)
import Domination.Data.AI.Learning.Episode (Report)
import Domination.Data.AI.Learning.Journal (Journal, noLessons)
import Domination.Data.AI.Learning.Preferences (Preferences, defaults)
import Domination.Data.AI.Learning.Tuning (Tuning, defaultTuning)
import Domination.Data.AI.Strategy (Strategy(..))
import Domination.Data.BugForm (prefilledUrl)
import Domination.Data.Card (Card, CardSpec(..))
import Domination.Data.Home (Listing(..))
import Domination.Data.Notices (Notices, noNotices)
import Domination.Data.Undo (FailedSaves)
import Domination.Data.Cards as Cards
import Domination.Data.LogicalClock (Version)
import Domination.Data.Mailbox (Sync, initialSync)
import Domination.Data.Resync (Marks, initialMarks)
import Domination.Data.Retheme (Proposals)
import Domination.Data.Room (Room(..))
import Domination.Data.Route (Arrival, Route(..), routeRoom)
import Domination.Data.SavedGame (SavedGame)
import Domination.Data.Chat (Chat, emptyChat)
import Domination.Data.StorageError (DatabaseFault)
import Domination.Data.StorageInventory (Discovery, Locator, Removal)
import Domination.Data.StorageInventory as StorageInventory
import Message (RemoteMessage)

type ClientInfo =
  { timestamp :: Int
  , clientId :: String
  }

data SettingsTab
  = GameSetupTab
  | BotsTab
  | LearningTab
  | KingdomTab
  | RenameTab
  | ConnectionTab
  | StorageTab
  | DebugTab

derive instance eqSettingsTab :: Eq SettingsTab

settingsTabs :: Array SettingsTab
settingsTabs = [ GameSetupTab, BotsTab, LearningTab, KingdomTab, RenameTab, ConnectionTab, StorageTab, DebugTab ]

settingsTabLabel :: SettingsTab -> String
settingsTabLabel = case _ of
  GameSetupTab -> "Game"
  BotsTab -> "Bots"
  LearningTab -> "Learning"
  KingdomTab -> "Kingdom"
  RenameTab -> "Rename"
  ConnectionTab -> "Connection"
  StorageTab -> "Storage"
  DebugTab -> "Debug"

type DebugReport = { text :: String, bugFormUrl :: String }

-- | What the Storage tab last found: the discovery itself, plus what the
-- | page needs to classify it (its service worker scope) and to offer a
-- | reinstall (whether the browser is online).
type StorageSnapshot = { discovery :: Discovery, scope :: String, online :: Boolean }

-- | `confirming`: a removal waiting for its second tap.
-- | `shown`: a value opened with Show, already cut to length.
-- | `outcomes`: how each entry of the last removal went.
type StoragePanel =
  { snapshot :: Maybe StorageSnapshot
  , confirming :: Maybe StorageInventory.Selection
  , shown :: Maybe { locator :: Locator, text :: String }
  , outcomes :: Array (Tuple Locator Removal)
  }

emptyStoragePanel :: StoragePanel
emptyStoragePanel = { snapshot: Nothing, confirming: Nothing, shown: Nothing, outcomes: [] }

-- | What the home screen shows.
-- | `games`: the game rooms this browser keeps, and `readAt`: when they
-- | were last read.
-- | `here`: the saved game of the room this page is in.
-- | `invite`: what the player typed to join a game, and `inviteRefused`:
-- | whether it named no room when they asked to join.
-- | `copied`: the room whose invite link was copied last.
type HomeScreen =
  { games :: Listing
  , readAt :: Milliseconds
  , here :: Maybe SavedGame
  , invite :: String
  , inviteRefused :: Boolean
  , copied :: Maybe Room
  }

emptyHomeScreen :: HomeScreen
emptyHomeScreen =
  { games: Looking
  , readAt: Milliseconds 0.0
  , here: Nothing
  , invite: ""
  , inviteRefused: false
  , copied: Nothing
  }

type AppState =
  { connectionCount :: Int
  , id :: String
  , serverUrl :: String
  , username :: String
  , usernames :: HashMap String String
  , message :: String
  , messages :: Chat
  , chatNumber :: Int
  , gameOn :: Boolean
  , maybeBroadcaster :: Maybe WebSocketBroadcaster
  , relayReachable :: Boolean
  , mailboxUrl :: String
  , mailbox :: MailboxSession
  , resync :: Marks
  , route :: Route
  , room :: Room
  , roomNotice :: Maybe String
  , inviteBaseUrl :: String
  , home :: HomeScreen
  , dominationConfig :: Config
  , showMenu :: Boolean
  , longGame :: Boolean
  , maybeAudioContext :: Maybe AudioContext
  , connectedClients :: HashMap String ClientInfo
  , heartbeatInterval :: Int
  , heartbeatTimeout :: Int
  , settingsTab :: SettingsTab
  , debugReport :: DebugReport
  , storagePanel :: StoragePanel
  , renameProposals :: Proposals
  , notices :: Notices
  , failedSaves :: FailedSaves
  , databaseFault :: Maybe DatabaseFault
  , problemLink :: String
  , learning :: Learning
  }

-- | `model`: what the Learning Bot has learned on this device.
-- | `tuning`: how it plays and learns.
-- | `confirmingReset`: a reset waiting for its second tap.
-- | `lastGame`: what became of the last game this page saw the bot finish.
-- | `journal`: the lessons kept, and `notKept`: why none are, when the game
-- | database can't be used.
-- | `opened`: the lesson the Learning tab shows, when it isn't the latest.
-- | `sort` and `filter`: how the tab lists the model's weights.
-- | `refused` and `tuningRefused`: what was last typed into a setting or a
-- | parameter of the tuning, and why it wasn't taken.
-- | `transfer`: the text pasted to be imported, and what came of the last
-- | copy or import.
type Learning =
  { model :: Model
  , tuning :: Tuning
  , confirmingReset :: Boolean
  , lastGame :: Maybe Report
  , preferences :: Preferences
  , journal :: Journal
  , notKept :: Maybe String
  , opened :: Maybe Int
  , sort :: ModelSort
  , filter :: String
  , refused :: Map String Refusal
  , tuningRefused :: Map String Refusal
  , transfer :: { pasted :: String, told :: TransferOutcome }
  }

type Refusal = { text :: String, reason :: String }

data TransferOutcome = NothingYet | Copied | Imported | ImportRefused String

data ModelSort = BySize | ByDrift | ByName

derive instance eqModelSort :: Eq ModelSort

knowing :: Model -> Learning
knowing model =
  { model
  , tuning: defaultTuning
  , confirmingReset: false
  , lastGame: Nothing
  , preferences: defaults
  , journal: noLessons
  , notKept: Nothing
  , opened: Nothing
  , sort: BySize
  , filter: ""
  , refused: Map.empty
  , tuningRefused: Map.empty
  , transfer: { pasted: "", told: NothingYet }
  }

_card :: Lens' CardSpec Card
_card = lens' f
  where
    f :: CardSpec -> Tuple Card (Card -> CardSpec)
    f (IndependentCard c) = Tuple c IndependentCard
    f (CardWithRequirements { card: c, requirements }) = Tuple c (\c1 -> CardWithRequirements { card: c1, requirements })


_cardSpec :: Lens' CardSpecSelection CardSpec
_cardSpec = (prop (Proxy :: Proxy "cardSpec"))

_cardSpecCard :: Lens' CardSpecSelection Card
_cardSpecCard = _cardSpec <<< _card

_id :: Lens' AppState String
_id = prop (Proxy :: Proxy "id")
_messages :: Lens' AppState Chat
_messages = prop (Proxy :: Proxy "messages")
_message :: Lens' AppState String
_message = prop (Proxy :: Proxy "message")
_chatNumber :: Lens' AppState Int
_chatNumber = prop (Proxy :: Proxy "chatNumber")
_connectionCount :: Lens' AppState Int
_connectionCount = prop (Proxy :: Proxy "connectionCount")
_usernames :: Lens' AppState (HashMap String String)
_usernames = prop (Proxy :: Proxy "usernames")
_username :: Lens' AppState String
_username = prop (Proxy :: Proxy "username")
_serverUrl :: Lens' AppState String
_serverUrl = prop (Proxy :: Proxy "serverUrl")
_maybeBroadcaster :: Lens' AppState (Maybe WebSocketBroadcaster)
_maybeBroadcaster = prop (Proxy :: Proxy "maybeBroadcaster")

_relayReachable :: Lens' AppState Boolean
_relayReachable = prop (Proxy :: Proxy "relayReachable")
_mailboxUrl :: Lens' AppState String
_mailboxUrl = prop (Proxy :: Proxy "mailboxUrl")
_mailbox :: Lens' AppState MailboxSession
_mailbox = prop (Proxy :: Proxy "mailbox")
_dominationConfig :: Lens' AppState Config
_dominationConfig = prop (Proxy :: Proxy "dominationConfig")
_showMenu
  :: forall a b r
  . Lens { showMenu :: a | r } { showMenu :: b | r } a b
_showMenu = prop (Proxy :: Proxy "showMenu")
_maybeAudioContext
  :: forall a b r
  . Lens
    { maybeAudioContext :: a | r }
    { maybeAudioContext :: b | r }
    a b
_maybeAudioContext = prop (Proxy :: Proxy "maybeAudioContext")

_connectedClients :: Lens' AppState (HashMap String ClientInfo)
_connectedClients = prop (Proxy :: Proxy "connectedClients")

_heartbeatInterval :: Lens' AppState Int
_heartbeatInterval = prop (Proxy :: Proxy "heartbeatInterval")

_heartbeatTimeout :: Lens' AppState Int
_heartbeatTimeout = prop (Proxy :: Proxy "heartbeatTimeout")

_settingsTab :: Lens' AppState SettingsTab
_settingsTab = prop (Proxy :: Proxy "settingsTab")

_debugReport :: Lens' AppState DebugReport
_debugReport = prop (Proxy :: Proxy "debugReport")

_renameProposals :: Lens' AppState Proposals
_renameProposals = prop (Proxy :: Proxy "renameProposals")

_room :: Lens' AppState Room
_room = prop (Proxy :: Proxy "room")

_roomNotice :: Lens' AppState (Maybe String)
_roomNotice = prop (Proxy :: Proxy "roomNotice")

_inviteBaseUrl :: Lens' AppState String
_inviteBaseUrl = prop (Proxy :: Proxy "inviteBaseUrl")

defaultServerUrl :: String
defaultServerUrl = "wss://purescript-wip.onrender.com"

-- | The room mailbox for async play (`mailbox/`). An empty URL turns it off.
defaultMailboxUrl :: String
defaultMailboxUrl = "https://domination-mailbox.bagrounds.workers.dev"

-- | This page's side of the mailbox protocol. `sync` is persisted per room;
-- | the rest only lives as long as the page. `outbox` is the local game,
-- | `moves` and `adoptions` count local changes so a reply can tell what
-- | happened while it was in flight. `version` orders copies of the game
-- | where there is no mailbox (Domination.Data.LogicalClock); it is also
-- | persisted per room.
type MailboxSession =
  { sync :: Sync
  , version :: Maybe Version
  , outbox :: Maybe RemoteMessage
  , moves :: Int
  , adoptions :: Int
  , inFlight :: Boolean
  , retryScheduled :: Boolean
  , failures :: Int
  , unreachable :: Boolean
  }

newMailboxSession :: MailboxSession
newMailboxSession =
  { sync: initialSync
  , version: Nothing
  , outbox: Nothing
  , moves: 0
  , adoptions: 0
  , inFlight: false
  , retryScheduled: false
  , failures: 0
  , unreachable: false
  }

defaultHeartbeatInterval :: Int
defaultHeartbeatInterval = 5000

defaultHeartbeatTimeout :: Int
defaultHeartbeatTimeout = 15000

newApp :: AppState
newApp =
  { connectionCount: 0
  , id: ""
  , username: ""
  , serverUrl: defaultServerUrl
  , usernames: HashMap.empty
  , message: ""
  , messages: emptyChat
  , chatNumber: 0
  , gameOn: false
  , maybeBroadcaster: Nothing
  , relayReachable: true
  , mailboxUrl: defaultMailboxUrl
  , mailbox: newMailboxSession
  , resync: initialMarks (Milliseconds 0.0)
  , route: Home
  , room: GlobalRoom
  , roomNotice: Nothing
  , inviteBaseUrl: ""
  , home: emptyHomeScreen
  , dominationConfig: newConfig
  , showMenu: false
  , longGame: false
  , maybeAudioContext: Nothing
  , connectedClients: HashMap.empty
  , heartbeatInterval: defaultHeartbeatInterval
  , heartbeatTimeout: defaultHeartbeatTimeout
  , settingsTab: GameSetupTab
  , debugReport: { text: "", bugFormUrl: prefilledUrl "" }
  , storagePanel: emptyStoragePanel
  , renameProposals: Map.empty
  , notices: noNotices
  , failedSaves: Map.empty
  , databaseFault: Nothing
  , problemLink: prefilledUrl ""
  , learning: knowing initialModel
  }

-- | The page as a link brings it there: on the link's route, in the route's
-- | room, with a link that led nowhere kept as the room notice. A page stays
-- | in the room it was opened in, so only a link into that room can bring a
-- | running page anywhere.
arrived :: Arrival -> AppState -> AppState
arrived { route, ignored } = _ { route = route, room = routeRoom route, roomNotice = ignored }

newConfig :: Config
newConfig =
  { nextPlayerCount: one
  , nextPlayerIndex: zero
  , kingdom: defaultKingdom
  , longGame: false
  , botStrategies: []
  , botDelay: 2000
  }

type CardSpecSelection = { cardSpec :: CardSpec, selected :: Boolean }

defaultKingdom :: Array CardSpecSelection
defaultKingdom = ({ cardSpec: _, selected: true }) <$> Cards.cardSpecMap

type Selection = { card :: Card, selected :: Boolean }

_selected
  :: forall a b r
  . Lens { selected :: a | r } { selected :: b | r } a b
_selected = prop (Proxy :: Proxy "selected")

type Config =
  { nextPlayerIndex :: Int
  , nextPlayerCount :: Int
  , kingdom :: Array CardSpecSelection
  , longGame :: Boolean
  , botStrategies :: Array Strategy
  , botDelay :: Int
  }

maxBotDelay :: Int
maxBotDelay = 5000

clampBotDelay :: Int -> Int
clampBotDelay = clamp zero maxBotDelay

type Roster r =
  { nextPlayerIndex :: Int
  , nextPlayerCount :: Int
  , botStrategies :: Array Strategy
  | r
  }

-- | Every roster keeps a seat for the local human and one for each bot,
-- | with the human seated inside the table.
normalizeRoster :: forall r. Roster r -> Roster r
normalizeRoster roster = roster
  { nextPlayerCount = playerCount
  , nextPlayerIndex = clamp zero (playerCount - one) roster.nextPlayerIndex
  }
  where
    playerCount = max (length roster.botStrategies + one) roster.nextPlayerCount

-- | One Learning Bot at a table: its games teach the one model this device
-- | keeps, from the one seat it played them in.
canAddBot :: Strategy -> Array Strategy -> Boolean
canAddBot strategy seated = not $ strategy == Learning && Learning `elem` seated

addBot :: forall r. Strategy -> Roster r -> Roster r
addBot strategy roster =
  if canAddBot strategy roster.botStrategies
  then normalizeRoster roster
    { botStrategies = snoc roster.botStrategies strategy
    , nextPlayerCount = roster.nextPlayerCount + one
    }
  else roster

removeBot :: forall r. Int -> Roster r -> Roster r
removeBot botIndex roster = maybe roster
  ( \botStrategies -> normalizeRoster roster
    { botStrategies = botStrategies
    , nextPlayerCount = roster.nextPlayerCount - one
    }
  )
  (deleteAt botIndex roster.botStrategies)

setPlayerCount :: forall r. Int -> Roster r -> Roster r
setPlayerCount playerCount roster =
  normalizeRoster roster { nextPlayerCount = playerCount }

setPlayerIndex :: forall r. Int -> Roster r -> Roster r
setPlayerIndex playerIndex roster = normalizeRoster roster
  { nextPlayerIndex = max zero playerIndex
  , nextPlayerCount = max (playerIndex + one) roster.nextPlayerCount
  }

upgradeSelection :: CardSpecSelection -> CardSpecSelection
upgradeSelection = _cardSpecCard %~ Cards.upgrade

upgradeConfig :: Config -> Config
upgradeConfig = _kingdom %~ map upgradeSelection

_nextPlayerIndex :: Lens' Config Int
_nextPlayerIndex = prop (Proxy :: Proxy "nextPlayerIndex")
_nextPlayerCount :: Lens' Config Int
_nextPlayerCount = prop (Proxy :: Proxy "nextPlayerCount")
_longGame
  :: forall a b r
  . Lens { longGame :: a | r } { longGame :: b | r } a b
_longGame = prop (Proxy :: Proxy "longGame")
_kingdom
  :: forall a b r
  . Lens { kingdom :: a | r } { kingdom :: b | r } a b
_kingdom = prop (Proxy :: Proxy "kingdom")

_botStrategies
  :: forall a b r
  . Lens { botStrategies :: a | r } { botStrategies :: b | r } a b
_botStrategies = prop (Proxy :: Proxy "botStrategies")

_botDelay
  :: forall a b r
  . Lens { botDelay :: a | r } { botDelay :: b | r } a b
_botDelay = prop (Proxy :: Proxy "botDelay")
