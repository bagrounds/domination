--| ## AI Generated Module Summary (llama3.2:3b)
--|
--| ### Description
--| Defines a set of actions for an application's state changes.
--|
--| ### Key Concepts
--| * **Actions**: A set of discrete events that can be triggered in the application.
--| * **State Updates**: How the application's state changes in response to these actions.
--| * **Event Handling**: The process of responding to incoming events and messages.
module AppAction where

import AppState (AppState, ModelSort, SettingsTab)
import Data.Maybe (Maybe)
import Data.Lens.Lens (Lens')
import Domination.Data.AI.Strategy (Strategy)
import Domination.Data.Card (CardSpec)
import Domination.Data.Problem (Problem)
import Domination.Data.Retheme (RenameTarget)
import Domination.Data.Room (Room)
import Domination.Data.StorageError (SaveError)
import Domination.Data.StorageInventory (Locator, Selection)
import Domination.UI.Domination.GameEvent (GameEvent)
import Web.Event.Event (Event)

type CardSpecSelection = { cardSpec :: CardSpec, selected :: Boolean }

data AppAction
  = Initialize
  | Finalize
  | HeartbeatTick
  | StartNewGame
  | WritePlayerIndex Int
  | WritePlayerCount Int
  | LoadGameRequest
  | ToggleMenu
  | ToggleLongGame
  | RandomizeKingdom
  | ChooseKingdom (Array CardSpecSelection)
  | WriteServerUrl String
  | WriteUsername String
  | Write (Lens' AppState String) String
  | SendMessage
  | ReceiveRemoteMessage Event
  | RelayLost
  | RelayRegained
  | WriteMailboxUrl String
  | DeliverMailbox
  | MailboxRetryDue
  | VisibilityChanged
  | NetworkRegained
  | HandleGameEvent GameEvent
  | AddBot Strategy
  | RemoveBot Int
  | WriteBotDelay Int
  | AskToResetLearning
  | CancelLearningReset
  | ResetLearning
  | ShowLearning
  | OpenLesson (Maybe Int)
  | SortModel ModelSort
  | FilterModel String
  | TypeLearningSetting String String
  | TypeTuning String String
  | RestoreDefaultTuning
  | CopyLearning
  | WritePastedLearning String
  | ImportLearning
  | SwitchSettingsTab SettingsTab
  | CopyBugReport
  | ClearDebugLog
  | RefreshStorage
  | StorageChanged
  | SaveFailed SaveError
  | AskToRemove Selection
  | CancelRemoval
  | ConfirmRemoval Selection
  | ShowStoredValue Locator
  | HideStoredValue
  | CopyStoredValue Locator
  | CreateRoom
  | LeaveRoom
  | RouteChanged
  | CopyInviteLink Room
  | WriteInvite String
  | AcceptInvite
  | ProposeRename RenameTarget String
  | CopyRenameMapping
  | ClearRenameProposals
  | ProblemOccurred Problem
  | DismissProblem
  | DoNothing
