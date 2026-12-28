-- | Saving and loading by storage key. Device keys live in localStorage; a
-- | room's keys live in the game database when the browser has one
-- | (Domination.Capability.RoomStore).
module Domination.Capability.Storage where

import Prelude

import Control.Monad.Reader.Class (asks)
import Control.Monad.Trans.Class (lift)
import Data.Argonaut.Core (stringify)
import Data.Argonaut.Decode.Class (class DecodeJson)
import Data.Argonaut.Encode.Class (class EncodeJson, encodeJson)
import Data.Either (Either, note)
import Data.Maybe (Maybe, maybe)
import Data.String as String
import Domination.AppM (AppM)
import Domination.Capability.KeptRooms as KeptRooms
import Domination.Capability.LearningStore (LearningStore)
import Domination.Capability.LearningStore as LearningStore
import Domination.Capability.LocalStorage (legacyLearningModel, legacyRoomState, loadStorage, saveStorage)
import Domination.Capability.RoomDatabase as RoomDatabase
import Domination.Capability.RoomStore (RoomStore)
import Domination.Capability.RoomStore as RoomStore
import Domination.Data.AI.Learning.Archive (usableModel)
import Domination.Data.LearningRecord (Changes, Stored)
import Domination.Data.Room (Room)
import Domination.Data.RoomRecord (KeptRoom)
import Domination.Data.RoomScope (recordAt, roomScope, scopeOf)
import Domination.Data.StorageError (DatabaseFault, LoadError(..), SaveError(..), printSaveError)
import Domination.Data.StorageKey (StorageKey, printKey)
import Effect (Effect)
import Effect.Aff (Aff)
import Effect.Aff.Class (liftAff)
import Effect.Class (liftEffect)
import Util (mapLeft, readJson)
import Halogen.Query.HalogenM (HalogenM)
import Halogen.Subscription (Emitter)

-- | `save` and `load` never wait: a room is read before the game starts.
-- | A room save that succeeds has changed this page's copy of the room; if
-- | the database then refuses it, the refusal arrives on `lateFailures`.
-- | `databaseFault` tells why room state isn't in the database on this page,
-- | and where it is kept instead, when it isn't.
class Monad m <= Storage m where
  save :: forall a. EncodeJson a => DecodeJson a => StorageKey -> a -> m (Either SaveError Unit)
  load :: forall a. EncodeJson a => DecodeJson a => StorageKey -> m (Either LoadError a)
  lateFailures :: m (Emitter SaveError)
  databaseFault :: m (Maybe DatabaseFault)

instance storageHalogenM :: Storage m => Storage (HalogenM st act slots msg m) where
  save key = lift <<< save key
  load = lift <<< load
  lateFailures = lift lateFailures
  databaseFault = lift databaseFault

instance storageAppM :: Storage AppM where
  save key value = asks _.roomStore >>= liftEffect <<< saveIn key value
  load key = asks _.roomStore >>= liftEffect <<< loadFrom key
  lateFailures = asks $ RoomStore.lateFailures <<< _.roomStore
  databaseFault = asks $ RoomStore.databaseFault <<< _.roomStore

-- | What the Learning Bot keeps on this device: its model, the Learning
-- | tab's settings and its lesson history
-- | (Domination.Capability.LearningStore). `learningFound` is what the
-- | store held when the page opened; `learningFault` tells why no lesson
-- | history is kept, when none is.
class Monad m <= LearningStorage m where
  learningFound :: m (Array Stored)
  learningFault :: m (Maybe String)
  writeLearning :: Changes -> m (Either SaveError Unit)

instance learningStorageHalogenM :: LearningStorage m => LearningStorage (HalogenM st act slots msg m) where
  learningFound = lift learningFound
  learningFault = lift learningFault
  writeLearning = lift <<< writeLearning

instance learningStorageAppM :: LearningStorage AppM where
  learningFound = asks $ LearningStore.found <<< _.learningStore
  learningFault = asks $ LearningStore.fault <<< _.learningStore
  writeLearning changes = asks _.learningStore >>= liftAff <<< flip LearningStore.write changes

-- | This page's store for what the Learning Bot keeps, after moving in the
-- | model localStorage still holds.
openLearningStore :: Aff LearningStore
openLearningStore = LearningStore.open RoomDatabase.connect $ legacyLearningModel usableModel

-- | This page's store for a room: the game database on the page's one
-- | connection, after moving in what localStorage still holds.
openRoomStore :: Room -> Aff RoomStore
openRoomStore = RoomStore.open RoomDatabase.connect legacyRoomState <<< roomScope

-- | What this browser keeps of every room, as the home screen reads it, or
-- | why it can't be read.
keptRooms :: Aff (Either String (Array KeptRoom))
keptRooms = KeptRooms.keptRooms
  { shared: RoomDatabase.connect, own: RoomDatabase.open RoomDatabase.openTimeout }
  legacyRoomState

-- | A room key is saved where the store keeps its room, and in localStorage
-- | when the store keeps none; a device key always in localStorage.
saveIn :: forall a. EncodeJson a => StorageKey -> a -> RoomStore -> Effect (Either SaveError Unit)
saveIn key value store = maybe inLocalStorage (flip RoomStore.saveRecord store >=> maybe inLocalStorage pure)
  $ recordAt key $ stringify $ encodeJson value
  where
    inLocalStorage = saveStorage key value

loadFrom :: forall a. DecodeJson a => StorageKey -> RoomStore -> Effect (Either LoadError a)
loadFrom storageKey store = maybe inLocalStorage inRoom $ scopeOf storageKey
  where
    key = printKey storageKey
    inLocalStorage = loadStorage storageKey
    inRoom room = RoomStore.loadRecord { key, room } store >>= maybe inLocalStorage (pure <<< decoded)
    decoded held = mapLeft unavailable held >>= note (Absent { key }) >>= (mapLeft unreadable <<< readJson)
    unavailable detail = LoadUnavailable { key, detail }
    unreadable detail = Unreadable { key, detail }

-- | The log line for a failed save of `value` at `key`, failing with
-- | `browserError`.
saveFailureMessage :: String -> String -> String -> String
saveFailureMessage key value browserError = printSaveError
  $ SaveRejected { key, chars: String.length value, detail: browserError }
