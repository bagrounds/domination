-- | The browser's localStorage: where device preferences live, and where
-- | room state lived before the game database
-- | (Domination.Capability.RoomStore).
module Domination.Capability.LocalStorage
  ( legacyLearningModel
  , legacyRoomState
  , loadStorage
  , saveStorage
  ) where

import Prelude

import Data.Argonaut.Core (stringify)
import Data.Argonaut.Decode.Class (class DecodeJson)
import Data.Argonaut.Encode.Class (class EncodeJson, encodeJson)
import Data.Either (Either(..), hush, note)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String as String
import Domination.Capability.ClearGeneration as ClearGeneration
import Domination.Capability.LearningStore (LegacyModel)
import Domination.Capability.RoomStore (Legacy)
import Domination.Data.RoomScope (LegacyEntry, legacyRecords)
import Domination.Data.StorageError (BrowserFailure, LoadError(..), SaveError(..), describeBrowserFailure, saveError)
import Domination.Data.StorageKey (DeviceKey(..), StorageKey(..), printKey)
import Effect (Effect)
import Effect.Class (class MonadEffect, liftEffect)
import Util (mapLeft, readJson)

foreign import setItemFFI
  :: (forall r. BrowserFailure -> Either BrowserFailure r)
  -> (forall l. Either l Unit)
  -> String
  -> String
  -> Effect (Either BrowserFailure Unit)

foreign import getItemFFI
  :: (forall r. BrowserFailure -> Either BrowserFailure r)
  -> (forall l r. r -> Either l r)
  -> (forall a. a -> Maybe a)
  -> (forall a. Maybe a)
  -> String
  -> Effect (Either BrowserFailure (Maybe String))

-- | Every entry, or none when localStorage can't be read.
foreign import entries :: Effect (Array LegacyEntry)

-- | The room state an older version of Domination left in localStorage.
legacyRoomState :: Legacy
legacyRoomState =
  { snapshot: legacyRecords <$> entries
  , remove: \{ key, value } -> removeIfUnchanged key value
  , moved
  , markMoved: moved >>= flip unless (void $ saveStorage (OnDevice RoomsInDatabase) true)
  }
  where
    moved = fromMaybe false <<< hush <$> loadStorage (OnDevice RoomsInDatabase)

-- | The Learning Bot's model as an older version of Domination left it in
-- | localStorage, read only when `usable` takes its text for a model.
legacyLearningModel :: (String -> Boolean) -> LegacyModel
legacyLearningModel usable =
  { read: (hush >=> identity >=> \value -> if usable value then Just value else Nothing)
      <$> getItemFFI Left Right Just Nothing key
  , remove: removeIfUnchanged key
  , save: \value -> ClearGeneration.isCurrent >>=
      if _
      then mapLeft (saveError { key, chars: String.length value }) <$> setItemFFI Left (Right unit) key value
      else pure $ Left $ Superseded { key }
  , databaseWorked: fromMaybe false <<< hush <$> loadStorage (OnDevice RoomsInDatabase)
  }
  where
    key = printKey $ OnDevice LearningModel

-- | Removes the entry at a name only while it still holds the given value;
-- | tells whether it did.
foreign import removeIfUnchanged :: String -> String -> Effect Boolean

-- | Writes nothing once the Storage panel has deleted data this page holds
-- | (Domination.Capability.ClearGeneration): the page must reload instead.
saveStorage
  :: forall a m
  . MonadEffect m
  => EncodeJson a
  => StorageKey -> a -> m (Either SaveError Unit)
saveStorage storageKey value = liftEffect do
  current <- ClearGeneration.isCurrent
  if current then write else pure $ Left $ Superseded { key }
  where
    key = printKey storageKey
    stringValue = (stringify <<< encodeJson) value
    write = mapLeft (saveError { key, chars: String.length stringValue }) <$> setItemFFI Left (Right unit) key stringValue

loadStorage
  :: forall a m
  . MonadEffect m
  => DecodeJson a
  => StorageKey -> m (Either LoadError a)
loadStorage storageKey = liftEffect do
  result <- getItemFFI Left Right Just Nothing key
  pure $ unavailable `mapLeft` result >>= note (Absent { key }) >>= (mapLeft unreadable <<< readJson)
  where
    key = printKey storageKey
    unavailable failure = LoadUnavailable { key, detail: describeBrowserFailure failure }
    unreadable detail = Unreadable { key, detail }
