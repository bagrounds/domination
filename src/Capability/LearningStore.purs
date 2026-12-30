-- | Where a page keeps what the Learning Bot learned: its model and tuning,
-- | the Learning tab's settings and the lesson history, in the game database's
-- | `learning` store (Domination.Data.AI.Learning.Archive lays it out).
-- |
-- | A model that an older version left in localStorage is moved into the
-- | database first, and leaves localStorage only once the database holds
-- | it. When the database can't be used, the model stays in localStorage,
-- | as before there was a database, and no history is kept; unless this
-- | browser's database has worked before, in which case the model it holds
-- | is the real one and the page keeps its own in memory only.
module Domination.Capability.LearningStore
  ( LearningStore
  , LegacyModel
  , fault
  , found
  , open
  , write
  ) where

import Prelude

import Control.Monad.Except.Trans (ExceptT(..), runExceptT)
import Control.Monad.Trans.Class (lift)
import Data.Array (elem, find)
import Data.Either (Either(..), either)
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), maybe)
import Domination.Capability.ClearGeneration as ClearGeneration
import Domination.Capability.RoomDatabase (Connection, Durability(..))
import Domination.Capability.RoomDatabase as RoomDatabase
import Domination.Data.LearningRecord (Changes, Stored, modelKey, storedSize)
import Domination.Data.StorageError (BrowserFailure, SaveError, describeBrowserFailure, isQuotaFailure, saveError)
import Effect (Effect)
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import Effect.Console as Console
import Effect.Ref (Ref)
import Effect.Ref as Ref

-- | The model as localStorage keeps it. `read` gives the saved text when
-- | it is a model this version can use; `remove` deletes it only while it
-- | still holds that text, telling whether it did. `databaseWorked` tells
-- | whether this browser's game database ever opened.
type LegacyModel =
  { read :: Effect (Maybe String)
  , remove :: String -> Effect Boolean
  , save :: String -> Effect (Either SaveError Unit)
  , databaseWorked :: Effect Boolean
  }

data Backend
  = InDatabase { connection :: Ref Connection, connecting :: Aff (Either BrowserFailure Connection) }
  | InLocalStorage { fault :: String, legacy :: LegacyModel }
  | InMemory { fault :: String }

newtype LearningStore = LearningStore { backend :: Backend, found :: Array Stored }

-- | What the store held when the page opened it.
found :: LearningStore -> Array Stored
found (LearningStore store) = store.found

-- | Why this page keeps no lesson history, when it keeps none.
fault :: LearningStore -> Maybe String
fault (LearningStore { backend }) = case backend of
  InDatabase _ -> Nothing
  InLocalStorage held -> Just held.fault
  InMemory held -> Just held.fault

open :: Aff (Either BrowserFailure Connection) -> LegacyModel -> Aff LearningStore
open connecting legacy = do
  store <- runExceptT inDatabase >>= either (liftEffect <<< withoutDatabase <<< describeBrowserFailure) pure
  liftEffect $ Console.log $ describe store
  pure store
  where
    inDatabase = do
      connection <- ExceptT connecting
      ExceptT $ moveLegacy connection legacy
      held <- ExceptT $ RoomDatabase.readLearning connection
      lift $ liftEffect $ (\reference -> LearningStore { backend: InDatabase { connection: reference, connecting }, found: held })
        <$> Ref.new connection
    withoutDatabase reason = do
      saved <- legacy.read
      worked <- legacy.databaseWorked
      pure case saved of
        Just value -> LearningStore
          { backend: InLocalStorage { fault: reason, legacy }, found: [ { key: modelKey, value } ] }
        Nothing | worked -> LearningStore { backend: InMemory { fault: reason }, found: [] }
        Nothing -> LearningStore { backend: InLocalStorage { fault: reason, legacy }, found: [] }

describe :: LearningStore -> String
describe (LearningStore store) = case store.backend of
  InDatabase _ -> "Storage: the Learning Bot's data is in the game database, "
    <> show (storedSize store.found) <> " characters"
  InLocalStorage held -> "Storage: the game database is unavailable (" <> held.fault
    <> "); the Learning Bot's model stays in local storage and no lesson history is kept"
  InMemory held -> "Storage: the game database, which holds the Learning Bot's model, is unavailable ("
    <> held.fault <> "); what it learns on this page is not saved"

-- | Copies the model localStorage holds over the database's. It leaves
-- | localStorage only after the database committed it and was read back
-- | holding it, and only while localStorage still holds that same text.
moveLegacy :: Connection -> LegacyModel -> Aff (Either BrowserFailure Unit)
moveLegacy connection legacy = runExceptT $ liftEffect legacy.read >>= \saved -> for_ saved \value -> do
  let moved = { key: modelKey, value }
  ExceptT $ RoomDatabase.writeLearning connection Strict { puts: [ moved ], deletes: [] }
  held <- ExceptT $ RoomDatabase.readLearning connection
  when (moved `elem` held) $ liftEffect do
    removed <- legacy.remove value
    when removed $ Console.log "Storage: moved the Learning Bot's model from local storage to the game database"

-- | Writes changes where the page keeps its learning. A write the database
-- | refuses for any reason but a full storage is tried once more on a new
-- | connection: browsers close connections on their own. A page whose data
-- | was cleared behind it writes nothing: it is about to reload.
write :: LearningStore -> Changes -> Aff (Either SaveError Unit)
write (LearningStore { backend }) changes = liftEffect ClearGeneration.isCurrent >>=
  if _ then written else pure $ Right unit
  where
    written = case backend of
      InDatabase database -> do
        connection <- liftEffect $ Ref.read database.connection
        RoomDatabase.writeLearning connection Relaxed changes >>= case _ of
          Left failure | not (isQuotaFailure failure) -> do
            liftEffect $ RoomDatabase.discard connection
            database.connecting >>= either (pure <<< Left <<< refusal) \reconnected -> do
              liftEffect $ Ref.write reconnected database.connection
              either (Left <<< refusal) Right <$> RoomDatabase.writeLearning reconnected Relaxed changes
          result -> pure $ either (Left <<< refusal) Right result
      InLocalStorage { legacy } -> liftEffect
        $ maybe (pure $ Right unit) (legacy.save <<< _.value)
        $ find ((_ == modelKey) <<< _.key) changes.puts
      InMemory _ -> pure $ Right unit
    refusal = saveError { key: "learning", chars: storedSize changes.puts }
