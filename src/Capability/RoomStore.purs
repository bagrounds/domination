-- | Where a page keeps its room's state. Normally that is the game database
-- | (Domination.Capability.RoomDatabase), through a copy the page reads and
-- | writes without waiting (Domination.Data.Replica): the room is read once,
-- | before the game starts, and every later change goes to the database
-- | right after the code that made it, all of that code's changes together.
-- |
-- | Room state that an older version left in localStorage is moved into the
-- | database first. When the database can't be used, room state stays in
-- | localStorage, exactly as before there was a database.
module Domination.Capability.RoomStore
  ( Legacy
  , RoomStore
  , databaseFault
  , lateFailures
  , loadRecord
  , maxImportRounds
  , open
  , saveRecord
  ) where

import Prelude

import Control.Monad.Except.Trans (ExceptT(..), runExceptT)
import Control.Monad.Trans.Class (lift)
import Data.Array (filter, length, null)
import Data.Either (Either(..), either)
import Data.Foldable (sum)
import Data.Maybe (Maybe(..))
import Data.String (joinWith)
import Data.Traversable (traverse)
import Domination.Capability.ClearGeneration as ClearGeneration
import Domination.Capability.RoomDatabase (Connection, Durability(..), Outcome(..))
import Domination.Capability.RoomDatabase as RoomDatabase
import Domination.Data.Replica (Replica)
import Domination.Data.Replica as Replica
import Domination.Data.RoomRecord (Decision(..), Generation, RoomRecord, flushDecision, generationOf, importDecision, noRevision, recordSize, verifiedImports)
import Domination.Data.StorageError (BrowserFailure, SaveError(..), describeBrowserFailure, isQuotaFailure, saveError)
import Effect (Effect)
import Effect.Aff (Aff, launchAff_)
import Effect.Class (liftEffect)
import Effect.Console as Console
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Halogen.Subscription (Emitter, Listener)
import Halogen.Subscription as Subscription

-- | Room state from before the database: `snapshot` lists it as it is now,
-- | and `remove` deletes a record only while it still holds that value,
-- | telling whether it did.
type Legacy =
  { snapshot :: Effect (Array RoomRecord)
  , remove :: RoomRecord -> Effect Boolean
  }

-- | `generation` is the room's generation when this page read it: the page
-- | may write only while the database still has it.
type Database =
  { connection :: Ref Connection
  , connecting :: Aff (Either BrowserFailure Connection)
  , generation :: Generation
  , replica :: Ref Replica
  , flushQueued :: Ref Boolean
  , superseded :: Ref Boolean
  }

data Backend
  = InDatabase Database
  | InLocalStorage { fault :: String }

newtype RoomStore = RoomStore
  { backend :: Backend
  , failed :: Listener SaveError
  , failures :: Emitter SaveError
  }

-- | Why this page keeps room state in localStorage instead of the database,
-- | when it does.
databaseFault :: RoomStore -> Maybe String
databaseFault (RoomStore { backend }) = case backend of
  InDatabase _ -> Nothing
  InLocalStorage { fault } -> Just fault

-- | Saves that `save` accepted and the database then refused, even on a new
-- | connection. A refused record stays in the page's copy and goes out again
-- | with the next save.
lateFailures :: RoomStore -> Emitter SaveError
lateFailures (RoomStore { failures }) = failures

-- | Opens the room with the given scope: moves legacy room state into the
-- | database, then reads the room. Any failure on the way leaves the room in
-- | localStorage for this page, with its legacy state untouched.
open :: Aff (Either BrowserFailure Connection) -> Legacy -> String -> Aff RoomStore
open connecting legacy scope = do
  { emitter: failures, listener: failed } <- liftEffect Subscription.create
  backend <- either (InLocalStorage <<< { fault: _ } <<< describeBrowserFailure) InDatabase
    <$> runExceptT (database failed)
  liftEffect $ Console.log $ describeBackend backend
  pure $ RoomStore { backend, failed, failures }
  where
    database failed = do
      connection <- ExceptT connecting
      ExceptT $ importLegacy connection legacy
      -- Whatever was cleared before now, this page never held.
      lift $ liftEffect ClearGeneration.adopt
      found <- ExceptT $ RoomDatabase.readRoom connection scope
      lift $ liftEffect do
        opened <-
          { connection: _, connecting, generation: { scope, generation: generationOf scope found.generations }, replica: _, flushQueued: _, superseded: _ }
            <$> Ref.new connection
            <*> Ref.new (Replica.hydrate found.records)
            <*> Ref.new false
            <*> Ref.new false
        RoomDatabase.onSuperseded connection $ supersede failed opened
        pure opened

describeBackend :: Backend -> String
describeBackend = case _ of
  InDatabase { generation } -> "Storage: room " <> show generation.scope
    <> " is in the game database, generation " <> show generation.generation
  InLocalStorage { fault } -> "Storage: the game database is unavailable (" <> fault
    <> "); room state stays in local storage"

-- | An old tab can write a room key while it is being moved; each round
-- | moves what the round before left behind.
maxImportRounds :: Int
maxImportRounds = 3

-- | Moves room state from localStorage into the database. A record leaves
-- | localStorage only after the database committed it, was read back holding
-- | it, and localStorage still holds that same value. Other tabs are then
-- | told to reload (Domination.Capability.ClearGeneration): an old version
-- | stops writing to localStorage, and a current one reads the room again.
importLegacy :: Connection -> Legacy -> Aff (Either BrowserFailure Unit)
importLegacy connection legacy = runExceptT $ importRounds maxImportRounds
  where
    importRounds remaining = do
      waiting <- liftEffect legacy.snapshot
      unless (null waiting || remaining <= 0) do
        importRound
        importRounds $ remaining - 1
    importRound = do
      copied <- liftEffect $ Ref.new []
      removed <- liftEffect $ Ref.new 0
      void $ ExceptT $ RoomDatabase.revise connection Strict
        (legacy.snapshot >>= \snapshot -> map _.key snapshot <$ Ref.write snapshot copied)
        (\found -> Commit <<< flip importDecision found <$> Ref.read copied)
      void $ ExceptT $ RoomDatabase.revise connection Relaxed
        (map _.key <$> Ref.read copied)
        (\found -> do
          verified <- flip verifiedImports found <$> Ref.read copied
          gone <- traverse legacy.remove verified
          Commit noRevision <$ Ref.write (length $ filter identity gone) removed)
      liftEffect $ Ref.read removed >>= \count -> when (count > 0) do
        void ClearGeneration.advance
        Console.log $ "Storage: moved " <> show count <> " room records from local storage to the game database"

otherRoom :: Database -> String
otherRoom { generation } = "this page holds room " <> show generation.scope <> " only"

inDatabase :: forall a. (Listener SaveError -> Database -> Effect a) -> RoomStore -> Effect (Maybe a)
inDatabase operation (RoomStore { backend, failed }) = case backend of
  InDatabase database -> Just <$> operation failed database
  InLocalStorage _ -> pure Nothing

-- | The value this page holds at a record's key, or why it holds none for
-- | that room. Nothing when this page keeps room state in localStorage.
loadRecord :: forall r. { key :: String, room :: String | r } -> RoomStore -> Effect (Maybe (Either String (Maybe String)))
loadRecord { key, room } = inDatabase \_ database ->
  if room == database.generation.scope
    then Right <<< Replica.lookup key <$> Ref.read database.replica
    else pure $ Left $ otherRoom database

-- | `Right` means the page's copy changed; the database follows at once,
-- | and a refusal arrives through `lateFailures`. Nothing when this page
-- | keeps room state in localStorage.
saveRecord :: RoomRecord -> RoomStore -> Effect (Maybe (Either SaveError Unit))
saveRecord record = inDatabase \failed database -> acceptRecord failed database record

acceptRecord :: Listener SaveError -> Database -> RoomRecord -> Effect (Either SaveError Unit)
acceptRecord failed database record
  | record.room /= database.generation.scope = pure $ Left $ SaveRejected
      { key: record.key, chars: recordSize record, detail: otherRoom database }
  | otherwise = do
      current <- (&&) <$> ClearGeneration.isCurrent <*> (not <$> Ref.read database.superseded)
      if current then Right <$> accept else pure $ Left $ Superseded { key: record.key }
  where
    accept = do
      Ref.modify_ (Replica.write record.key record.value) database.replica
      queued <- Ref.read database.flushQueued
      unless queued do
        Ref.write true database.flushQueued
        RoomDatabase.defer $ flush failed database

-- | The room was replaced or cleared behind this page: it stops writing, and
-- | whoever listens reloads it.
supersede :: Listener SaveError -> Database -> Effect Unit
supersede failed database = do
  Ref.write true database.superseded
  Subscription.notify failed $ Superseded { key: database.generation.scope }

data Attempt = FirstAttempt | OnNewConnection

derive instance eqAttempt :: Eq Attempt

flush :: Listener SaveError -> Database -> Effect Unit
flush failed database = do
  Ref.write false database.flushQueued
  send FirstAttempt failed database

-- | Sends every unconfirmed record to the database in one transaction. A
-- | write that fails for any reason but a full storage is tried once more on
-- | a new connection, with the page's whole copy: browsers close connections
-- | on their own, and may have emptied the database when they did.
send :: Attempt -> Listener SaveError -> Database -> Effect Unit
send attempt failed database = do
  batch <- Replica.pending <$> Ref.read database.replica
  superseded <- Ref.read database.superseded
  unless (superseded || null batch) $ launchAff_ do
    connection <- liftEffect $ Ref.read database.connection
    written <- RoomDatabase.revise connection Relaxed (pure [])
      (pure <<< flushDecision database.generation (record <$> batch))
    case written of
      Right Committed -> liftEffect $ Ref.modify_ (Replica.settle batch) database.replica
      Right Abandoned -> liftEffect $ supersede failed database
      Left failure
        | attempt == FirstAttempt && not (isQuotaFailure failure) ->
            reconnect connection >>= liftEffect <<< either (const $ refuse batch failure) resendOn
        | otherwise -> liftEffect $ refuse batch failure
  where
    record { key, value } = { key, room: database.generation.scope, value }
    reconnect broken = liftEffect (RoomDatabase.discard broken) *> database.connecting
    resendOn connection = do
      Console.log "Storage: reconnected to the game database after a failed save"
      Ref.write connection database.connection
      RoomDatabase.onSuperseded connection $ supersede failed database
      Ref.modify_ Replica.resend database.replica
      send OnNewConnection failed database
    refuse batch failure = Subscription.notify failed $ saveError
      { key: joinWith ", " $ _.key <$> batch, chars: sum $ recordSize <$> batch }
      failure
