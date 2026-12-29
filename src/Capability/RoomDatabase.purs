-- | The browser edge of the game database: IndexedDB, holding one record per
-- | room storage key and one generation per room
-- | (Domination.Data.RoomRecord), and what the Learning Bot keeps
-- | (Domination.Data.LearningRecord). Every operation is one
-- | transaction and reports how that transaction ended.
module Domination.Capability.RoomDatabase
  ( Connection
  , Durability(..)
  , Listed
  , Outcome(..)
  , clearLearning
  , connect
  , defer
  , discard
  , list
  , onSuperseded
  , open
  , openTimeout
  , readKeys
  , readLearning
  , readRoom
  , revise
  , rooms
  , writeLearning
  ) where

import Prelude

import Data.Either (Either(..))
import Data.Generic.Rep (class Generic)
import Data.Maybe (Maybe(..))
import Data.Show.Generic (genericShow)
import Domination.Data.LearningRecord (Changes, Stored)
import Domination.Data.RoomRecord (Decision(..), Found, KeptRoom, Revision, databaseName, noRevision)
import Domination.Data.StorageError (BrowserFailure)
import Effect (Effect)
import Effect.Aff (Aff, Milliseconds(..))
import Effect.Aff.Compat (EffectFnAff, fromEffectFnAff)

-- | An open database. Once another page upgrades or deletes the database
-- | the connection is closed for good, and every operation fails. A browser
-- | can also close a connection on its own, as when it runs out of disk or
-- | suspends the page.
foreign import data Connection :: Type

-- | `Strict` waits until the write is on disk; `Relaxed` leaves that to the
-- | browser, which is faster and enough to survive a closed or crashed tab.
data Durability = Strict | Relaxed

-- | `Abandoned`: the decision was not to write, so nothing changed.
data Outcome = Committed | Abandoned

derive instance eqOutcome :: Eq Outcome
derive instance genericOutcome :: Generic Outcome _
instance showOutcome :: Show Outcome where
  show = genericShow

type Listed = { key :: String, room :: String, size :: Int }

type Failable a = (BrowserFailure -> Either BrowserFailure a) -> (a -> Either BrowserFailure a) -> EffectFnAff (Either BrowserFailure a)

foreign import openImpl :: String -> Number -> Failable Connection

foreign import connectImpl :: String -> Number -> Failable Connection

foreign import reviseImpl
  :: Connection
  -> String
  -> Effect (Array String)
  -> (Found -> Effect { commit :: Boolean, revision :: Revision })
  -> { committed :: Outcome, abandoned :: Outcome }
  -> Failable Outcome

foreign import readImpl :: Connection -> { scopes :: Array String, keys :: Array String } -> Failable Found

foreign import listImpl :: Connection -> Failable (Array Listed)

foreign import roomsImpl
  :: (Number -> Maybe Milliseconds)
  -> Maybe Milliseconds
  -> Connection
  -> (String -> Array String)
  -> Failable (Array KeptRoom)

-- | Runs `listener` when another page takes the database away from this
-- | connection.
foreign import onSuperseded :: Connection -> Effect Unit -> Effect Unit

-- | Gives up a connection that stopped working: it is closed, and `connect`
-- | opens another.
foreign import discard :: Connection -> Effect Unit

-- | Runs an effect once the code now running has finished, before the
-- | browser does anything else.
foreign import defer :: Effect Unit -> Effect Unit

failable :: forall a. Failable a -> Aff (Either BrowserFailure a)
failable f = fromEffectFnAff $ f Left Right

-- | How long a page waits for the database before going on without it: a
-- | database that never answers must not keep the game from starting.
openTimeout :: Milliseconds
openTimeout = Milliseconds 5000.0

-- | A new connection, creating or upgrading the database as needed.
open :: Milliseconds -> Aff (Either BrowserFailure Connection)
open (Milliseconds timeout) = failable $ openImpl databaseName timeout

-- | This page's one connection, opened by whoever asks first, and again by
-- | whoever asks after it was discarded.
connect :: Aff (Either BrowserFailure Connection)
connect = failable $ connectImpl databaseName timeout
  where
    Milliseconds timeout = openTimeout

durabilityName :: Durability -> String
durabilityName = case _ of
  Strict -> "strict"
  Relaxed -> "relaxed"

-- | Reads the records at the keys `keysToRead` gives and every generation,
-- | then writes what `decide` makes of them, as one transaction that no
-- | other page's write can interleave with. Both run inside the transaction
-- | and must not wait for anything.
revise
  :: Connection
  -> Durability
  -> Effect (Array String)
  -> (Found -> Effect Decision)
  -> Aff (Either BrowserFailure Outcome)
revise connection durability keysToRead decide = failable
  $ reviseImpl connection (durabilityName durability) keysToRead (map instruction <<< decide)
      { committed: Committed, abandoned: Abandoned }
  where
    instruction = case _ of
      Commit revision -> { commit: true, revision }
      Abandon -> { commit: false, revision: noRevision }

-- | One room's records and every generation, as of one moment.
readRoom :: Connection -> String -> Aff (Either BrowserFailure Found)
readRoom connection scope = failable $ readImpl connection { scopes: [ scope ], keys: [] }

readKeys :: Connection -> Array String -> Aff (Either BrowserFailure Found)
readKeys connection keys = failable $ readImpl connection { scopes: [], keys }

-- | Every record's key, room and size.
list :: Connection -> Aff (Either BrowserFailure (Array Listed))
list = failable <<< listImpl

-- | Every room the database holds anything of, by its scope, with its
-- | records at the keys `keysOf` names for that scope, as of one moment.
rooms :: Connection -> (String -> Array String) -> Aff (Either BrowserFailure (Array KeptRoom))
rooms connection = failable <<< roomsImpl (Just <<< Milliseconds) Nothing connection

foreign import readLearningImpl :: Connection -> Failable (Array Stored)

foreign import writeLearningImpl :: Connection -> String -> Changes -> Unit -> Failable Unit

foreign import clearLearningImpl :: Connection -> Unit -> Failable Unit

-- | Everything the Learning Bot keeps, as of one moment.
readLearning :: Connection -> Aff (Either BrowserFailure (Array Stored))
readLearning = failable <<< readLearningImpl

-- | Puts and deletes the Learning Bot's records, all together or not at all.
writeLearning :: Connection -> Durability -> Changes -> Aff (Either BrowserFailure Unit)
writeLearning connection durability changes = failable
  $ writeLearningImpl connection (durabilityName durability) changes unit

-- | Deletes everything the Learning Bot keeps.
clearLearning :: Connection -> Aff (Either BrowserFailure Unit)
clearLearning connection = failable $ clearLearningImpl connection unit
