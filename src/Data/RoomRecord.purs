-- | A room's saved state as the game database keeps it: one record per
-- | storage key, tagged with its room so a room can be read or cleared on its
-- | own. Each room also has a generation, which goes up whenever its records
-- | are replaced or deleted behind a page's back; a page that read the room
-- | under an older generation must not write.
-- |
-- | Every change to the database is a decision made here, inside one
-- | transaction, from what that transaction found
-- | (Domination.Capability.RoomDatabase performs it).
module Domination.Data.RoomRecord
  ( Decision(..)
  , Found
  , Generation
  , KeptRecord
  , KeptRoom
  , RoomRecord
  , Revision
  , databaseName
  , eraseDecision
  , flushDecision
  , generationOf
  , importDecision
  , noRevision
  , recordSize
  , verifiedImports
  ) where

import Prelude

import Data.Array (filter, nub)
import Data.Foldable (find)
import Data.Generic.Rep (class Generic)
import Data.Maybe (Maybe(..), maybe)
import Data.Show.Generic (genericShow)
import Data.String as String
import Effect.Aff (Milliseconds)

-- | `key` is the printed storage key, `room` the room's scope
-- | (Domination.Data.RoomScope), and `value` the JSON text exactly as
-- | localStorage held it.
type RoomRecord = { key :: String, room :: String, value :: String }

type Generation = { scope :: String, generation :: Int }

-- | What a transaction read before deciding.
type Found = { records :: Array RoomRecord, generations :: Array Generation }

-- | What a transaction writes; all of it commits, or none of it.
type Revision =
  { puts :: Array RoomRecord
  , deletes :: Array String
  , generations :: Array Generation
  }

-- | A record as the database holds it now. `savedAt` is when it was last
-- | written, since the epoch; a record that came from somewhere that keeps
-- | no time has none.
type KeptRecord = { key :: String, value :: String, savedAt :: Maybe Milliseconds }

-- | Some of the records the database keeps of one room, by the room's scope.
type KeptRoom = { room :: String, records :: Array KeptRecord }

data Decision = Commit Revision | Abandon

derive instance eqDecision :: Eq Decision
derive instance genericDecision :: Generic Decision _
instance showDecision :: Show Decision where
  show = genericShow

-- | The database's name within the origin, which other apps may share.
databaseName :: String
databaseName = "domination"

noRevision :: Revision
noRevision = { puts: [], deletes: [], generations: [] }

-- | A record's size as the Storage panel counts a localStorage entry.
recordSize :: forall r. { key :: String, value :: String | r } -> Int
recordSize { key, value } = String.length key + String.length value

-- | A room nobody has replaced or cleared yet is at generation 0.
generationOf :: String -> Array Generation -> Int
generationOf scope = maybe 0 _.generation <<< find ((_ == scope) <<< _.scope)

storedValue :: Found -> String -> Maybe String
storedValue { records } key = _.value <$> find ((_ == key) <<< _.key) records

isStored :: Found -> RoomRecord -> Boolean
isStored found { key, value } = storedValue found key == Just value

advance :: Found -> String -> Generation
advance { generations } scope = { scope, generation: generationOf scope generations + 1 }

-- | A page writes its changed records only while its room hasn't moved past
-- | the generation the page read it under. Generations only go up, so a
-- | database behind the page's is one the browser emptied: the page's copy is
-- | all that is left of the room, and it goes back with its generation.
flushDecision :: Generation -> Array RoomRecord -> Found -> Decision
flushDecision held@{ scope, generation } puts { generations } =
  case compare (generationOf scope generations) generation of
    EQ -> Commit noRevision { puts = puts }
    LT -> Commit noRevision { puts = puts, generations = [ held ] }
    GT -> Abandon

-- | Copies legacy records over whatever the database holds: a room key still
-- | in localStorage was written after the last import, which removed every
-- | key it copied. Rooms whose records change move to a new generation.
importDecision :: Array RoomRecord -> Found -> Revision
importDecision legacy found = noRevision
  { puts = changed
  , generations = advance found <$> nub (_.room <$> changed)
  }
  where
    changed = filter (not <<< isStored found) legacy

-- | The legacy records the database now holds exactly, which may leave
-- | localStorage.
verifiedImports :: Array RoomRecord -> Found -> Array RoomRecord
verifiedImports legacy found = filter (isStored found) legacy

-- | Deletes the records found, and moves their rooms to a new generation so
-- | that pages holding them reload instead of writing them back.
eraseDecision :: Found -> Revision
eraseDecision found = noRevision
  { deletes = _.key <$> found.records
  , generations = advance found <$> nub (_.room <$> found.records)
  }
