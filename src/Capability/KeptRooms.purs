-- | What this browser keeps of every room, for the home screen: read from
-- | the game database, or, on a page that has none, from the room state
-- | localStorage holds (Domination.Capability.RoomStore tells which pages
-- | those are).
module Domination.Capability.KeptRooms
  ( Doors
  , keptRooms
  ) where

import Prelude

import Data.Either (Either, either)
import Domination.Capability.RoomDatabase (Connection)
import Domination.Capability.RoomDatabase as RoomDatabase
import Domination.Capability.RoomStore (Legacy)
import Domination.Data.Home (keptIn, keptKeys)
import Domination.Data.RoomRecord (KeptRoom)
import Domination.Data.StorageError (BrowserFailure)
import Effect.Aff (Aff)
import Effect.Class (liftEffect)

-- | The ways to the game database: `shared` gives the page's one
-- | connection, `own` opens another.
type Doors =
  { shared :: Aff (Either BrowserFailure Connection)
  , own :: Aff (Either BrowserFailure Connection)
  }

-- | A browser can close the page's connection behind its back; the rooms
-- | are then read on a connection opened for it, which is closed after.
keptRooms :: Doors -> Legacy -> Aff (Array KeptRoom)
keptRooms { shared, own } legacy = shared >>= either (const inLocalStorage) \connection ->
  kept connection >>= either (const onItsOwn) pure
  where
    kept = flip RoomDatabase.rooms keptKeys
    onItsOwn = own >>= either (const $ pure []) \connection ->
      either (const []) identity <$> kept connection <* liftEffect (RoomDatabase.discard connection)
    inLocalStorage = liftEffect $ keptIn <$> legacy.snapshot
