-- | What this browser keeps of every room, for the home screen: read from
-- | the game database, or, in a browser whose rooms never moved there, from
-- | the room state localStorage holds (Domination.Capability.RoomStore).
module Domination.Capability.KeptRooms
  ( Doors
  , keptRooms
  ) where

import Prelude

import Data.Either (Either(..), either)
import Domination.Capability.RoomDatabase (Connection)
import Domination.Capability.RoomDatabase as RoomDatabase
import Domination.Capability.RoomStore (Legacy)
import Domination.Data.Home (keptIn, keptKeys)
import Domination.Data.RoomRecord (KeptRoom)
import Domination.Data.StorageError (BrowserFailure, describeBrowserFailure)
import Effect.Aff (Aff)
import Effect.Class (liftEffect)
import Util (mapLeft)

-- | The ways to the game database: `shared` gives the page's one
-- | connection, `own` opens another.
type Doors =
  { shared :: Aff (Either BrowserFailure Connection)
  , own :: Aff (Either BrowserFailure Connection)
  }

-- | `Left` tells why the rooms can't be read. A browser can close the
-- | page's connection behind its back, and the page's next save replaces
-- | it; until then the rooms are read on a connection opened for the
-- | reading, and closed after it.
keptRooms :: Doors -> Legacy -> Aff (Either String (Array KeptRoom))
keptRooms { shared, own } legacy = mapLeft describeBrowserFailure
  <$> (shared >>= either withoutDatabase onShared)
  where
    kept = flip RoomDatabase.rooms keptKeys
    onShared connection = kept connection >>= either (const onItsOwn) (pure <<< Right)
    onItsOwn = own >>= either (pure <<< Left) \connection ->
      kept connection <* liftEffect (RoomDatabase.discard connection)
    withoutDatabase failure = liftEffect $ legacy.moved >>=
      if _ then pure $ Left failure else Right <<< keptIn <$> legacy.snapshot
