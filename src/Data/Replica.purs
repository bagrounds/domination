-- | A page's own copy of its room's records. The page reads only this copy,
-- | so a read never waits, and remembers which records the database hasn't
-- | confirmed yet. Each write to the database sends every unconfirmed record
-- | at once, so a write that commits leaves the database equal to the copy as
-- | it was when that write began: never a mixture of older and newer records.
module Domination.Data.Replica
  ( Batch
  , Replica
  , hydrate
  , lookup
  , pending
  , resend
  , settle
  , unsaved
  , write
  ) where

import Prelude

import Control.Alternative (guard)
import Data.Array (mapMaybe)
import Data.Foldable (foldr)
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe)
import Data.Set as Set
import Data.Tuple (Tuple(..))

-- | `unconfirmed` holds, for each record changed since the database last
-- | confirmed it, the number of the write that changed it.
newtype Replica = Replica
  { values :: Map String String
  , unconfirmed :: Map String Int
  , writes :: Int
  }

-- | The records one database write carries, and the write numbers that tell
-- | whether they changed again before it was confirmed.
type Batch = Array { key :: String, value :: String, written :: Int }

hydrate :: forall r. Array { key :: String, value :: String | r } -> Replica
hydrate records = Replica
  { values: Map.fromFoldable $ (\{ key, value } -> Tuple key value) <$> records
  , unconfirmed: Map.empty
  , writes: 0
  }

lookup :: String -> Replica -> Maybe String
lookup key (Replica { values }) = Map.lookup key values

write :: String -> String -> Replica -> Replica
write key value (Replica replica) = Replica
  { values: Map.insert key value replica.values
  , unconfirmed: Map.insert key replica.writes replica.unconfirmed
  , writes: replica.writes + 1
  }

-- | Forgets every confirmation, for a database that may no longer hold what
-- | it confirmed: the next write carries the whole copy.
resend :: Replica -> Replica
resend (Replica replica) = Replica replica
  { unconfirmed = replica.writes <$ replica.values
  , writes = replica.writes + 1
  }

-- | Every record the database hasn't confirmed, as it is now.
pending :: Replica -> Batch
pending (Replica { values, unconfirmed }) = mapMaybe withValue $ Map.toUnfoldable unconfirmed
  where
    withValue (Tuple key written) = { key, value: _, written } <$> Map.lookup key values

-- | The database confirmed `batch`: its records are saved, except those
-- | written again since.
settle :: Batch -> Replica -> Replica
settle batch (Replica replica) = Replica replica
  { unconfirmed = foldr confirm replica.unconfirmed batch }
  where
    confirm { key, written } = Map.update (keepUnless written) key
    keepUnless written latest = latest <$ guard (latest /= written)

-- | The keys of the records the database hasn't confirmed.
unsaved :: Replica -> Array String
unsaved (Replica { unconfirmed }) = Set.toUnfoldable $ Map.keys unconfirmed
