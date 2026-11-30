-- | How storage keys map onto the game database: which room a key belongs
-- | to, the record that holds its value, and which localStorage entries are
-- | room state from before the database.
module Domination.Data.RoomScope
  ( LegacyEntry
  , legacyRecords
  , recordAt
  , roomScope
  , scopeOf
  , scopeRoom
  ) where

import Prelude

import Data.Array (mapMaybe)
import Data.Foldable (find)
import Data.Maybe (Maybe(..))
import Domination.Data.Room (Room(..), roomCode, unRoomCode)
import Domination.Data.RoomRecord (RoomRecord)
import Domination.Data.StorageKey (StorageKey(..), parseKey, printKey)

-- | A localStorage entry, by name and value.
type LegacyEntry = { name :: String, value :: String }

-- | `*` can never be a room code, so the global room has a scope of its own.
globalScope :: String
globalScope = "*"

roomScope :: Room -> String
roomScope = case _ of
  GlobalRoom -> globalScope
  GameRoom code -> unRoomCode code

-- | The inverse of `roomScope`: only the exact strings it produces parse.
scopeRoom :: String -> Maybe Room
scopeRoom scope
  | scope == globalScope = Just GlobalRoom
  | otherwise = GameRoom <$> find ((_ == scope) <<< unRoomCode) (roomCode scope)

-- | The scope of the room a key belongs to; device keys belong to none.
scopeOf :: StorageKey -> Maybe String
scopeOf = case _ of
  InRoom room _ -> Just $ roomScope room
  OnDevice _ -> Nothing

-- | The record that keeps `value` at a room key; device keys have none.
recordAt :: StorageKey -> String -> Maybe RoomRecord
recordAt storageKey value = { key: printKey storageKey, room: _, value } <$> scopeOf storageKey

-- | The localStorage entries that are room state, as records. Only names
-- | Domination writes are claimed: an origin can hold other apps' entries.
legacyRecords :: Array LegacyEntry -> Array RoomRecord
legacyRecords = mapMaybe \{ name, value } -> parseKey name >>= flip recordAt value
