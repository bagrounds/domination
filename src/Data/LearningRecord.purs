-- | What the game database's `learning` store holds, as the database sees
-- | it: keys and JSON texts. Domination.Data.AI.Learning.Archive gives them
-- | their meaning.
module Domination.Data.LearningRecord
  ( Changes
  , Stored
  , modelKey
  , noChanges
  , storedSize
  ) where

import Prelude

import Data.Foldable (sum)
import Data.String as String

type Stored = { key :: String, value :: String }

-- | What one write does to the store; all of it commits, or none of it.
type Changes = { puts :: Array Stored, deletes :: Array String }

noChanges :: Changes
noChanges = { puts: [], deletes: [] }

modelKey :: String
modelKey = "model"

-- | Records' size as the Storage panel counts it.
storedSize :: Array Stored -> Int
storedSize = sum <<< map \{ key, value } -> String.length key + String.length value
