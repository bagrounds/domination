-- | What a page keeps of the Learning Bot's game in its room, next to the
-- | saved game, so that a reload doesn't lose the game's lesson: the page
-- | opened next takes the game up where the last one left it, as long as
-- | the room's game is still the very state the checkpoint was made at.
module Domination.Data.AI.Learning.Checkpoint
  ( Checkpoint(..)
  , Fingerprint
  , Mark
  , Shown
  , checkpoint
  , fingerprint
  , markOf
  , resume
  ) where

import Prelude

import Data.Argonaut.Decode.Class (class DecodeJson, decodeJson)
import Data.Argonaut.Decode.Error (JsonDecodeError(..))
import Data.Argonaut.Encode.Class (class EncodeJson, encodeJson)
import Data.Either (Either(..))
import Data.Generic.Rep (class Generic)
import Data.Hashable (hash)
import Data.Maybe (Maybe(..), maybe)
import Data.Show.Generic (genericShow)
import Domination.Data.AI.Learning as Learning
import Domination.Data.AI.Learning.Episode (Episode(..))
import Domination.Data.Game (Game)
import Util (writeJson)

-- | Tells one game state from another reached in as many plays: one
-- | changed by another tab or device, or another game in the same room.
newtype Fingerprint = Fingerprint Int

derive newtype instance eqFingerprint :: Eq Fingerprint
derive newtype instance showFingerprint :: Show Fingerprint
derive newtype instance encodeJsonFingerprint :: EncodeJson Fingerprint
derive newtype instance decodeJsonFingerprint :: DecodeJson Fingerprint

fingerprint :: Game -> Fingerprint
fingerprint = Fingerprint <<< hash <<< writeJson

-- | The game state an episode was saved at, and how many games the model
-- | had learned then: a game the model has since learned from, before the
-- | checkpoint saying so was saved, isn't taken up to be learned again.
type Mark = { step :: Int, game :: Fingerprint, gamesLearned :: Int }

-- | A game state the page shows, with the games its model has learned.
type Shown = { step :: Int, game :: Game, gamesLearned :: Int }

markOf :: Shown -> Mark
markOf { step, game, gamesLearned } = { step, game: fingerprint game, gamesLearned }

-- | `Idle`: no game is being followed in this room.
data Checkpoint
  = Idle
  | Saved { mark :: Mark, episode :: Episode }

derive instance eqCheckpoint :: Eq Checkpoint
derive instance genericCheckpoint :: Generic Checkpoint _
instance showCheckpoint :: Show Checkpoint where
  show = genericShow

-- | The episode's decisions are measured in the model's features, so they
-- | are read back only under the model schema they were saved under.
instance encodeJsonCheckpoint :: EncodeJson Checkpoint where
  encodeJson saved = encodeJson
    { schema: Learning.schema
    , saved: case saved of
        Idle -> Nothing
        Saved held -> Just held
    }

instance decodeJsonCheckpoint :: DecodeJson Checkpoint where
  decodeJson json = decodeJson json >>= \({ schema, saved } :: { schema :: Int, saved :: Maybe { mark :: Mark, episode :: Episode } }) ->
    if schema == Learning.schema
    then Right $ maybe Idle Saved saved
    else Left $ Named ("learning checkpoint schema " <> show Learning.schema) $ UnexpectedValue json

-- | What to keep of an episode at the state shown. A page that follows no
-- | game keeps nothing.
checkpoint :: Shown -> Episode -> Checkpoint
checkpoint shown = case _ of
  NothingSeen -> Idle
  episode -> Saved { mark: markOf shown, episode }

-- | The episode a page takes up on showing a game state: the saved one
-- | when it was saved at that very state, and none otherwise.
resume :: Shown -> Checkpoint -> Episode
resume shown = case _ of
  Saved { mark, episode } | mark == markOf shown -> episode
  _ -> NothingSeen
