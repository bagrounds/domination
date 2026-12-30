-- | A Learning Bot's model and tuning as text a player can copy from one
-- | device and import on another.
module Domination.Data.AI.Learning.Transfer
  ( Transferred
  , exported
  , imported
  ) where

import Prelude

import Data.Argonaut.Core (stringify)
import Data.Argonaut.Decode.Class (decodeJson)
import Data.Argonaut.Decode.Error (JsonDecodeError(..))
import Data.Argonaut.Parser (jsonParser)
import Data.Bifunctor (lmap)
import Data.Either (Either)
import Data.String as String
import Domination.Data.AI.Learning (Model)
import Domination.Data.AI.Learning.Tuning (Tuning)
import Util (writeJson)

type Transferred = { model :: Model, tuning :: Tuning }

exported :: Transferred -> String
exported = writeJson

-- | The model and tuning in a text, or what is wrong with it. They are read
-- | as stored ones are.
imported :: String -> Either String Transferred
imported text = parsed >>= decodeJson >>> lmap explained
  where
    parsed = lmap (append "That isn't JSON: " <<< abridged) $ jsonParser text

-- | A decoding error in words, naming where in the text it is. A name given
-- | to an unexpected value is the reason it was refused.
explained :: JsonDecodeError -> String
explained = case _ of
  AtKey key inner -> key <> ": " <> explained inner
  AtIndex index inner -> "item " <> show (index + one) <> ": " <> explained inner
  Named reason (UnexpectedValue _) -> reason
  Named _ inner -> explained inner
  TypeMismatch expected -> "It should be of type " <> expected <> "."
  UnexpectedValue value -> "It can't be " <> abridged (stringify value) <> "."
  MissingValue -> "It is missing."

abridged :: String -> String
abridged text
  | String.length text > 80 = String.take 80 text <> "…"
  | otherwise = text
