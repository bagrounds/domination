-- | Sparse vectors over named dimensions: the features of a play and the
-- | weights that score them. A dimension a vector doesn't name is zero, so
-- | weights learned before a feature existed still score plays that have it.
module Domination.Data.AI.Learning.Vector
  ( Vector
  , clampedTo
  , component
  , dimensions
  , dot
  , fromEntries
  , largest
  , minus
  , scale
  , shortenedTo
  , toEntries
  ) where

import Prelude

import Control.Monad.ST as ST
import Data.Argonaut.Decode.Class (class DecodeJson, decodeJson)
import Data.Argonaut.Encode.Class (class EncodeJson)
import Data.Maybe (fromMaybe)
import Data.Number (abs)
import Data.Tuple (Tuple(..))
import Foreign.Object (Object)
import Foreign.Object as Object
import Foreign.Object.ST as STObject

newtype Vector = Vector (Object Number)

derive newtype instance eqVector :: Eq Vector
derive newtype instance showVector :: Show Vector
derive newtype instance encodeJsonVector :: EncodeJson Vector

instance decodeJsonVector :: DecodeJson Vector where
  decodeJson = map withoutZeros <<< decodeJson

instance semigroupVector :: Semigroup Vector where
  append (Vector a) (Vector b) = withoutZeros $ Object.unionWith (+) a b

instance monoidVector :: Monoid Vector where
  mempty = Vector Object.empty

withoutZeros :: Object Number -> Vector
withoutZeros = Vector <<< Object.filter (_ /= zero)

-- | Entries naming the same dimension add up, however many there are.
fromEntries :: Array (Tuple String Number) -> Vector
fromEntries entries = withoutZeros $ Object.runST do
  sums <- STObject.new
  ST.foreach entries \(Tuple dimension value) -> do
    held <- STObject.peek dimension sums
    void $ STObject.poke dimension (value + fromMaybe zero held) sums
  pure sums

toEntries :: Vector -> Array (Tuple String Number)
toEntries (Vector entries) = Object.toUnfoldable entries

dimensions :: Vector -> Array String
dimensions (Vector entries) = Object.keys entries

component :: String -> Vector -> Number
component dimension (Vector entries) = fromMaybe zero $ Object.lookup dimension entries

scale :: Number -> Vector -> Vector
scale factor (Vector entries) = withoutZeros $ (_ * factor) <$> entries

minus :: Vector -> Vector -> Vector
minus a b = a <> scale (-one) b

dot :: Vector -> Vector -> Number
dot (Vector a) b = Object.fold (\total dimension value -> total + value * component dimension b) zero a

-- | How far the vector reaches along the dimension it reaches furthest.
largest :: Vector -> Number
largest (Vector entries) = Object.fold (\furthest _ value -> max furthest $ abs value) zero entries

-- | The same direction, reaching no further than `limit` along any dimension.
shortenedTo :: Number -> Vector -> Vector
shortenedTo limit vector =
  if largest vector > limit
  then scale (limit / largest vector) vector
  else vector

-- | Every component held within `limit` of zero.
clampedTo :: Number -> Vector -> Vector
clampedTo limit (Vector entries) = Vector $ clamp (-limit) limit <$> entries
