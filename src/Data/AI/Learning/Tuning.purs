-- | The numbers that govern how the Learning Bot plays and learns. A number
-- | is refused, with the reason, only where the arithmetic has no meaning.
-- | The screen and the tests both walk `parameters`, so a new parameter
-- | can't be shown without being checked.
module Domination.Data.AI.Learning.Tuning
  ( Numbers
  , Parameter
  , Refused
  , Tuning
  , advantageLimit
  , averagingRate
  , defaultTuning
  , learningRate
  , numbers
  , outcomeShare
  , parameters
  , scoreScale
  , shown
  , stepLimit
  , temperature
  , tuning
  , typed
  , weightLimit
  ) where

import Prelude

import Data.Argonaut.Decode.Class (class DecodeJson, decodeJson)
import Data.Argonaut.Decode.Error (JsonDecodeError(..))
import Data.Argonaut.Encode.Class (class EncodeJson)
import Data.Array (mapMaybe)
import Data.Array.NonEmpty (NonEmptyArray)
import Data.Array.NonEmpty as NEA
import Data.Bifunctor (lmap)
import Data.Either (Either(..), either)
import Data.Maybe (Maybe(..), maybe)
import Data.Number (isFinite)
import Data.Number.Format (toString)
import Data.Symbol (class IsSymbol, reflectSymbol)
import Domination.Data.AI.Learning.Preferences (amount)
import Prim.Row as Row
import Record as Record
import Type.Proxy (Proxy(..))

type Numbers =
  ( temperature :: Number
  , learningRate :: Number
  , averagingRate :: Number
  , advantageLimit :: Number
  , stepLimit :: Number
  , weightLimit :: Number
  , scoreScale :: Number
  , outcomeShare :: Number
  )

newtype Tuning = Tuning (Record Numbers)

derive newtype instance eqTuning :: Eq Tuning
derive newtype instance showTuning :: Show Tuning
derive newtype instance encodeJsonTuning :: EncodeJson Tuning

-- | A saved tuning goes through the same checks as typed numbers.
instance decodeJsonTuning :: DecodeJson Tuning where
  decodeJson json = decodeJson json >>= tuning >>> lmap (NEA.head >>> refusal)
    where
      refusal { name, reason } = AtKey name $ Named reason $ UnexpectedValue json

-- | How a device's Learning Bot plays and learns until its player says
-- | otherwise.
defaultTuning :: Tuning
defaultTuning = Tuning
  { temperature: 1.0
  , learningRate: 6.0
  , averagingRate: 0.1
  , advantageLimit: 1.5
  , stepLimit: 1.0
  , weightLimit: 8.0
  , scoreScale: 30.0
  , outcomeShare: 0.5
  }

-- | The name of a parameter whose number was refused, and why.
type Refused = { name :: String, reason :: String }

-- | The only way to make a tuning out of numbers: each has to be one that
-- | its parameter accepts.
tuning :: Record Numbers -> Either (NonEmptyArray Refused) Tuning
tuning wanted = maybe (Right unchecked) Left $ NEA.fromArray $ mapMaybe refusal parameters
  where
    unchecked = Tuning wanted
    refusal { name, get, set } =
      either (\reason -> Just { name, reason }) (const Nothing) $ set (get unchecked) defaultTuning

numbers :: Tuning -> Record Numbers
numbers (Tuning held) = held

temperature :: Tuning -> Number
temperature = numbers >>> _.temperature

learningRate :: Tuning -> Number
learningRate = numbers >>> _.learningRate

averagingRate :: Tuning -> Number
averagingRate = numbers >>> _.averagingRate

advantageLimit :: Tuning -> Number
advantageLimit = numbers >>> _.advantageLimit

stepLimit :: Tuning -> Number
stepLimit = numbers >>> _.stepLimit

weightLimit :: Tuning -> Number
weightLimit = numbers >>> _.weightLimit

scoreScale :: Tuning -> Number
scoreScale = numbers >>> _.scoreScale

outcomeShare :: Tuning -> Number
outcomeShare = numbers >>> _.outcomeShare

-- | One number of a tuning: what the screen calls it, what it does, what it
-- | accepts, how to read it, and what setting it makes of a tuning, or why
-- | the number is refused.
type Parameter =
  { name :: String
  , label :: String
  , explanation :: String
  , accepted :: String
  , get :: Tuning -> Number
  , set :: Number -> Tuning -> Either String Tuning
  }

type Range = { described :: String, holds :: Number -> Boolean }

aboveZero :: Range
aboveZero = { described: "above 0", holds: (_ > zero) }

zeroOrMore :: Range
zeroOrMore = { described: "0 or more", holds: (_ >= zero) }

aboveZeroUpToOne :: Range
aboveZeroUpToOne = { described: "above 0 and up to 1", holds: \number -> number > zero && number <= one }

zeroToOne :: Range
zeroToOne = { described: "from 0 to 1", holds: \number -> number >= zero && number <= one }

-- | The parameter kept under this field of a tuning.
parameter
  :: forall name others
  . IsSymbol name
  => Row.Cons name Number others Numbers
  => Proxy name
  -> { label :: String, explanation :: String, range :: Range }
  -> Parameter
parameter field { label, explanation, range } =
  { name: reflectSymbol field
  , label
  , explanation
  , accepted: range.described
  , get: numbers >>> Record.get field
  , set: \number (Tuning held) -> checked number <#> \accepted -> Tuning $ Record.set field accepted held
  }
  where
    checked number
      | not $ isFinite number = Left "It must be a finite number."
      | range.holds number = Right number
      | otherwise = Left $ "It must be " <> range.described <> "."

parameters :: Array Parameter
parameters =
  [ parameter (Proxy :: Proxy "temperature")
      { label: "Temperature"
      , explanation: "How random its play is: lower picks the best-scoring play more often."
      , range: aboveZero
      }
  , parameter (Proxy :: Proxy "learningRate")
      { label: "Learning rate"
      , explanation: "How far one game moves the weights. At 0 it learns nothing from a game but what to expect."
      , range: zeroOrMore
      }
  , parameter (Proxy :: Proxy "averagingRate")
      { label: "Averaging rate"
      , explanation: "How quickly it forgets how older games went: 0.1 is roughly the last ten games."
      , range: aboveZeroUpToOne
      }
  , parameter (Proxy :: Proxy "advantageLimit")
      { label: "Advantage limit"
      , explanation: "The most any one game counts, in typical games better or worse than expected."
      , range: aboveZero
      }
  , parameter (Proxy :: Proxy "stepLimit")
      { label: "Step limit"
      , explanation: "The furthest one game moves any one weight."
      , range: aboveZero
      }
  , parameter (Proxy :: Proxy "weightLimit")
      { label: "Weight limit"
      , explanation: "The furthest any weight gets from zero, so no one feature decides every play for good."
          <> " The next game it learns from brings back any weight already further out."
      , range: aboveZero
      }
  , parameter (Proxy :: Proxy "scoreScale")
      { label: "Score scale"
      , explanation: "The score that earns about three quarters of the score's share of the reward."
      , range: aboveZero
      }
  , parameter (Proxy :: Proxy "outcomeShare")
      { label: "Outcome share"
      , explanation: "How much of the reward is for winning or losing; the rest is for its own score."
      , range: zeroToOne
      }
  ]

-- | A parameter's number as its field shows it, which can be typed back.
shown :: Parameter -> Tuning -> String
shown { get } = get >>> toString

-- | The tuning with this text typed into the parameter's field.
typed :: Parameter -> String -> Tuning -> Either String Tuning
typed { set } text held = amount text >>= flip set held
