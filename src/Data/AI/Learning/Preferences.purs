-- | The Learning tab's own settings. Each is a number the player types;
-- | a value is refused, with the reason, only where it has no meaning.
-- | The screen and the tests both walk `settings`, so a new setting can't
-- | be shown without being checked.
module Domination.Data.AI.Learning.Preferences
  ( ChartBlock
  , DecimalPlaces
  , JournalLength
  , Preferences
  , Setting
  , Threshold
  , amount
  , blockSize
  , decimalPlaces
  , defaults
  , fixed
  , gamesPerPoint
  , lessonCount
  , lessonsKept
  , placeCount
  , reaches
  , restored
  , settings
  , smallestListed
  , smallestStored
  ) where

import Prelude

import Data.Argonaut.Decode.Class (class DecodeJson, decodeJson)
import Data.Argonaut.Decode.Error (JsonDecodeError(..))
import Data.Argonaut.Encode.Class (class EncodeJson, encodeJson)
import Data.Bifunctor (lmap)
import Data.Either (Either(..), either, note)
import Data.Foldable (foldM)
import Data.Int as Int
import Data.Number (abs)
import Data.Number as Number
import Data.Number.Format (toStringWith)
import Data.Number.Format as Format
import Data.String (trim)
import Data.String.Regex (Regex, test)
import Data.String.Regex.Flags (noFlags)
import Data.String.Regex.Unsafe (unsafeRegex)

-- | How many lessons the journal keeps.
newtype JournalLength = JournalLength Int

-- | How many digits follow the decimal point of a number shown.
newtype DecimalPlaces = DecimalPlaces Int

-- | The smallest change to a weight that still counts.
newtype Threshold = Threshold Number

-- | How many games make one point of the wins chart.
newtype ChartBlock = ChartBlock Int

derive newtype instance eqJournalLength :: Eq JournalLength
derive newtype instance showJournalLength :: Show JournalLength
derive newtype instance eqDecimalPlaces :: Eq DecimalPlaces
derive newtype instance showDecimalPlaces :: Show DecimalPlaces
derive newtype instance eqThreshold :: Eq Threshold
derive newtype instance showThreshold :: Show Threshold
derive newtype instance eqChartBlock :: Eq ChartBlock
derive newtype instance showChartBlock :: Show ChartBlock

newtype Preferences = Preferences
  { lessonsKept :: JournalLength
  , smallestListed :: Threshold
  , smallestStored :: Threshold
  , decimalPlaces :: DecimalPlaces
  , gamesPerPoint :: ChartBlock
  }

derive newtype instance eqPreferences :: Eq Preferences
derive newtype instance showPreferences :: Show Preferences

defaults :: Preferences
defaults = Preferences
  { lessonsKept: JournalLength 200
  , smallestListed: Threshold 0.001
  , smallestStored: Threshold 0.001
  , decimalPlaces: DecimalPlaces 3
  , gamesPerPoint: ChartBlock 10
  }

lessonsKept :: Preferences -> JournalLength
lessonsKept (Preferences preferences) = preferences.lessonsKept

smallestListed :: Preferences -> Threshold
smallestListed (Preferences preferences) = preferences.smallestListed

smallestStored :: Preferences -> Threshold
smallestStored (Preferences preferences) = preferences.smallestStored

decimalPlaces :: Preferences -> DecimalPlaces
decimalPlaces (Preferences preferences) = preferences.decimalPlaces

gamesPerPoint :: Preferences -> ChartBlock
gamesPerPoint (Preferences preferences) = preferences.gamesPerPoint

lessonCount :: JournalLength -> Int
lessonCount (JournalLength count) = count

placeCount :: DecimalPlaces -> Int
placeCount (DecimalPlaces places) = places

blockSize :: ChartBlock -> Int
blockSize (ChartBlock games) = games

-- | Whether a change is large enough to count.
reaches :: Threshold -> Number -> Boolean
reaches (Threshold least) change = abs change >= least

-- | A number as the Learning tab shows it.
fixed :: DecimalPlaces -> Number -> String
fixed (DecimalPlaces places) = toStringWith $ Format.fixed places

-- | One setting: what the screen calls it, what it accepts, how it reads
-- | now, and what typing a value makes of the settings, or why the value
-- | is refused.
type Setting =
  { name :: String
  , label :: String
  , accepted :: String
  , shown :: Preferences -> String
  , typed :: String -> Preferences -> Either String Preferences
  }

settings :: Array Setting
settings =
  [ { name: "lessonsKept"
    , label: "Lessons kept"
    , accepted: "a whole number, 0 or more; 0 keeps none"
    , shown: lessonsKept >>> lessonCount >>> show
    , typed: \text (Preferences preferences) ->
        whole text >>= atLeast 0 <#> \count -> Preferences preferences { lessonsKept = JournalLength count }
    }
  , { name: "smallestListed"
    , label: "Smallest change listed in a lesson"
    , accepted: "0 or more; 0 lists every weight that moved"
    , shown: smallestListed >>> \(Threshold least) -> show least
    , typed: \text (Preferences preferences) ->
        amount text >>= notNegative <#> \least -> Preferences preferences { smallestListed = Threshold least }
    }
  , { name: "smallestStored"
    , label: "Smallest change stored with a lesson"
    , accepted: "0 or more; 0 stores every weight that moved"
    , shown: smallestStored >>> \(Threshold least) -> show least
    , typed: \text (Preferences preferences) ->
        amount text >>= notNegative <#> \least -> Preferences preferences { smallestStored = Threshold least }
    }
  , { name: "decimalPlaces"
    , label: "Decimal places shown"
    , accepted: "a whole number from 0 to 10"
    , shown: decimalPlaces >>> placeCount >>> show
    , typed: \text (Preferences preferences) ->
        whole text >>= atLeast 0 >>= atMost 10 <#> \places -> Preferences preferences { decimalPlaces = DecimalPlaces places }
    }
  , { name: "gamesPerPoint"
    , label: "Games per point on the wins chart"
    , accepted: "a whole number, 1 or more"
    , shown: gamesPerPoint >>> blockSize >>> show
    , typed: \text (Preferences preferences) ->
        whole text >>= atLeast 1 <#> \games -> Preferences preferences { gamesPerPoint = ChartBlock games }
    }
  ]

wholePattern :: Regex
wholePattern = unsafeRegex "^-?[0-9]+$" noFlags

amountPattern :: Regex
amountPattern = unsafeRegex "^-?([0-9]+\\.?[0-9]*|\\.[0-9]+)([eE][-+]?[0-9]+)?$" noFlags

whole :: String -> Either String Int
whole text
  | test wholePattern (trim text) = note "That whole number is too large." $ Int.fromString $ trim text
  | otherwise = Left "Type a whole number."

-- | The number a text spells out, or why it isn't one.
amount :: String -> Either String Number
amount text
  | test amountPattern (trim text) = note "That number is too large." $ Number.fromString $ trim text
  | otherwise = Left "Type a number."

atLeast :: Int -> Int -> Either String Int
atLeast least number
  | number >= least = Right number
  | otherwise = Left $ "It must be " <> show least <> " or more."

atMost :: Int -> Int -> Either String Int
atMost most number
  | number <= most = Right number
  | otherwise = Left $ "It must be " <> show most <> " or less."

notNegative :: Number -> Either String Number
notNegative number
  | number >= zero = Right number
  | otherwise = Left "It must be 0 or more."

type Saved =
  { lessonsKept :: Int
  , smallestListed :: Number
  , smallestStored :: Number
  , decimalPlaces :: Int
  , gamesPerPoint :: Int
  }

instance encodeJsonPreferences :: EncodeJson Preferences where
  encodeJson preferences = encodeJson (saved :: Saved)
    where
      saved =
        { lessonsKept: lessonCount $ lessonsKept preferences
        , smallestListed: least $ smallestListed preferences
        , smallestStored: least $ smallestStored preferences
        , decimalPlaces: placeCount $ decimalPlaces preferences
        , gamesPerPoint: blockSize $ gamesPerPoint preferences
        }
      least (Threshold number) = number

-- | Saved settings go through the same checks as typed ones.
instance decodeJsonPreferences :: DecodeJson Preferences where
  decodeJson json = decodeJson json >>= \(saved :: Saved) ->
    lmap (flip Named $ UnexpectedValue json) $ restored
      [ { name: "lessonsKept", text: show saved.lessonsKept }
      , { name: "smallestListed", text: show saved.smallestListed }
      , { name: "smallestStored", text: show saved.smallestStored }
      , { name: "decimalPlaces", text: show saved.decimalPlaces }
      , { name: "gamesPerPoint", text: show saved.gamesPerPoint }
      ]

-- | The default settings with each of the values typed into the setting it
-- | names, or the first refusal.
restored :: Array { name :: String, text :: String } -> Either String Preferences
restored = foldM typedInto defaults
  where
    typedInto preferences { name, text } = either (Left <<< append (name <> ": ")) Right
      $ foldM (\held setting -> if setting.name == name then setting.typed text held else Right held) preferences settings
