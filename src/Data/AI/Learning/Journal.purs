-- | The Learning Bot's lesson history: what each game it learned from
-- | changed, newest first, never more lessons than the player asked to keep.
module Domination.Data.AI.Learning.Journal
  ( Change
  , Entry(..)
  , Journal
  , Shortened
  , changeSize
  , entries
  , entry
  , fromEntries
  , latest
  , lessonNumbered
  , nextSerial
  , noLessons
  , record
  , rewards
  , serialOf
  , shorten
  , split
  , winBlocks
  ) where

import Prelude

import Data.Argonaut.Decode.Class (class DecodeJson, decodeJson)
import Data.Argonaut.Decode.Error (JsonDecodeError(..))
import Data.Argonaut.Encode.Class (class EncodeJson, encodeJson)
import Data.Array (drop, filter, find, head, length, nub, null, partition, reverse, sortWith, take)
import Data.Either (Either(..))
import Data.Foldable (maximum)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Newtype (class Newtype, unwrap)
import Data.Number (abs)
import Data.Traversable (traverse)
import Domination.Data.AI.Learning (Model, Outcome(..), Study, gamesLearned, schema, weights)
import Domination.Data.AI.Learning.Preferences (ChartBlock, JournalLength, Threshold, blockSize, lessonCount, reaches)
import Domination.Data.AI.Learning.Tuning (Tuning, defaultTuning)
import Domination.Data.AI.Learning.Vector (component, dimensions)

-- | One weight a lesson moved.
type Change = { name :: String, before :: Number, after :: Number }

changeSize :: Change -> Number
changeSize { before, after } = abs $ after - before

-- | A lesson as it is kept. `serial` orders lessons on this device.
-- | `game` is how many games the model had learned once it had this one.
-- | `moved` counts every weight the lesson moved; `changes` holds those
-- | large enough to store, largest first. `tuning` is what the lesson was
-- | learned under.
newtype Entry = Entry
  { serial :: Int
  , learnedAt :: Number
  , game :: Int
  , outcome :: Outcome
  , score :: Int
  , decisions :: Int
  , reward :: Number
  , expected :: Number
  , typicalSurprise :: Number
  , advantage :: { wanted :: Number, used :: Number }
  , stepShortened :: Boolean
  , moved :: Int
  , changes :: Array Change
  , pinned :: Array String
  , tuning :: Tuning
  }

derive instance newtypeEntry :: Newtype Entry _
derive newtype instance eqEntry :: Eq Entry
derive newtype instance showEntry :: Show Entry

-- | Lessons kept before there was tuning don't name theirs.
type SavedEntry =
  { schema :: Int
  , serial :: Int
  , learnedAt :: Number
  , game :: Int
  , outcome :: Outcome
  , score :: Int
  , decisions :: Int
  , reward :: Number
  , expected :: Number
  , typicalSurprise :: Number
  , advantage :: { wanted :: Number, used :: Number }
  , stepShortened :: Boolean
  , moved :: Int
  , changes :: Array Change
  , pinned :: Array String
  , tuning :: Maybe Tuning
  }

-- | A lesson's changes name the model's features, so a lesson is read back
-- | only under the model schema it was kept under.
instance encodeJsonEntry :: EncodeJson Entry where
  encodeJson (Entry kept) = encodeJson (saved :: SavedEntry)
    where
      saved =
        { schema
        , serial: kept.serial
        , learnedAt: kept.learnedAt
        , game: kept.game
        , outcome: kept.outcome
        , score: kept.score
        , decisions: kept.decisions
        , reward: kept.reward
        , expected: kept.expected
        , typicalSurprise: kept.typicalSurprise
        , advantage: kept.advantage
        , stepShortened: kept.stepShortened
        , moved: kept.moved
        , changes: kept.changes
        , pinned: kept.pinned
        , tuning: Just kept.tuning
        }

instance decodeJsonEntry :: DecodeJson Entry where
  decodeJson json = decodeJson json >>= \(saved :: SavedEntry) ->
    if saved.schema == schema
    then Right $ Entry
      { serial: saved.serial
      , learnedAt: saved.learnedAt
      , game: saved.game
      , outcome: saved.outcome
      , score: saved.score
      , decisions: saved.decisions
      , reward: saved.reward
      , expected: saved.expected
      , typicalSurprise: saved.typicalSurprise
      , advantage: saved.advantage
      , stepShortened: saved.stepShortened
      , moved: saved.moved
      , changes: saved.changes
      , pinned: saved.pinned
      , tuning: fromMaybe defaultTuning saved.tuning
      }
    else Left $ Named ("lesson schema " <> show schema) $ UnexpectedValue json

serialOf :: Entry -> Int
serialOf = _.serial <<< unwrap

-- | What to keep of a lesson: its working, and the weights that differ
-- | between the model before it and the model after it by `stored` or more.
entry :: Threshold -> { serial :: Int, learnedAt :: Number } -> Model -> Study -> Entry
entry stored { serial, learnedAt } before study = Entry
  { serial
  , learnedAt
  , game: gamesLearned study.model
  , outcome: study.verdict.outcome
  , score: study.verdict.score
  , decisions: study.decisions
  , reward: study.reward
  , expected: study.expected
  , typicalSurprise: study.typicalSurprise
  , advantage: study.advantage
  , stepShortened: study.step.wanted /= study.step.used
  , moved: length moves
  , changes: filter (reaches stored <<< changeSize) moves
  , pinned: study.pinned
  , tuning: study.tuning
  }
  where
    moves = sortWith (negate <<< changeSize)
      $ filter (\{ before: was, after } -> was /= after)
      $ nub (dimensions (weights before) <> dimensions (weights study.model)) <#> \name ->
          { name, before: component name $ weights before, after: component name $ weights study.model }

-- | A lesson's stored changes: those large enough to list, and the rest.
split :: Threshold -> Entry -> { listed :: Array Change, smaller :: Array Change }
split listedFrom (Entry { changes }) = { listed: yes, smaller: no }
  where
    { yes, no } = partition (reaches listedFrom <<< changeSize) changes

-- | Lessons, newest first.
newtype Journal = Journal (Array Entry)

derive newtype instance eqJournal :: Eq Journal
derive newtype instance showJournal :: Show Journal
derive newtype instance encodeJsonJournal :: EncodeJson Journal

instance decodeJsonJournal :: DecodeJson Journal where
  decodeJson json = decodeJson json >>= traverse decodeJson <#> ordered

noLessons :: Journal
noLessons = Journal []

entries :: Journal -> Array Entry
entries (Journal kept) = kept

latest :: Journal -> Maybe Entry
latest = head <<< entries

lessonNumbered :: Int -> Journal -> Maybe Entry
lessonNumbered serial = find (serialOf >>> eq serial) <<< entries

-- | A serial no kept lesson has.
nextSerial :: Journal -> Int
nextSerial = maybe one (_ + one) <<< maximum <<< map serialOf <<< entries

ordered :: Array Entry -> Journal
ordered = Journal <<< sortWith (negate <<< serialOf)

-- | A journal and the serials of the lessons it let go of.
type Shortened = { journal :: Journal, dropped :: Array Int }

-- | Keeps the newest lessons, as many as asked for.
shorten :: JournalLength -> Journal -> Shortened
shorten kept (Journal held) =
  { journal: Journal $ take (lessonCount kept) held
  , dropped: serialOf <$> drop (lessonCount kept) held
  }

fromEntries :: JournalLength -> Array Entry -> Shortened
fromEntries kept = shorten kept <<< ordered

record :: JournalLength -> Entry -> Journal -> Shortened
record kept lesson (Journal held) = fromEntries kept $ [ lesson ] <> held

-- | The reward of each kept game, oldest first.
rewards :: Journal -> Array Number
rewards = map (_.reward <<< unwrap) <<< reverse <<< entries

-- | How many games each block of kept games held and how many of them the
-- | bot won, oldest first.
winBlocks :: ChartBlock -> Journal -> Array { games :: Int, wins :: Int }
winBlocks block = blocks <<< reverse <<< entries
  where
    size = max one $ blockSize block
    blocks games
      | null games = []
      | otherwise = [ counted $ take size games ] <> blocks (drop size games)
    counted games =
      { games: length games
      , wins: length $ filter ((_ == Won) <<< _.outcome <<< unwrap) games
      }
