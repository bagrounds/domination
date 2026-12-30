-- | What one page has followed of the Learning Bot's current game. The bot
-- | learns from a game this page followed from its first state, with the
-- | bot in one seat throughout. Undoing is fine: the decisions made after
-- | the state returned to are dropped. A page that joins a game late, or
-- | misses plays, holds only part of the bot's decisions, so that game
-- | doesn't count, and the page can say why.
-- |
-- | Decisions older than Undo reaches are settled: added up into one, so an
-- | episode stays the same size however long its game runs, and can be
-- | saved after every play (Domination.Data.AI.Learning.Checkpoint).
module Domination.Data.AI.Learning.Episode
  ( Conclusion(..)
  , Decided
  , Episode(..)
  , Following
  , Gap(..)
  , Moment
  , Report(..)
  , Settled
  , begun
  , describe
  , forget
  , observe
  , record
  , report
  ) where

import Prelude

import Control.Alt ((<|>))
import Data.Argonaut.Core (Json)
import Data.Argonaut.Decode.Class (class DecodeJson, decodeJson)
import Data.Argonaut.Decode.Error (JsonDecodeError(..))
import Data.Argonaut.Encode.Class (class EncodeJson, encodeJson)
import Data.Array (filter, find, foldl, length, null, partition, snoc)
import Data.Either (Either(..), note)
import Data.Generic.Rep (class Generic)
import Data.Maybe (Maybe(..))
import Data.Show.Generic (genericShow)
import Domination.Data.AI.Learning (Experience)
import Domination.Data.Undo (historySlots)

-- | Why a game doesn't count.
data Gap
  = JoinedLate
  | SkippedPlays
  | ChangedSeats
  | ForgotMidGame
  | NothingDecided
  | RewoundPastUndo

derive instance eqGap :: Eq Gap
derive instance genericGap :: Generic Gap _
instance showGap :: Show Gap where
  show = genericShow

allGaps :: Array Gap
allGaps = [ JoinedLate, SkippedPlays, ChangedSeats, ForgotMidGame, NothingDecided, RewoundPastUndo ]

instance encodeJsonGap :: EncodeJson Gap where
  encodeJson = encodeJson <<< show

instance decodeJsonGap :: DecodeJson Gap where
  decodeJson json = decodeJson json >>= \name ->
    note (Named "gap" $ UnexpectedValue json) $ find (show >>> eq name) allGaps

-- | `NothingSeen`: no game with a Learning Bot is in progress on this page.
data Episode
  = NothingSeen
  | Unfollowed Gap
  | Followed Following

-- | `decisions`: what each of the bot's plays that Undo can still take back
-- | taught, with the step it was made from. `settled`: the plays before
-- | those, which no Undo reaches.
type Following =
  { step :: Int
  , seat :: Int
  , settled :: Settled
  , decisions :: Array Decided
  }

type Decided = { step :: Int, experience :: Experience }

-- | The bot's plays from before step `before`, added up: how many there
-- | were and what they taught.
type Settled = { before :: Int, plays :: Int, experience :: Experience }

derive instance eqEpisode :: Eq Episode
derive instance genericEpisode :: Generic Episode _
instance showEpisode :: Show Episode where
  show = genericShow

instance encodeJsonEpisode :: EncodeJson Episode where
  encodeJson = case _ of
    NothingSeen -> encodeJson { seen: false }
    Unfollowed gap -> encodeJson { unfollowed: gap }
    Followed following -> encodeJson { followed: following }

instance decodeJsonEpisode :: DecodeJson Episode where
  decodeJson json = followedFrom json <|> unfollowedFrom json <|> nothingSeenFrom json

followedFrom :: Json -> Either JsonDecodeError Episode
followedFrom json = decodeJson json >>= \({ followed } :: { followed :: Following }) ->
  if followed.step >= zero && followed.settled.plays >= zero
  then Right $ Followed followed
  else Left $ Named "followed" $ UnexpectedValue json

unfollowedFrom :: Json -> Either JsonDecodeError Episode
unfollowedFrom json = decodeJson json <#> \({ unfollowed } :: { unfollowed :: Gap }) -> Unfollowed unfollowed

nothingSeenFrom :: Json -> Either JsonDecodeError Episode
nothingSeenFrom json = decodeJson json >>= \({ seen } :: { seen :: Boolean }) ->
  if seen then Left (Named "seen" $ UnexpectedValue json) else Right NothingSeen

-- | A game followed from its first state, in which the bot has yet to play.
begun :: Int -> Episode
begun seat = Followed
  { step: zero
  , seat
  , settled: { before: zero, plays: zero, experience: mempty }
  , decisions: []
  }

-- | A game state as the page shows it: how many plays led to it, the seat
-- | the Learning Bot holds there, when there is one, and whether the game
-- | is over.
type Moment = { step :: Int, seat :: Maybe Int, over :: Boolean }

-- | How a followed game ended for the bot's learning.
data Conclusion
  = Learned { seat :: Int, experience :: Experience }
  | NotLearned Gap

derive instance eqConclusion :: Eq Conclusion
derive instance genericConclusion :: Generic Conclusion _
instance showConclusion :: Show Conclusion where
  show = genericShow

-- | The page shows a game state. A game that ends is concluded once: a
-- | finished game shown again, or first shown already finished, says
-- | nothing more.
observe :: Moment -> Episode -> { episode :: Episode, conclusion :: Maybe Conclusion }
observe moment@{ over } episode = case over, episode of
  false, _ -> { episode: follow moment episode, conclusion: Nothing }
  true, NothingSeen -> { episode: NothingSeen, conclusion: Nothing }
  true, _ -> { episode: NothingSeen, conclusion: conclude $ follow moment episode }

follow :: Moment -> Episode -> Episode
follow { step, seat: currentSeat } episode = case currentSeat, episode of
  Nothing, _ -> NothingSeen
  Just seat, _ | step == zero -> begun seat
  Just seat, Followed followed | seat == followed.seat && step < followed.settled.before -> Unfollowed RewoundPastUndo
  Just seat, Followed followed | seat == followed.seat && step <= followed.step + one ->
    Followed $ settle followed { step = step, decisions = filter (_.step >>> (_ < step)) followed.decisions }
  Just seat, Followed followed -> Unfollowed $ if seat == followed.seat then SkippedPlays else ChangedSeats
  Just _, Unfollowed gap -> Unfollowed gap
  Just _, NothingSeen -> Unfollowed JoinedLate

-- | Undo goes back no further than `historySlots` steps, so the decisions
-- | made before then stand whatever is undone.
settle :: Following -> Following
settle followed = followed
  { settled =
      { before
      , plays: followed.settled.plays + length standing.yes
      , experience: addUp followed.settled.experience standing.yes
      }
  , decisions = standing.no
  }
  where
    before = max followed.settled.before (followed.step - historySlots)
    standing = partition (_.step >>> (_ < before)) followed.decisions

-- | In the order the plays were made, so a game teaches the same however
-- | much of it was settled along the way.
addUp :: Experience -> Array Decided -> Experience
addUp = foldl \sum { experience } -> sum <> experience

hasDecided :: Following -> Boolean
hasDecided { settled, decisions } = settled.plays > zero || not (null decisions)

conclude :: Episode -> Maybe Conclusion
conclude = case _ of
  NothingSeen -> Nothing
  Unfollowed gap -> Just $ NotLearned gap
  Followed followed | not (hasDecided followed) -> Just $ NotLearned NothingDecided
  Followed { seat, settled, decisions } ->
    Just $ Learned { seat, experience: addUp settled.experience decisions }

-- | The Learning Bot's play from the followed state was committed.
record :: { step :: Int, seat :: Int } -> Experience -> Episode -> Episode
record { step, seat } experience = case _ of
  Followed followed | followed.step == step && followed.seat == seat ->
    Followed followed { decisions = snoc followed.decisions { step, experience } }
  Followed _ -> Unfollowed SkippedPlays
  episode -> episode

-- | The bot's learning was reset: decisions it has made in this game came
-- | from what it has now forgotten.
forget :: Episode -> Episode
forget = case _ of
  Followed followed | hasDecided followed -> Unfollowed ForgotMidGame
  episode -> episode

-- | What a player is told about a finished game.
data Report = Counted | NotCounted Gap

derive instance eqReport :: Eq Report
derive instance genericReport :: Generic Report _
instance showReport :: Show Report where
  show = genericShow

report :: Conclusion -> Report
report = case _ of
  Learned _ -> Counted
  NotLearned gap -> NotCounted gap

describe :: Report -> String
describe = case _ of
  Counted -> "The Learning Bot learned from this game."
  NotCounted gap -> "The Learning Bot didn't learn from this game: " <> case gap of
    JoinedLate -> "this page didn't follow it from its first play."
      <> " The page was opened, or the bot was seated, after the game began, or a reload lost track of it."
    SkippedPlays -> "this page missed some of its plays."
    ChangedSeats -> "the bot changed seats during it."
    ForgotMidGame -> "its model was reset or replaced during it."
    NothingDecided -> "it never had a choice to make."
    RewoundPastUndo -> "it went back further than Undo reaches."
