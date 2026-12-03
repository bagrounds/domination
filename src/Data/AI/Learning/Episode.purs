-- | What one page has followed of the Learning Bot's current game. The bot
-- | learns from a game this page followed from its first state, with the
-- | bot in one seat throughout. Undoing is fine: the decisions made after
-- | the state returned to are dropped. A page that joins a game late, or
-- | misses plays, holds only part of the bot's decisions, so that game
-- | doesn't count, and the page can say why.
module Domination.Data.AI.Learning.Episode
  ( Conclusion(..)
  , Episode(..)
  , Gap(..)
  , Moment
  , Report(..)
  , describe
  , forget
  , observe
  , record
  , report
  ) where

import Prelude

import Data.Array (filter, foldMap, null, snoc)
import Data.Generic.Rep (class Generic)
import Data.Maybe (Maybe(..))
import Data.Show.Generic (genericShow)
import Domination.Data.AI.Learning (Experience)

-- | Why a game doesn't count.
data Gap
  = JoinedLate
  | SkippedPlays
  | ChangedSeats
  | ForgotMidGame
  | NothingDecided

derive instance eqGap :: Eq Gap
derive instance genericGap :: Generic Gap _
instance showGap :: Show Gap where
  show = genericShow

-- | `NothingSeen`: no game with a Learning Bot is in progress on this page.
-- | `decisions`: what each of the bot's plays taught, with the step it was
-- | made from.
data Episode
  = NothingSeen
  | Unfollowed Gap
  | Followed
      { step :: Int
      , seat :: Int
      , decisions :: Array { step :: Int, experience :: Experience }
      }

derive instance eqEpisode :: Eq Episode
derive instance genericEpisode :: Generic Episode _
instance showEpisode :: Show Episode where
  show = genericShow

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
  Just seat, Followed followed | seat == followed.seat && step <= followed.step + one ->
    Followed followed { step = step, decisions = filter (_.step >>> (_ < step)) followed.decisions }
  Just seat, _ | step == zero -> Followed { step, seat, decisions: [] }
  Just seat, Followed followed -> Unfollowed $ if seat == followed.seat then SkippedPlays else ChangedSeats
  Just _, Unfollowed gap -> Unfollowed gap
  Just _, NothingSeen -> Unfollowed JoinedLate

conclude :: Episode -> Maybe Conclusion
conclude = case _ of
  NothingSeen -> Nothing
  Unfollowed gap -> Just $ NotLearned gap
  Followed { decisions } | null decisions -> Just $ NotLearned NothingDecided
  Followed { seat, decisions } -> Just $ Learned { seat, experience: foldMap _.experience decisions }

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
  Followed { decisions } | not (null decisions) -> Unfollowed ForgotMidGame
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
      <> " The page was opened or reloaded, or the bot was seated, after the game began."
    SkippedPlays -> "this page missed some of its plays."
    ChangedSeats -> "the bot changed seats during it."
    ForgotMidGame -> "its learning was reset during it."
    NothingDecided -> "it never had a choice to make."
