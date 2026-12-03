-- | What one device has seen of the Learning Bot's current game. The bot
-- | may only learn from a game this page watched from its first state, one
-- | step at a time, with the bot in the same seat throughout: an undo, a
-- | reload or a skipped step leaves decisions the record doesn't hold.
module Domination.Data.AI.Learning.Episode
  ( Episode(..)
  , Moment
  , concluded
  , record
  , witness
  ) where

import Prelude

import Data.Generic.Rep (class Generic)
import Data.Maybe (Maybe(..))
import Data.Show.Generic (genericShow)
import Domination.Data.AI.Learning (Experience, decisionCount)

data Episode
  = Unwitnessed
  | Witnessed { step :: Int, seat :: Int, experience :: Experience }

derive instance eqEpisode :: Eq Episode
derive instance genericEpisode :: Generic Episode _
instance showEpisode :: Show Episode where
  show = genericShow

-- | A game state as the page shows it: how many plays led to it, and the
-- | seat the Learning Bot holds there, when there is one.
type Moment = { step :: Int, seat :: Maybe Int }

-- | The page shows a game state: the one it showed before, the one a play
-- | later, or the first state of a game. Any other can't be followed.
witness :: Moment -> Episode -> Episode
witness { step, seat: currentSeat } episode = case currentSeat, episode of
  Just seat, Witnessed witnessed | seat == witnessed.seat && follows witnessed.step step ->
    Witnessed witnessed { step = step }
  Just seat, _ | step == zero ->
    Witnessed { step, seat, experience: mempty }
  _, _ -> Unwitnessed

follows :: Int -> Int -> Boolean
follows witnessedStep step = step == witnessedStep || step == witnessedStep + one

-- | The Learning Bot's play from the witnessed state was committed.
record :: { step :: Int, seat :: Int } -> Experience -> Episode -> Episode
record { step, seat } experience = case _ of
  Witnessed witnessed | witnessed.step == step && witnessed.seat == seat ->
    Witnessed witnessed { experience = witnessed.experience <> experience }
  _ -> Unwitnessed

-- | The seat and experience to learn from, once the witnessed game is
-- | over. A game the bot made no decision in teaches nothing.
concluded :: Episode -> Maybe { seat :: Int, experience :: Experience }
concluded = case _ of
  Witnessed { seat, experience } | decisionCount experience > zero ->
    Just { seat, experience }
  _ -> Nothing
