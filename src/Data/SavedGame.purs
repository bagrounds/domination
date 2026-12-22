-- | How a saved game stands, read from a game as a room saves it
-- | (Domination.UI.Domination.ActiveState) without decoding its cards. The
-- | home screen reads the game of every room a browser keeps, and each
-- | holds a few hundred cards.
module Domination.Data.SavedGame
  ( SavedGame
  , Standing(..)
  , awaited
  , playerCount
  , seatTaken
  , standing
  ) where

import Prelude

import Control.Alt ((<|>))
import Data.Argonaut.Core (Json)
import Data.Array (find, null, (..))
import Data.Array.NonEmpty (NonEmptyArray, (!!))
import Data.Array.NonEmpty as NonEmpty
import Data.Generic.Rep (class Generic)
import Data.Maybe (Maybe, fromMaybe, maybe)
import Data.Show.Generic (genericShow)
import Domination.Data.Result (Result)

-- | The fields of a saved game that tell how it stands, under the names the
-- | saved game gives them, so that it decodes from the same JSON.
type SavedGame =
  { i :: Int
  , playerIndex :: Int
  , state ::
      { turn :: Int
      , result :: Maybe Result
      , players :: NonEmptyArray { choices :: Array Json }
      }
  }

-- | The seat a device takes in a room: the one it chose there, or else the
-- | one its saved game was last shown from.
seatTaken :: forall r. { chosen :: Maybe Int, game :: Maybe { playerIndex :: Int | r } } -> Maybe Int
seatTaken { chosen, game } = chosen <|> (_.playerIndex <$> game)

playerCount :: SavedGame -> Int
playerCount = NonEmpty.length <<< _.state.players

-- | The player the game waits for: the first with a choice to make, from
-- | the player whose turn it is onwards, or else that player, exactly as
-- | Domination.Data.AI.actingPlayerIndex tells of the whole game.
awaited :: SavedGame -> Int
awaited game = fromMaybe turn $ find choosing fromTurn
  where
    { turn, players } = game.state
    seats = playerCount game
    fromTurn = (\offset -> (turn + offset) `mod` seats) <$> 0 .. (seats - 1)
    choosing = maybe false (not <<< null <<< _.choices) <<< (players !! _)

-- | What a saved game asks of the player in a seat.
data Standing
  = YourTurn
  | Waiting Int
  | Finished Result

derive instance eqStanding :: Eq Standing
derive instance genericStanding :: Generic Standing _
instance showStanding :: Show Standing where
  show = genericShow

standing :: Int -> SavedGame -> Standing
standing seat game = maybe inPlay Finished game.state.result
  where
    inPlay = if awaited game == seat then YourTurn else Waiting $ awaited game
