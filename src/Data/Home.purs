-- | What the home screen lists and says: the game rooms a browser keeps,
-- | read from what the game database holds of each
-- | (Domination.Capability.KeptRooms), and the words for how each game
-- | stands.
module Domination.Data.Home
  ( Entry
  , Listing(..)
  , Summary
  , ago
  , entries
  , keptIn
  , keptKeys
  , listed
  , seatText
  , standingText
  , summarize
  , summary
  ) where

import Prelude

import Data.Argonaut.Decode.Class (class DecodeJson)
import Data.Array (elem, filter, find, mapMaybe, nub, sortBy)
import Data.Either (Either, either, hush)
import Data.Foldable (foldMap, maximum)
import Data.Int (floor)
import Data.Maybe (Maybe(..), maybe)
import Domination.Data.Result (Result(..))
import Domination.Data.Room (Room(..), RoomCode)
import Domination.Data.RoomRecord (KeptRoom, RoomRecord)
import Domination.Data.RoomScope (scopeRoom)
import Domination.Data.SavedGame (SavedGame, Standing(..), playerCount, seatTaken, standing)
import Domination.Data.StorageInventory (countOf)
import Domination.Data.StorageKey (RoomKey(..), StorageKey(..), printKey)
import Effect.Aff (Milliseconds(..))
import Util (readJson)

-- | A game room this browser keeps. `game`: its saved game, when it has one
-- | this version can read. `seat`: the seat this device takes in it.
-- | `savedAt`: when the browser last saved its game or its seat.
type Entry =
  { code :: RoomCode
  , seat :: Maybe Int
  , game :: Maybe SavedGame
  , savedAt :: Maybe Milliseconds
  }

-- | The games Home lists: not read yet, read, or unreadable for the reason
-- | the browser gave.
data Listing = Looking | Listed (Array Entry) | Unavailable String

listed :: Either String (Array KeptRoom) -> Listing
listed = either Unavailable (Listed <<< entries)

gameRoomCode :: Room -> Maybe RoomCode
gameRoomCode = case _ of
  GlobalRoom -> Nothing
  GameRoom code -> Just code

-- | The records Home reads of the room with this scope in the game
-- | database: a game room's game and seat. A page at Home is in the global
-- | room, and holds that room's already.
keptKeys :: String -> Array String
keptKeys = foldMap (\code -> printKey <<< InRoom (GameRoom code) <$> [ CurrentGame, Seat ])
  <<< (scopeRoom >=> gameRoomCode)

-- | The same records as localStorage holds them, in a browser whose rooms
-- | never moved to the game database: localStorage keeps no times.
keptIn :: Array RoomRecord -> Array KeptRoom
keptIn held = keptOf <$> nub (_.room <$> held)
  where
    keptOf scope = { room: scope, records: untimed <$> filter (isKeptOf scope) held }
    isKeptOf scope { room, key } = room == scope && key `elem` keptKeys scope
    untimed { key, value } = { key, value, savedAt: Nothing }

-- | The game rooms among the rooms kept: those whose game waits for this
-- | device's player first, then the most recently saved.
entries :: Array KeptRoom -> Array Entry
entries = sortBy (comparing (not <<< awaitsPlayer) <> flip (comparing _.savedAt) <> comparing _.code)
  <<< mapMaybe entry
  where
    awaitsPlayer = maybe false _.yourTurn <<< summary

entry :: KeptRoom -> Maybe Entry
entry { room: scope, records } = scopeRoom scope >>= gameRoomCode <#> \code ->
  let
    kept :: forall a. DecodeJson a => RoomKey -> Maybe a
    kept key = find (eq (printKey $ InRoom (GameRoom code) key) <<< _.key) records
      >>= hush <<< readJson <<< _.value
    game = kept CurrentGame
  in
    { code
    , game
    , seat: seatTaken { chosen: kept Seat, game }
    , savedAt: maximum $ mapMaybe _.savedAt records
    }

playerName :: Int -> String
playerName seat = "Player " <> show (seat + 1)

-- | How a game stands for the player in `seat`, in the game screen's words.
standingText :: Int -> Standing -> String
standingText seat = case _ of
  YourTurn -> "Your turn"
  Waiting player -> "Waiting for " <> playerName player
  Finished (Victory winner)
    | winner == seat -> "Game over · You won"
    | otherwise -> "Game over · " <> playerName winner <> " won"
  Finished (Tie winners)
    | seat `elem` winners -> "Game over · You tied"
    | otherwise -> "Game over · Tie"

-- | Which of a game's players the device is; just how many play, from a
-- | seat that isn't one of the game's.
seatText :: Int -> SavedGame -> String
seatText seat game
  | between 0 (playerCount game - 1) seat = playerName seat <> " of " <> show (playerCount game)
  | otherwise = countOf "player" (playerCount game)

-- | What Home says of a game: how it stands for the player in a seat, which
-- | player that is, and whether the game waits for them.
type Summary = { status :: String, seat :: String, yourTurn :: Boolean }

summarize :: Int -> SavedGame -> Summary
summarize seat game =
  { status: standingText seat stands
  , seat: seatText seat game
  , yourTurn: stands == YourTurn
  }
  where
    stands = standing seat game

-- | What Home says of a kept room's game; nothing of a room without one.
summary :: forall r. { seat :: Maybe Int, game :: Maybe SavedGame | r } -> Maybe Summary
summary { seat, game } = summarize <$> seat <*> game

-- | How long before `now` something happened, in its largest whole unit.
ago :: Milliseconds -> Milliseconds -> String
ago (Milliseconds now) (Milliseconds before) =
  maybe "just now" elapsedIn $ find ((_ <= elapsed) <<< _.minutes) units
  where
    elapsed = floor $ (now - before) / 60000.0
    elapsedIn { minutes, name } = countOf name (elapsed `div` minutes) <> " ago"
    units =
      [ { minutes: 525600, name: "year" }
      , { minutes: 43200, name: "month" }
      , { minutes: 10080, name: "week" }
      , { minutes: 1440, name: "day" }
      , { minutes: 60, name: "hour" }
      , { minutes: 1, name: "minute" }
      ]
