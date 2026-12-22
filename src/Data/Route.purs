--| ## Routes
--|
--| Where a URL fragment leads. A page address with nothing after it is the
--| home screen. `#room=<code>` leads into a game room, as every invite link
--| has since rooms began, and `#global` into the global room, whose game the
--| bare address used to show.
--|
--| Home is shown from the global room: a page holds one room's state
--| (Domination.Capability.RoomStore), and the global room is the one room
--| every browser is in.
module Domination.Data.Route
  ( Route(..)
  , Arrival
  , arrive
  , invitation
  , parseRoute
  , routeFromHash
  , routeHash
  , routeRoom
  ) where

import Prelude

import Control.Alt ((<|>))
import Control.Alternative (guard)
import Data.Either (Either, either, hush, note)
import Data.Generic.Rep (class Generic)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Show.Generic (genericShow)
import Data.String (Pattern(..), drop, lastIndexOf, stripPrefix, trim)
import Domination.Data.Room (Room(..), roomCode, unRoomCode)

data Route = Home | Into Room

derive instance eqRoute :: Eq Route
derive instance genericRoute :: Generic Route _
instance showRoute :: Show Route where
  show = genericShow

-- | The room whose state a page on this route holds.
routeRoom :: Route -> Room
routeRoom = case _ of
  Home -> GlobalRoom
  Into room -> room

fragmentMark :: String
fragmentMark = "#"

roomPrefix :: String
roomPrefix = "room="

-- | Leads into the global room. It isn't a room link, so a version from
-- | before the home screen ignores it, and stays in the global room too.
globalFragment :: String
globalFragment = "global"

-- | `location.hash` → route. `Left` carries a fragment that leads nowhere.
parseRoute :: String -> Either String Route
parseRoute hash = note fragment $ home <|> globalRoom <|> gameRoom
  where
    fragment = fromMaybe hash $ stripPrefix (Pattern fragmentMark) hash
    home = Home <$ guard (fragment == "")
    globalRoom = Into GlobalRoom <$ guard (fragment == globalFragment)
    gameRoom = Into <<< GameRoom <$> (stripPrefix (Pattern roomPrefix) fragment >>= roomCode)

routeFromHash :: String -> Route
routeFromHash = _.route <<< arrive

-- | The fragment that leads to a route, `#` included: a link's `href`, a
-- | value for `location.hash`, and the end of an invite link.
routeHash :: Route -> String
routeHash = append fragmentMark <<< case _ of
  Home -> ""
  Into GlobalRoom -> globalFragment
  Into (GameRoom code) -> roomPrefix <> unRoomCode code

-- | Where a fragment brings a page. One that leads nowhere brings it Home,
-- | and is kept so the page can say it was ignored.
type Arrival = { route :: Route, ignored :: Maybe String }

arrive :: String -> Arrival
arrive = either ignoring { route: _, ignored: Nothing } <<< parseRoute
  where
    ignoring fragment = { route: Home, ignored: Just fragment }

-- | The room an invitation names, as a player pastes or retypes it: an
-- | invite link, or a room code alone.
invitation :: String -> Maybe Room
invitation text = maybe code link $ lastIndexOf (Pattern fragmentMark) pasted
  where
    pasted = trim text
    code = GameRoom <$> roomCode pasted
    link at = hush (parseRoute $ drop at pasted) >>= case _ of
      Home -> Nothing
      Into room -> Just room
