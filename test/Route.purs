module Test.Route (route_tests) where

import Prelude

import Data.Array.NonEmpty as NEA
import Data.Either (Either(..))
import Data.Maybe (Maybe(..), maybe)
import Data.String (toUpper)
import Domination.Data.Home (ago, seatText, standingText, summarize)
import Domination.Data.Result (Result(..))
import Domination.Data.Room (Room(..), roomCode, unRoomCode)
import Domination.Data.Route (Route(..), arrive, invitation, parseRoute, routeFromHash, routeHash, routeRoom)
import Domination.Data.SavedGame (SavedGame, Standing(..), awaited, seatTaken, standing)
import Domination.Data.StorageKey (RoomKey(..), StorageKey(..), parseKey, printKey)
import Effect (Effect)
import Effect.Aff (Milliseconds(..))
import Test.QuickCheck (Result) as QuickCheck
import Test.QuickCheck (assertEquals)
import Test.QuickCheck.Gen (Gen, oneOf)
import Test.Room (all_success, quick_check)
import Test.Storage (codeGen, roomGen, stringOf)
import Util (readJson)

type EffectTest = { name :: String, test :: Effect QuickCheck.Result }

route_tests :: Array EffectTest
route_tests = fragment_tests <> invitation_tests <> saved_game_tests

routeGen :: Gen Route
routeGen = oneOf $ NEA.cons' (pure Home) [ Into <$> roomGen ]

anyChars :: NEA.NonEmptyArray Char
anyChars = NEA.cons' 'a' [ 'b', 'z', 'A', 'Z', '0', '9', '/', '*', '=', '!', '-', '_', '.', ' ', 'é' ]

gameRoom :: String -> Room
gameRoom = maybe GlobalRoom GameRoom <<< roomCode

-- ── URL fragment ──

fragment_tests :: Array EffectTest
fragment_tests =
  [ { name: "∀ route: routeFromHash (routeHash r) = r"
    , test: quick_check 500 do
        route <- routeGen
        pure $ assertEquals (routeFromHash $ routeHash route) route
    }
  , { name: "∀ fragment: one that is no route leads Home, is kept to say so, and the page is in the global room"
    , test: quick_check 500 do
        fragment <- stringOf 0 40 anyChars
        pure $ case parseRoute ("#" <> fragment) of
          Right route -> assertEquals (routeHash route) ("#" <> fragment)
          Left ignored -> all_success
            [ assertEquals ignored fragment
            , assertEquals (arrive $ "#" <> fragment) { route: Home, ignored: Just fragment }
            , assertEquals (routeRoom $ routeFromHash $ "#" <> fragment) GlobalRoom
            ]
    }
  , { name: "∀ room: a page on the route into it holds that room; Home holds the global room"
    , test: quick_check 300 do
        room <- roomGen
        pure $ all_success
          [ assertEquals (routeRoom $ Into room) room
          , assertEquals (routeRoom Home) GlobalRoom
          ]
    }
  , { name: "examples of links"
    , test: pure $ all_success
        [ assertEquals (parseRoute "") (Right Home)
        , assertEquals (parseRoute "#") (Right Home)
        , assertEquals (parseRoute "#global") (Right $ Into GlobalRoom)
        , assertEquals (parseRoute "#room=k7m2x9qp") (Right $ Into $ gameRoom "k7m2x9qp")
        , assertEquals (parseRoute "room=K7M2X9QP") (Right $ Into $ gameRoom "k7m2x9qp")
        , assertEquals (parseRoute "#room=global") (Right $ Into $ gameRoom "global")
        , assertEquals (parseRoute "#room=<script>") (Left "room=<script>")
        , assertEquals (parseRoute "#other") (Left "other")
        , assertEquals (parseRoute "#GLOBAL") (Left "GLOBAL")
        , assertEquals (routeHash $ Into $ gameRoom "k7m2x9qp") "#room=k7m2x9qp"
        , assertEquals (routeHash $ Into GlobalRoom) "#global"
        , assertEquals (routeHash Home) "#"
        ]
    }
  ]

-- ── Invitations ──

invitation_tests :: Array EffectTest
invitation_tests =
  [ { name: "∀ room: its invite link names it, whatever the page address, the letter case of its code, or the space around it"
    , test: quick_check 300 do
        room <- roomGen
        base <- stringOf 0 20 anyChars
        pure $ all_success
          [ assertEquals (invitation $ " " <> base <> routeHash (Into room) <> "\n") (Just room)
          , assertEquals (invitation $ base <> "#" <> routeHash (Into room)) (Just room)
          ]
    }
  , { name: "∀ room code: the code alone names its game room, in either letter case"
    , test: quick_check 300 do
        code <- codeGen
        pure $ all_success
          [ assertEquals (invitation $ unRoomCode code) (Just $ GameRoom code)
          , assertEquals (invitation $ "  " <> toUpper (unRoomCode code) <> " ") (Just $ GameRoom code)
          ]
    }
  , { name: "what names no room is no invitation"
    , test: pure $ assertEquals
        (invitation <$> [ "", "   ", "#", "https://domination.fun/", "https://domination.fun/#", "not a link!", "#room=", "#room=a b", "room=abc" ])
        [ Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing ]
    }
  ]

-- ── Saved games ──

savedGame :: { turn :: Int, choosing :: Array Boolean, result :: Maybe Result } -> Maybe SavedGame
savedGame { turn, choosing, result } = case readJson json of
  Right game -> Just game
  Left _ -> Nothing
  where
    player hasChoice = "{\"hand\":[\"ignored\"],\"choices\":" <> (if hasChoice then "[{\"any\":1}]" else "[]") <> "}"
    players = "[" <> joined (player <$> choosing) <> "]"
    joined = case _ of
      [] -> ""
      parts -> NEA.foldl1 (\a b -> a <> "," <> b) $ NEA.cons' "" parts
    outcome = case result of
      Nothing -> "null"
      Just (Victory winner) -> "{\"tag\":\"Victory\",\"values\":[" <> show winner <> "]}"
      Just (Tie winners) -> "{\"tag\":\"Tie\",\"values\":[" <> show winners <> "]}"
    json = "{\"i\":7,\"playerIndex\":1,\"showSupply\":true,\"playerCount\":3,\"state\":{\"turn\":" <> show turn
      <> ",\"phase\":\"ignored\",\"result\":" <> outcome <> ",\"players\":" <> players <> "}}"

saved_game_tests :: Array EffectTest
saved_game_tests =
  [ { name: "a saved game is read without its cards: it waits for whoever must choose, or else for whose turn it is"
    , test: pure $ assertEquals
        (map awaited <<< savedGame <$>
          [ { turn: 2, choosing: [ false, false, false ], result: Nothing }
          , { turn: 2, choosing: [ true, true, false ], result: Nothing }
          , { turn: 1, choosing: [ true, false, true ], result: Nothing }
          ])
        [ Just 2, Just 0, Just 2 ]
    }
  , { name: "a game stands as your turn, as waiting for another player, or as finished"
    , test: pure $ assertEquals
        (map (standing 1) <<< savedGame <$>
          [ { turn: 1, choosing: [ false, false ], result: Nothing }
          , { turn: 0, choosing: [ false, false ], result: Nothing }
          , { turn: 0, choosing: [ false, true ], result: Nothing }
          , { turn: 1, choosing: [ false, false ], result: Just $ Victory 0 }
          ])
        [ Just YourTurn, Just $ Waiting 0, Just YourTurn, Just $ Finished $ Victory 0 ]
    }
  , { name: "Home's words for how a game stands"
    , test: pure $ all_success
        [ assertEquals
            (standingText 1 <$> [ YourTurn, Waiting 0, Finished (Victory 1), Finished (Victory 2), Finished (Tie [ 0, 1 ]), Finished (Tie [ 0, 2 ]) ])
            [ "Your turn", "Waiting for Player 1", "Game over · You won", "Game over · Player 3 won", "Game over · You tied", "Game over · Tie" ]
        , assertEquals
            (map (\seat -> seatText seat <$> savedGame { turn: 0, choosing: [ false, false, false ], result: Nothing }) [ 1, 3, -1 ])
            [ Just "Player 2 of 3", Just "3 players", Just "3 players" ]
        , assertEquals
            (map _.yourTurn <<< map (summarize 0) <<< savedGame <$>
              [ { turn: 0, choosing: [ false, false ], result: Nothing }, { turn: 1, choosing: [ false, false ], result: Nothing } ])
            [ Just true, Just false ]
        ]
    }
  , { name: "a room's chosen seat comes before the seat of its saved game"
    , test: pure $ assertEquals
        [ seatTaken { chosen: Just 2, game: Just { playerIndex: 0 } }
        , seatTaken { chosen: Nothing, game: Just { playerIndex: 1 } }
        , seatTaken { chosen: Nothing, game: (Nothing :: Maybe { playerIndex :: Int }) }
        ]
        [ Just 2, Just 1, Nothing ]
    }
  , { name: "the seat is a room key of its own"
    , test: pure $ all_success
        [ assertEquals (printKey $ InRoom GlobalRoom Seat) "seat"
        , assertEquals (printKey $ InRoom (gameRoom "abc") Seat) "room/abc/seat"
        , assertEquals (parseKey "room/abc/seat") (Just $ InRoom (gameRoom "abc") Seat)
        ]
    }
  , { name: "how long ago: the largest whole unit, and never before now"
    , test: pure $ assertEquals
        (ago (Milliseconds 1.0e10) <<< Milliseconds <<< (1.0e10 - _) <$>
          [ -5000.0, 0.0, 59000.0, 60000.0, 3540000.0, 7200000.0, 86400000.0, 1.3e9, 3.0e9, 4.0e10 ])
        [ "just now", "just now", "just now", "1 minute ago", "59 minutes ago", "2 hours ago", "1 day ago", "2 weeks ago", "1 month ago", "1 year ago" ]
    }
  ]
