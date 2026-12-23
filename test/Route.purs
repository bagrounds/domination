module Test.Route (route_tests) where

import Prelude

import Data.Array.NonEmpty as NEA
import Data.Either (Either(..))
import Data.Maybe (Maybe(..), maybe)
import Data.String (Pattern(..), contains, toLower, toUpper)
import Domination.Data.Room (Room(..), roomCode, unRoomCode)
import Domination.Data.Route (Route(..), arrive, invitation, parseRoute, routeHash, routeRoom)
import Effect (Effect)
import Test.QuickCheck (Result(..), assertEquals, (<?>))
import Test.QuickCheck.Gen (Gen, elements, oneOf)
import Test.Room (all_success, quick_check)
import Test.Storage (codeGen, roomGen, stringOf)

type EffectTest = { name :: String, test :: Effect Result }

route_tests :: Array EffectTest
route_tests = fragment_tests <> invitation_tests

routeGen :: Gen Route
routeGen = oneOf $ NEA.cons' (pure Home) [ Into <$> roomGen ]

anyChars :: NEA.NonEmptyArray Char
anyChars = NEA.cons' 'a' [ 'b', 'z', 'A', 'Z', '0', '9', '/', '*', '=', '!', '-', '_', '.', ' ', 'é' ]

-- | Text as it could come before a link's fragment: with no `#` in it.
pageAddressGen :: Gen String
pageAddressGen = elements $ NEA.cons' ""
  [ "https://domination.fun/"
  , "https://bagrounds.github.io/domination/"
  , "http://localhost:8080/assets/index.html"
  , "domination.fun/?utm=room=abc"
  ]

gameRoom :: String -> Room
gameRoom = maybe GlobalRoom GameRoom <<< roomCode

-- ── URL fragment ──

fragment_tests :: Array EffectTest
fragment_tests =
  [ { name: "∀ route: its link leads to it, and nowhere is ignored"
    , test: quick_check 500 do
        route <- routeGen
        pure $ all_success
          [ assertEquals (parseRoute $ routeHash route) (Right route)
          , assertEquals (arrive $ routeHash route) { route, ignored: Nothing }
          ]
    }
  , { name: "∀ fragment: one that is a route is the one routeHash gives it, but for the letter case of a room code; any other leads Home, and is kept to say so"
    , test: quick_check 1000 do
        fragment <- oneOf $ NEA.cons' (stringOf 0 40 anyChars)
          [ append "room=" <$> stringOf 0 34 anyChars, pure "global", pure "" ]
        pure $ case parseRoute ("#" <> fragment) of
          Right route -> assertEquals (routeHash route) (toLower $ "#" <> fragment)
          Left ignored -> all_success
            [ assertEquals ignored fragment
            , assertEquals (arrive $ "#" <> fragment) { route: Home, ignored: Just fragment }
            ]
    }
  , { name: "∀ room: a page on the route into it holds that room; a page at Home holds the global room"
    , test: quick_check 300 do
        room <- roomGen
        pure $ all_success
          [ assertEquals (routeRoom $ Into room) room
          , assertEquals (routeRoom Home) GlobalRoom
          ]
    }
  , { name: "∀ game room: its link is the invite link rooms have had since they began"
    , test: quick_check 300 do
        code <- codeGen
        pure $ assertEquals (routeHash $ Into $ GameRoom code) ("#room=" <> unRoomCode code)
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
        , assertEquals (arrive "#room=k7m2x9qp") { route: Into $ gameRoom "k7m2x9qp", ignored: Nothing }
        , assertEquals (routeHash Home) "#"
        , assertEquals (routeHash $ Into GlobalRoom) "#global"
        ]
    }
  ]

-- ── Invitations ──

invitation_tests :: Array EffectTest
invitation_tests =
  [ { name: "∀ room: its invite link names it, whatever the page's address and the space around the link"
    , test: quick_check 300 do
        room <- roomGen
        address <- pageAddressGen
        pure $ assertEquals (invitation $ " " <> address <> routeHash (Into room) <> "\n") (Just room)
    }
  , { name: "∀ room code: the code alone names its game room, in either letter case"
    , test: quick_check 300 do
        code <- codeGen
        pure $ all_success
          [ assertEquals (invitation $ unRoomCode code) (Just $ GameRoom code)
          , assertEquals (invitation $ "  " <> toUpper (unRoomCode code) <> " ") (Just $ GameRoom code)
          ]
    }
  , { name: "∀ text: what it invites to, if anything, it spells out: a game room's code, or the global room's link"
    , test: quick_check 1000 do
        text <- oneOf $ NEA.cons' (stringOf 0 40 anyChars)
          [ (\address fragment -> address <> "#" <> fragment) <$> pageAddressGen <*> stringOf 0 34 anyChars ]
        pure $ case invitation text of
          Nothing -> Success
          Just GlobalRoom -> contains (Pattern "#global") text <?> text
          Just (GameRoom code) -> contains (Pattern $ unRoomCode code) (toLower text) <?> text
    }
  , { name: "∀ page address: alone, or with an empty fragment, it is no invitation"
    , test: quick_check 100 do
        address <- pageAddressGen
        pure $ assertEquals (invitation <$> [ address, address <> "#" ]) [ Nothing, Nothing ]
    }
  , { name: "examples of what is and isn't an invitation"
    , test: pure $ assertEquals
        ( invitation <$>
          [ "https://domination.fun/#room=k7m2x9qp", "#room=K7M2X9QP", "k7m2x9qp", "#global"
          , "", "   ", "#", "https://domination.fun/", "https://domination.fun/#", "not a link!", "#room=", "#room=a b", "room=abc"
          ]
        )
        [ Just $ gameRoom "k7m2x9qp", Just $ gameRoom "k7m2x9qp", Just $ gameRoom "k7m2x9qp", Just GlobalRoom
        , Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing, Nothing
        ]
    }
  ]
