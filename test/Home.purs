module Test.Home (home_tests, savedGame) where

import Prelude

import Control.Monad.Rec.Class (Step(..), tailRecM)
import Data.Argonaut.Core (jsonNull, stringify)
import Data.Argonaut.Encode.Class (encodeJson)
import Data.Array (all, elem, filter, length, nub, replicate, snoc, sort, zip, (..))
import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Either (Either(..), either)
import Data.Foldable (and)
import Data.Int (toNumber)
import Data.Lens.Setter ((%~))
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Traversable (sequence)
import Data.Tuple (Tuple(..))
import Domination.Data.AI as AI
import Domination.Data.AI.Strategy (Strategy(..))
import Domination.Data.Cards as Cards
import Domination.Data.Choice (Choice(..))
import Domination.Data.Game (Game)
import Domination.Data.Game as Game
import Domination.Data.Game.Engine as Engine
import Domination.Data.Home (Entry, Listing(..), ago, entries, keptIn, keptKeys, listed, seatText, standingText, summarize, summary)
import Domination.Data.Play (Play(..))
import Domination.Data.Player as Player
import Domination.Data.Result (Result(..))
import Domination.Data.Room (Room(..), RoomCode, unRoomCode)
import Domination.Data.RoomRecord (KeptRoom)
import Domination.Data.RoomScope (roomScope)
import Domination.Data.SavedGame (SavedGame, Standing(..), awaited, playerCount, seatTaken, standing)
import Domination.Data.StorageKey (RoomKey(..), StorageKey(..), parseKey, printKey)
import Domination.UI.Domination.ActiveState (ActiveState)
import Effect (Effect)
import Effect.Aff (Milliseconds(..))
import Test.LearningBot (quietly)
import Test.QuickCheck (Result(..)) as QuickCheck
import Test.QuickCheck (assertEquals, (<?>))
import Test.QuickCheck.Gen (Gen, arrayOf, chooseInt, elements, oneOf, randomSample', shuffle, vectorOf)
import Test.Room (all_success, quick_check)
import Test.Storage (codeGen, roomGen, roomKeyGen, unsafeCode)
import Util (readJson)

type EffectTest = { name :: String, test :: Effect QuickCheck.Result }

home_tests :: Array EffectTest
home_tests = saved_game_tests <> wording_tests <> listing_tests

-- ── Saved games ──

-- | A saved game of `players` players, where it is the turn of `turn` and
-- | the players in `choosing` each have a choice to make.
savedGame :: { players :: Int, turn :: Int, choosing :: Array Int, result :: Maybe Result } -> SavedGame
savedGame { players, turn, choosing, result } =
  { i: 7
  , playerIndex: 0
  , state: { turn, result, players: fromMaybe (NEA.singleton $ seat 0) $ NEA.fromArray $ seat <$> 0 .. (players - 1) }
  }
  where
    seat player = { choices: if player `elem` choosing then [ jsonNull ] else [] }

-- | The same game as a room keeps it, shown from `seat`.
savedGameJson :: Int -> { players :: Int, turn :: Int, choosing :: Array Int, result :: Maybe Result } -> String
savedGameJson seat = stringify <<< encodeJson <<< _ { playerIndex = seat } <<< savedGame

-- | The states a game between Random bots passes through in `steps` plays.
played_states :: Int -> Int -> Effect (Array Game)
played_states players steps = quietly $ Engine.makeAutoPlay newGame (Game.new players Cards.cardMap false)
  >>= either (const $ pure []) (tailRecM play_on <<< { remaining: steps, states: [], game: _ })
  where
    newGame = NewGame { playerCount: players, supply: Cards.cardMap, longGame: false }
    bots = Array.mapWithIndex (\playerIndex strategy -> { playerIndex, strategy }) $ replicate players Random
    play_on { remaining, states, game } = case remaining > 0, AI.findBotToAct bots game of
      true, Just bot -> AI.generateBotPlay bot game
        >>= either (const $ pure game) (map (either (const game) identity) <<< flip Engine.makeAutoPlay game)
        <#> \next ->
          if next == game then Done $ snoc states game
          else Loop { remaining: remaining - 1, states: snoc states game, game: next }
      _, _ -> pure $ Done $ snoc states game

draw_one :: Choice
draw_one = Draw { n: 1, resolution: Nothing, attack: false }

-- | A game as a room saves it.
active :: Int -> Int -> Game -> ActiveState
active i playerIndex state = { i, playerIndex, playerCount: NEA.length state.players, showSupply: true, state }

resultGen :: Int -> Gen (Maybe Result)
resultGen players = oneOf $ NEA.cons' (pure Nothing)
  [ pure Nothing
  , Just <<< Victory <$> seatGen
  , Just <<< Tie <<< nub <$> arrayOf seatGen
  ]
  where
    seatGen = chooseInt 0 (players - 1)

-- | What becomes of a state before it is saved: some players given a choice
-- | to make, the game perhaps ended, and the seat and step it is saved from.
type Twist = { choosers :: Array Boolean, result :: Maybe Result, seat :: Int, step :: Int }

twistGen :: Int -> Gen Twist
twistGen players = { choosers: _, result: _, seat: _, step: _ }
  <$> vectorOf players (elements $ NEA.cons' false [ false, true ])
  <*> resultGen players
  <*> chooseInt 0 players
  <*> chooseInt 0 2000

twisted :: Twist -> Game -> Game
twisted { choosers, result } game = (Array.foldr given game $ zip (0 .. (length choosers - 1)) choosers) { result = result }
  where
    given (Tuple player chooses) = if chooses then Game._player player %~ Player.addChoice draw_one else identity

-- | Whether the game as saved, read back without its cards, tells what the
-- | whole game tells.
reads_as_played :: Twist -> Game -> QuickCheck.Result
reads_as_played twist played = either QuickCheck.Failed agrees $ readJson $ stringify $ encodeJson $ active twist.step twist.seat game
  where
    game = twisted twist played
    acting = AI.actingPlayerIndex game
    expected = maybe (if acting == twist.seat then YourTurn else Waiting acting) Finished game.result
    agrees (saved :: SavedGame) = all_success
      [ assertEquals (awaited saved) acting
      , assertEquals (standing twist.seat saved) expected
      , assertEquals (playerCount saved) (NEA.length game.players)
      , assertEquals { step: saved.i, seat: saved.playerIndex } { step: twist.step, seat: twist.seat }
      ]

saved_game_tests :: Array EffectTest
saved_game_tests =
  [ { name: "∀ game state, as a room saves it: read without its cards, it waits for the player the game waits for, and stands as the game stands"
    , test: do
        states <- Array.concat <$> sequence (flip played_states 25 <$> 1 .. 4)
        twists <- sequence $ randomSample' 1 <<< twistGen <<< NEA.length <<< _.players <$> states
        pure $ all_success
          $ [ length states >= 40 <?> "only " <> show (length states) <> " states were played" ]
          <> Array.zipWith reads_as_played (Array.concat twists) states
    }
  , { name: "∀ game: it waits for the first player with a choice to make, from the player whose turn it is onwards, or else for that player"
    , test: quick_check 500 do
        players <- chooseInt 1 6
        turn <- chooseInt 0 (players - 1)
        choosing <- filter (_ < players) <<< nub <$> arrayOf (chooseInt 0 5)
        let
          fromTurn = (\offset -> (turn + offset) `mod` players) <$> 0 .. (players - 1)
          expected = fromMaybe turn $ Array.find (_ `elem` choosing) fromTurn
        pure $ assertEquals (awaited $ savedGame { players, turn, choosing, result: Nothing }) expected
    }
  , { name: "a game stands as your turn, as waiting for another player, or as finished"
    , test: pure $ assertEquals
        ( standing 1 <<< savedGame <$>
          [ { players: 2, turn: 1, choosing: [], result: Nothing }
          , { players: 2, turn: 0, choosing: [], result: Nothing }
          , { players: 2, turn: 0, choosing: [ 1 ], result: Nothing }
          , { players: 3, turn: 2, choosing: [ 0, 1 ], result: Nothing }
          , { players: 2, turn: 1, choosing: [], result: Just $ Victory 0 }
          ]
        )
        [ YourTurn, Waiting 0, YourTurn, Waiting 0, Finished $ Victory 0 ]
    }
  , { name: "a room's chosen seat comes before the seat its saved game was shown from"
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
        , assertEquals (printKey $ InRoom (GameRoom $ unsafeCode "abc") Seat) "room/abc/seat"
        , assertEquals (parseKey "room/abc/seat") (Just $ InRoom (GameRoom $ unsafeCode "abc") Seat)
        ]
    }
  ]

-- ── Wording ──

wording_tests :: Array EffectTest
wording_tests =
  [ { name: "how a game stands, in the game screen's words"
    , test: pure $ assertEquals
        ( standingText 1 <$>
          [ YourTurn, Waiting 0, Finished (Victory 1), Finished (Victory 2), Finished (Tie [ 0, 1 ]), Finished (Tie [ 0, 2 ]) ]
        )
        [ "Your turn", "Waiting for Player 1", "Game over · You won", "Game over · Player 3 won", "Game over · You tied", "Game over · Tie" ]
    }
  , { name: "∀ game and seat: Home names the seat when it is one of the game's, and tells how many play otherwise"
    , test: quick_check 300 do
        players <- chooseInt 1 6
        seat <- chooseInt (-1) 7
        let game = savedGame { players, turn: 0, choosing: [], result: Nothing }
        pure $ assertEquals (seatText seat game)
          if between 0 (players - 1) seat then "Player " <> show (seat + 1) <> " of " <> show players
          else if players == 1 then "1 player"
          else show players <> " players"
    }
  , { name: "∀ game and seat: Home marks the game as the player's turn exactly when it says so"
    , test: quick_check 300 do
        players <- chooseInt 1 6
        seat <- chooseInt 0 6
        turn <- chooseInt 0 (players - 1)
        result <- resultGen players
        let told = summarize seat $ savedGame { players, turn, choosing: [], result }
        pure $ assertEquals told.yourTurn (told.status == "Your turn")
    }
  , { name: "how long ago: the largest whole unit, and never before now"
    , test: pure $ assertEquals
        ( ago (Milliseconds 1.0e10) <<< Milliseconds <<< (1.0e10 - _) <$>
          [ -5000.0, 0.0, 59000.0, 60000.0, 3540000.0, 7200000.0, 86400000.0, 1.3e9, 3.0e9, 4.0e10 ]
        )
        [ "just now", "just now", "just now", "1 minute ago", "59 minutes ago", "2 hours ago", "1 day ago", "2 weeks ago", "1 month ago", "1 year ago" ]
    }
  ]

-- ── The list of games ──

-- | What a browser could keep of a room: perhaps a game, perhaps a seat,
-- | each saved at some time or at none it knows.
type Kept =
  { room :: Room
  , game :: Maybe { seat :: Int, turn :: Int, players :: Int }
  , seat :: Maybe Int
  , savedAt :: Maybe Number
  }

keptGen :: Gen Kept
keptGen = { room: _, game: _, seat: _, savedAt: _ }
  <$> roomGen
  <*> oneOf (NEA.cons' (pure Nothing) [ Just <$> gameGen ])
  <*> oneOf (NEA.cons' (pure Nothing) [ Just <$> chooseInt 0 3 ])
  <*> oneOf (NEA.cons' (pure Nothing) [ Just <<< (_ * 1000.0) <<< toNumber <$> chooseInt 1 5 ])
  where
    gameGen = chooseInt 1 4 >>= \players ->
      { seat: _, turn: _, players } <$> chooseInt 0 3 <*> chooseInt 0 (players - 1)

-- | Rooms as a browser keeps them: each room once.
keptRoomsGen :: Gen (Array Kept)
keptRoomsGen = Array.nubByEq (\a b -> a.room == b.room) <$> arrayOf keptGen

keptRoom :: Kept -> KeptRoom
keptRoom { room, game, seat, savedAt } =
  { room: roomScope room
  , records: Array.catMaybes
      [ game <#> \{ seat: shownFrom, turn, players } ->
          record CurrentGame $ savedGameJson shownFrom { players, turn, choosing: [], result: Nothing }
      , record Seat <<< show <$> seat
      ]
  }
  where
    record key value = { key: printKey $ InRoom room key, value, savedAt: Milliseconds <$> savedAt }

gameRoomCodes :: Array Kept -> Array RoomCode
gameRoomCodes = Array.mapMaybe \{ room } -> case room of
  GlobalRoom -> Nothing
  GameRoom code -> Just code

awaits_player :: Entry -> Boolean
awaits_player = maybe false _.yourTurn <<< summary

listing_tests :: Array EffectTest
listing_tests =
  [ { name: "∀ rooms kept: Home lists every game room once, and never the global room"
    , test: quick_check 300 do
        kept <- keptRoomsGen
        pure $ assertEquals (sort $ _.code <$> entries (keptRoom <$> kept)) (sort $ gameRoomCodes kept)
    }
  , { name: "∀ rooms kept, in any order: Home lists them the same way"
    , test: quick_check 300 do
        kept <- keptRoomsGen
        shuffled <- shuffle kept
        pure $ assertEquals (_.code <$> entries (keptRoom <$> shuffled)) (_.code <$> entries (keptRoom <$> kept))
    }
  , { name: "∀ rooms kept: games waiting for this device's player come first, and each group has its most recently saved first"
    , test: quick_check 300 do
        kept <- keptRoomsGen
        let
          found = entries $ keptRoom <$> kept
          neighbours = zip found $ Array.drop 1 found
          ordered (Tuple earlier later) = awaits_player earlier > awaits_player later
            || awaits_player earlier == awaits_player later && earlier.savedAt >= later.savedAt
        pure $ all ordered neighbours <?> show (found <#> \found' -> Tuple (awaits_player found') found'.savedAt)
    }
  , { name: "∀ room kept: its seat is the one chosen there, or else the one its game was shown from; its game is the one saved; its time is its newest record's"
    , test: quick_check 300 do
        code <- codeGen
        kept <- keptGen <#> _ { room = GameRoom code }
        pure $ case entries [ keptRoom kept ] of
          [ found ] -> all_success
            [ assertEquals found.seat (seatTaken { chosen: kept.seat, game: kept.game <#> \{ seat } -> { playerIndex: seat } })
            , assertEquals (playerCount <$> found.game) (_.players <$> kept.game)
            , assertEquals found.savedAt (if isJust kept.game || isJust kept.seat then Milliseconds <$> kept.savedAt else Nothing)
            , assertEquals (isJust $ summary found) (isJust kept.game)
            ]
          others -> QuickCheck.Failed $ show $ _.code <$> others
    }
  , { name: "a game Home can't read is no game, and a seat it can't read is no seat"
    , test: pure $ case entries [ { room: "abc", records: [ unreadable CurrentGame, unreadable Seat ] } ] of
        [ found ] -> and [ isNothing found.game, isNothing found.seat, isNothing $ summary found ] <?> show found.seat
        others -> QuickCheck.Failed $ show $ _.code <$> others
    }
  , { name: "∀ room: Home reads a game room's game and seat, and nothing of the global room or of what is no room"
    , test: quick_check 300 do
        room <- roomGen
        pure $ assertEquals (keptKeys $ roomScope room) case room of
          GlobalRoom -> []
          GameRoom code -> [ "room/" <> unRoomCode code <> "/game_state", "room/" <> unRoomCode code <> "/seat" ]
    }
  , { name: "what is no room's scope has no records to read"
    , test: pure $ assertEquals (keptKeys <$> [ "", "ABC", "a/b", "room/abc" ]) [ [], [], [], [] ]
    }
  , { name: "∀ room state in localStorage: Home finds each room once, with its game and seat as they are and no times"
    , test: quick_check 300 do
        held <- Array.nubByEq (\a b -> a.key == b.key) <$> arrayOf do
          room <- roomGen
          key <- roomKeyGen
          value <- show <$> chooseInt 0 9
          pure { key: printKey $ InRoom room key, room: roomScope room, value }
        let
          found = keptIn held
          expected scope = held
            # filter (\{ room, key } -> room == scope && key `elem` keptKeys scope)
            # map \{ key, value } -> { key, value, savedAt: Nothing }
        pure $ all_success
          [ assertEquals (sort $ _.room <$> found) (sort $ nub $ _.room <$> held)
          , all (\{ room, records } -> records == expected room) found <?> show (_.room <$> found)
          ]
    }
  , { name: "Home's list is the rooms read, or the reason they couldn't be"
    , test: pure $ all_success
        [ assertEquals (described $ listed $ Left "UnknownError: no disk") "unavailable: UnknownError: no disk"
        , assertEquals (described $ listed $ Right [ { room: "abc", records: [] }, { room: "*", records: [] } ]) "listed: abc"
        , assertEquals (described Looking) "looking"
        ]
    }
  ]
  where
    unreadable key = { key: printKey $ InRoom (GameRoom $ unsafeCode "abc") key, value: "{ not json", savedAt: Nothing }
    described = case _ of
      Looking -> "looking"
      Unavailable reason -> "unavailable: " <> reason
      Listed found -> "listed: " <> Array.intercalate ", " (unRoomCode <<< _.code <$> found)
