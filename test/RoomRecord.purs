module Test.RoomRecord (room_record_tests, recordGen, legacyEntriesGen) where

import Prelude

import Data.Array (all, elem, filter, foldl, length, nub, null, sort)
import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Foldable (foldr)
import Data.List (List(..), (:))
import Data.List as List
import Data.Map (Map)
import Data.Map as Map
import Data.Maybe (Maybe(..), isNothing, maybe)
import Data.Tuple (Tuple(..))
import Domination.Data.Replica (Batch, Replica)
import Domination.Data.Replica as Replica
import Domination.Data.Room (Room(..), scopedKey)
import Domination.Data.RoomRecord (Decision(..), Found, Generation, Revision, RoomRecord, eraseDecision, flushDecision, generationOf, importDecision, recordSize, verifiedImports)
import Domination.Data.RoomScope (LegacyEntry, legacyRecords, recordAt, roomScope, scopeOf, scopeRoom)
import Domination.Data.StorageKey (DeviceKey(..), StorageKey(..), allDeviceKeys, printKey)
import Effect (Effect)
import Test.QuickCheck (Result(..), assertEquals, (<?>))
import Test.QuickCheck.Gen (Gen, arrayOf, chooseInt, elements, oneOf)
import Test.Room (all_success, quick_check)
import Test.Storage (codeGen, roomGen, roomKeyGen, strangeNameGen, stringOf, unsafeCode)

type EffectTest = { name :: String, test :: Effect Result }

room_record_tests :: Array EffectTest
room_record_tests = scope_tests <> decision_tests <> replica_tests

-- ── Generators ──

valueGen :: Gen String
valueGen = stringOf 0 6 $ NEA.cons' 'a' [ 'b', '{', '"', '1' ]

-- | A few rooms, so that generated records often share a key or a room.
smallRoomGen :: Gen Room
smallRoomGen = oneOf $ NEA.cons' (pure GlobalRoom)
  [ GameRoom <<< unsafeCode <$> elements (NEA.cons' "abc" [ "abcd", "x1" ])
  , roomGen
  ]

recordGen :: Gen RoomRecord
recordGen = do
  room <- smallRoomGen
  roomKey <- roomKeyGen
  value <- valueGen
  pure { key: printKey $ InRoom room roomKey, room: roomScope room, value }

-- | Records as a store holds them: at most one for each key.
recordsGen :: Gen (Array RoomRecord)
recordsGen = Array.nubByEq (\a b -> a.key == b.key) <$> arrayOf recordGen

generationsGen :: Array RoomRecord -> Gen (Array Generation)
generationsGen records = Array.nubByEq (\a b -> a.scope == b.scope)
  <$> arrayOf ({ scope: _, generation: _ } <$> scopeGen <*> chooseInt 0 5)
  where
    scopeGen = oneOf $ NEA.cons' (roomScope <$> smallRoomGen) [ elements $ NEA.cons' "*" $ _.room <$> records ]

foundGen :: Gen Found
foundGen = do
  records <- recordsGen
  generations <- generationsGen records
  pure { records, generations }

deviceKeyGen :: Gen DeviceKey
deviceKeyGen = elements $ NEA.cons' PlayerId allDeviceKeys

-- | localStorage as an old version left it, each entry with whether it is
-- | room state: room keys, device keys, and entries Domination never wrote,
-- | bare or under a room's prefix.
taggedEntriesGen :: Gen (Array { entry :: LegacyEntry, isRoomState :: Boolean })
taggedEntriesGen = Array.nubByEq (\a b -> a.entry.name == b.entry.name)
  <$> arrayOf (tagged <$> nameGen <*> valueGen)
  where
    tagged { name, isRoomState } value = { entry: { name, value }, isRoomState }
    nameGen = oneOf $ NEA.cons' ({ name: _, isRoomState: true } <<< printKey <$> (InRoom <$> smallRoomGen <*> roomKeyGen))
      [ { name: _, isRoomState: false } <<< printKey <<< OnDevice <$> deviceKeyGen
      , { name: _, isRoomState: false } <$> strangeNameGen
      , { name: _, isRoomState: false } <$> (scopedKey <$> roomGen <*> strangeNameGen)
      ]

legacyEntriesGen :: Gen (Array LegacyEntry)
legacyEntriesGen = map _.entry <$> taggedEntriesGen

-- ── A model of the database ──

type Model = { records :: Map String RoomRecord, generations :: Map String Int }

modelOf :: Found -> Model
modelOf { records, generations } =
  { records: Map.fromFoldable $ (\record -> Tuple record.key record) <$> records
  , generations: Map.fromFoldable $ (\{ scope, generation } -> Tuple scope generation) <$> generations
  }

-- | What a transaction finds: the records at `keys`, and every generation.
find :: Array String -> Model -> Found
find keys model =
  { records: Array.mapMaybe (flip Map.lookup model.records) keys
  , generations: (\(Tuple scope generation) -> { scope, generation }) <$> Map.toUnfoldable model.generations
  }

revised :: Revision -> Model -> Model
revised { puts, deletes, generations } model =
  { records: foldr Map.delete (foldr (\record -> Map.insert record.key record) model.records puts) deletes
  , generations: foldr (\{ scope, generation } -> Map.insert scope generation) model.generations generations
  }

generationIn :: Model -> String -> Int
generationIn model scope = maybe 0 identity $ Map.lookup scope model.generations

-- ── Scopes ──

scope_tests :: Array EffectTest
scope_tests =
  [ { name: "∀ room: scopeRoom undoes roomScope"
    , test: quick_check 300 do
        room <- roomGen
        pure $ scopeRoom (roomScope room) == Just room <?> show room
    }
  , { name: "∀ rooms: different rooms have different scopes"
    , test: quick_check 300 do
        a <- roomGen
        b <- roomGen
        pure $ (roomScope a /= roomScope b || a == b) <?> show a <> " and " <> show b
    }
  , { name: "∀ room code: the global room's scope is never a room code's"
    , test: quick_check 300 do
        code <- codeGen
        pure $ roomScope GlobalRoom /= roomScope (GameRoom code) <?> show code
    }
  , { name: "strings roomScope never prints aren't scopes"
    , test: pure $ assertEquals (scopeRoom <$> [ "", "ABC", "a b", "global room" ]) [ Nothing, Nothing, Nothing, Nothing ]
    }
  , { name: "∀ room key: its record has the printed key and its room's scope; device keys have no record"
    , test: quick_check 300 do
        room <- roomGen
        roomKey <- roomKeyGen
        deviceKey <- deviceKeyGen
        value <- valueGen
        let key = InRoom room roomKey
        pure $ all_success
          [ assertEquals (recordAt key value) (Just { key: printKey key, room: roomScope room, value })
          , assertEquals (scopeOf key) (Just $ roomScope room)
          , assertEquals (recordAt (OnDevice deviceKey) value) Nothing
          ]
    }
  , { name: "∀ localStorage: exactly the room keys Domination prints are legacy records, with their values"
    , test: quick_check 300 do
        entries <- taggedEntriesGen
        pure $ assertEquals
          ((\{ key, value } -> { name: key, value }) <$> legacyRecords (_.entry <$> entries))
          (_.entry <$> filter _.isRoomState entries)
    }
  , { name: "∀ legacy record: it carries the scope of the room its key names"
    , test: quick_check 300 do
        room <- roomGen
        roomKey <- roomKeyGen
        pure $ assertEquals
          (_.room <$> legacyRecords [ { name: printKey $ InRoom room roomKey, value: "" } ])
          [ roomScope room ]
    }
  , { name: "preferences, logs, the clear counter and unknown names are never legacy records"
    , test: pure $ assertEquals
        (_.key <$> legacyRecords
          [ { name: "username", value: "\"a\"" }
          , { name: "storage_generation", value: "3" }
          , { name: "debug_log", value: "[]" }
          , { name: "room/abc/mystery", value: "1" }
          , { name: "room/ABC/game_state", value: "1" }
          , { name: "game_state_10", value: "1" }
          , { name: "game_state", value: "{}" }
          , { name: "room/abc/game_state_9", value: "{}" }
          , { name: "room/abc/chat", value: "[]" }
          , { name: "mailbox_sync", value: "{}" }
          , { name: "room/abc/game_version", value: "{}" }
          ])
        [ "game_state", "room/abc/game_state_9", "room/abc/chat", "mailbox_sync", "room/abc/game_version" ]
    }
  , { name: "a record's size is its key's length plus its value's"
    , test: pure $ assertEquals (recordSize { key: "chat", value: "[1,2]" }) 9
    }
  ]

-- ── Decisions ──

decision_tests :: Array EffectTest
decision_tests =
  [ { name: "∀ database: a page writes its records, and only them, unless its room moved past the generation it read"
    , test: quick_check 300 do
        found <- foundGen
        scope <- roomScope <$> smallRoomGen
        generation <- chooseInt 0 5
        puts <- recordsGen
        pure $ case compare (generationOf scope found.generations) generation, flushDecision { scope, generation } puts found of
          GT, Abandon -> Success
          EQ, Commit revision -> assertEquals revision { puts, deletes: [], generations: [] }
          LT, Commit revision -> assertEquals revision { puts, deletes: [], generations: [ { scope, generation } ] }
          _, decision -> Failed $ show decision
    }
  , { name: "∀ database the browser emptied: a page's write puts its room back at the generation the page read"
    , test: quick_check 300 do
        scope <- roomScope <$> smallRoomGen
        generation <- chooseInt 0 5
        puts <- recordsGen
        let
          emptied = { records: Map.empty, generations: Map.empty }
          restored = case flushDecision { scope, generation } puts (find [] emptied) of
            Commit revision -> revised revision emptied
            Abandon -> emptied
        pure $ all_success
          [ assertEquals (Array.fromFoldable $ Map.values restored.records) (Array.sortWith _.key puts)
          , assertEquals (generationIn restored scope) generation
          ]
    }
  , { name: "∀ room nobody replaced: it is at generation 0"
    , test: quick_check 100 do
        scope <- roomScope <$> roomGen
        pure $ assertEquals (generationOf scope []) 0
    }
  , { name: "∀ import: afterwards the database holds every legacy record, and nothing else changed"
    , test: quick_check 300 do
        found <- foundGen
        legacy <- recordsGen
        let
          before = modelOf found
          keys = _.key <$> legacy
          after = revised (importDecision legacy $ find keys before) before
          untouched model = Map.filterKeys (not <<< (_ `elem` keys)) model.records
        pure $ all_success
          [ assertEquals (sort $ _.key <$> verifiedImports legacy (find keys after)) (sort keys)
          , assertEquals (untouched after) (untouched before)
          ]
    }
  , { name: "∀ import: a room moves to the next generation exactly when one of its records changed"
    , test: quick_check 300 do
        found <- foundGen
        legacy <- recordsGen
        let
          before = modelOf found
          after = revised (importDecision legacy $ find (_.key <$> legacy) before) before
          changed = nub $ _.room <$> filter (\record -> Map.lookup record.key before.records /= Just record) legacy
          scopes = nub $ (_.room <$> legacy) <> (_.scope <$> found.generations)
          step scope = generationIn after scope - generationIn before scope
        pure $ all (\scope -> step scope == (if scope `elem` changed then 1 else 0)) scopes
          <?> show (step <$> scopes)
    }
  , { name: "∀ import: importing the same records again changes nothing"
    , test: quick_check 300 do
        found <- foundGen
        legacy <- recordsGen
        let
          keys = _.key <$> legacy
          once = revised (importDecision legacy $ find keys $ modelOf found) (modelOf found)
        pure $ assertEquals (importDecision legacy $ find keys once) { puts: [], deletes: [], generations: [] }
    }
  , { name: "∀ database: only legacy records it holds exactly are verified"
    , test: quick_check 300 do
        found <- foundGen
        legacy <- recordsGen
        let verified = verifiedImports legacy found
        pure $ all_success
          [ all (_ `elem` found.records) verified <?> "verified a record the database doesn't hold"
          , all (_ `elem` verified) (filter (_ `elem` found.records) legacy) <?> "left out a record the database holds"
          ]
    }
  , { name: "legacy state replaces the database's, and a record localStorage changed meanwhile isn't verified"
    , test: pure $ all_success
        [ assertEquals (importDecision [ newer ] { records: [ older ], generations: [ { scope: "abc", generation: 4 } ] })
            { puts: [ newer ], deletes: [], generations: [ { scope: "abc", generation: 5 } ] }
        , assertEquals (verifiedImports [ newer ] { records: [ older ], generations: [] }) []
        , assertEquals (verifiedImports [ newer ] { records: [ newer ], generations: [] }) [ newer ]
        ]
    }
  , { name: "∀ erase: it deletes exactly the records found and moves exactly their rooms on by one"
    , test: quick_check 300 do
        found <- foundGen
        chosen <- chooseInt 0 (length found.records)
        let
          before = modelOf found
          keys = Array.take chosen $ _.key <$> found.records
          erased = find keys before
          after = revised (eraseDecision erased) before
          rooms = nub $ _.room <$> erased.records
          scopes = nub $ (_.room <$> found.records) <> (_.scope <$> found.generations)
          step scope = generationIn after scope - generationIn before scope
        pure $ all_success
          [ assertEquals (Map.keys after.records) (Map.keys $ Map.filterKeys (not <<< (_ `elem` keys)) before.records)
          , all (\scope -> step scope == (if scope `elem` rooms then 1 else 0)) scopes <?> show (step <$> scopes)
          ]
    }
  , { name: "∀ erase or changing import: a page that read the room before may no longer write it"
    , test: quick_check 300 do
        found <- foundGen
        legacy <- recordsGen
        let
          before = modelOf found
          keys = _.key <$> legacy
          imported = revised (importDecision legacy $ find keys before) before
          erased = revised (eraseDecision $ find keys before) before
          readBefore scope = { scope, generation: generationIn before scope }
          refused model record = flushDecision (readBefore record.room) [ record ] (find [] model) == Abandon
          changed = filter (\record -> Map.lookup record.key before.records /= Just record) legacy
          held = Array.mapMaybe (flip Map.lookup before.records) keys
        pure $ all_success
          [ all (refused imported) changed <?> "wrote over an import"
          , all (refused erased) held <?> "wrote an erased record back"
          ]
    }
  ]
  where
    older = { key: "room/abc/game_state", room: "abc", value: "1" }
    newer = older { value = "2" }

-- ── The page's copy ──

data Step = Write String String | Begin | End Boolean | Resend

stepsGen :: Gen (Array Step)
stepsGen = arrayOf $ oneOf $ NEA.cons' (Write <$> keyGen <*> valueGen)
  [ pure Begin
  , End <$> elements (NEA.cons' true [ true, false ])
  , pure Resend
  ]
  where
    keyGen = elements $ NEA.cons' "a" [ "b", "c" ]

-- | A page and its database: `sent` are the database writes under way,
-- | oldest first, each with the page's copy as it was when the write began.
type World =
  { replica :: Replica
  , copy :: Map String String
  , stored :: Map String String
  , sent :: List { batch :: Batch, copy :: Map String String }
  , cuts :: Array Boolean
  }

-- | The database runs writes in the order they began; one that succeeds
-- | stores its whole batch, one that fails stores nothing.
run :: World -> Step -> World
run world = case _ of
  Write key value -> world
    { replica = Replica.write key value world.replica, copy = Map.insert key value world.copy }
  Begin -> world
    { sent = List.snoc world.sent { batch: Replica.pending world.replica, copy: world.copy } }
  Resend -> world { replica = Replica.resend world.replica }
  End succeeded -> case world.sent of
    Nil -> world
    write : later -> (if succeeded then commit write else identity) world { sent = later }

commit :: { batch :: Batch, copy :: Map String String } -> World -> World
commit { batch, copy } world = world
  { replica = Replica.settle batch world.replica
  , stored = stored
  , cuts = Array.snoc world.cuts $ stored == copy
  }
  where
    stored = foldl (\held { key, value } -> Map.insert key value held) world.stored batch

replica_tests :: Array EffectTest
replica_tests =
  [ { name: "∀ records: a hydrated copy holds exactly them, all confirmed"
    , test: quick_check 300 do
        records <- recordsGen
        let replica = Replica.hydrate records
        pure $ all_success
          [ all (\{ key, value } -> Replica.lookup key replica == Just value) records <?> "a record is missing"
          , assertEquals (Replica.pending replica) []
          , assertEquals (Replica.unsaved replica) []
          ]
    }
  , { name: "∀ writes: the copy reads back the last value written at each key, and holds no key never written"
    , test: quick_check 300 do
        steps <- stepsGen
        let world = foldl run start steps
        pure $ all_success
          [ all (\key -> Replica.lookup key world.replica == Map.lookup key world.copy) [ "a", "b", "c" ] <?> "read a stale value"
          , isNothing (Replica.lookup "never" world.replica) <?> "invented a value"
          ]
    }
  , { name: "∀ writes and database writes, failing or not: one that commits leaves the database equal to the copy as it was when that write began"
    , test: quick_check 500 do
        steps <- stepsGen
        let world = foldl run start steps
        pure $ all identity world.cuts <?> show world.cuts
    }
  , { name: "∀ writes and database writes: once nothing is unconfirmed and none is under way, the database equals the copy"
    , test: quick_check 500 do
        steps <- stepsGen
        let world = foldl run start $ steps <> [ Begin, End true ]
        pure $ (not (null (Replica.pending world.replica) && List.null world.sent) || world.stored == world.copy)
          <?> show world.stored
    }
  , { name: "∀ writes: a record whose every database write failed stays unconfirmed, with its latest value"
    , test: quick_check 300 do
        steps <- stepsGen
        let
          failing = map (case _ of
            End _ -> End false
            step -> step) steps
          world = foldl run start failing
        pure $ assertEquals
          (sort $ (\{ key, value } -> Tuple key value) <$> Replica.pending world.replica)
          (Map.toUnfoldable world.copy)
    }
  , { name: "∀ writes and database writes: after forgetting every confirmation, the next write carries the whole copy"
    , test: quick_check 300 do
        steps <- stepsGen
        let world = foldl run start $ steps <> [ Resend ]
        pure $ assertEquals
          (sort $ (\{ key, value } -> Tuple key value) <$> Replica.pending world.replica)
          (Map.toUnfoldable world.copy)
    }
  , { name: "a record written again while its write is under way stays unconfirmed"
    , test: pure $ assertEquals
        (Replica.unsaved (foldl run start [ Write "a" "1", Begin, Write "a" "2", End true ]).replica)
        [ "a" ]
    }
  ]
  where
    start = { replica: Replica.hydrate ([] :: Array RoomRecord), copy: Map.empty, stored: Map.empty, sent: Nil, cuts: [] }
