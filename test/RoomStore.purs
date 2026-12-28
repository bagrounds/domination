module Test.RoomStore (AffTest, room_store_tests, run_aff_section) where

import Prelude

import Data.Array (all, any, filter, length, sort, sortWith)
import Data.Array as Array
import Data.Either (Either(..), either, hush, isLeft, isRight)
import Data.Foldable (for_, traverse_)
import Data.Maybe (Maybe(..), isJust, isNothing, maybe)
import Data.String (Pattern(..), contains)
import Data.Traversable (for, traverse)
import Data.Tuple (Tuple(..), fst, snd)
import Domination.Capability.KeptRooms as KeptRooms
import Domination.Capability.RoomDatabase (Connection, Durability(..), Outcome(..))
import Domination.Capability.RoomDatabase as RoomDatabase
import Domination.Capability.RoomStore (Legacy, RoomStore)
import Domination.Capability.RoomStore as RoomStore
import Domination.Capability.Storage (loadFrom, saveIn)
import Domination.Data.Home (Listing(..), listed, summary)
import Domination.Data.Room (Room(..))
import Domination.Data.RoomRecord (Decision(..), KeptRoom, RoomRecord, databaseName, eraseDecision, generationOf)
import Domination.Data.RoomScope (LegacyEntry, legacyRecords, roomScope)
import Domination.Data.StorageError (BrowserFailure, Fallback(..), LoadError(..), SaveError(..))
import Domination.Data.StorageKey (RoomKey(..), StorageKey(..), printKey)
import Effect (Effect)
import Effect.Aff (Aff, Fiber, Milliseconds(..), attempt, delay, error, forkAff, joinFiber, killFiber, message)
import Effect.Aff.Compat (EffectFnAff, fromEffectFnAff)
import Effect.Class (liftEffect)
import Effect.Console (log)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Halogen.Subscription as Subscription
import Test.QuickCheck (Result(..), assertEquals, (<?>))
import Test.QuickCheck.Gen (Gen, arrayOf, chooseInt, randomSample')
import Test.Home (savedGame)
import Test.Room (all_success)
import Test.RoomRecord (legacyEntriesGen)
import Test.Storage (roomKeyGen, unsafeCode)

type AffTest = { name :: String, test :: Aff Result }

type StoredEntry = { key :: String, room :: String, value :: String, savedAt :: Number }

type Schema = { version :: Int, stores :: Array String, entriesKeyPath :: String, entriesIndexes :: Array String }

foreign import freshBrowser :: Effect Unit
foreign import withoutIndexedDb :: Effect Unit
foreign import storedEntriesImpl :: String -> EffectFnAff (Array StoredEntry)
foreign import putAnythingImpl :: forall a. String -> a -> EffectFnAff Unit
foreign import upgradeBeyondImpl :: String -> EffectFnAff Unit
foreign import deleteDatabaseImpl :: String -> EffectFnAff Unit
foreign import schemaImpl :: String -> EffectFnAff Schema
foreign import foreignDatabaseImpl :: String -> EffectFnAff Unit

-- | A browser whose database answers only when the test says so.
foreign import scriptedBrowser
  :: Effect { succeed :: Effect Unit, block :: Effect Unit, fail :: String -> Effect Unit, closed :: Effect Boolean }

foreign import closeUnannounced :: Connection -> Effect Unit

-- | Makes every write fail as a full disk does, until the returned effect
-- | runs.
foreign import refuseWritesAsFull :: Effect (Effect Unit)

-- | A browser where asking for the database throws.
foreign import throwingBrowser :: String -> Effect Unit

-- ── The runner ──

testLimit :: Milliseconds
testLimit = Milliseconds 10000.0

-- | A test that hangs or throws fails; it never stops the suite.
within :: Milliseconds -> Aff Result -> Aff Result
within limit test = do
  running <- forkAff test
  watchdog <- forkAff $ delay limit *> killFiber (error "timed out") running
  outcome <- attempt $ joinFiber running
  killFiber (error "finished") watchdog
  pure $ either (Failed <<< message) identity outcome

run_aff_section :: String -> Array AffTest -> Aff { passed :: Int, failed :: Int }
run_aff_section name tests = do
  liftEffect $ log $ "── " <> name <> " ──"
  results <- traverse run tests
  let passed = length $ filter identity results
  liftEffect $ log $ "  " <> show passed <> "/" <> show (length tests) <> " passed"
  liftEffect $ log ""
  pure { passed, failed: length tests - passed }
  where
    run { name: title, test } = do
      result <- within testLimit $ liftEffect freshBrowser *> test
      liftEffect $ case result of
        Success -> true <$ log ("  ✓ " <> title)
        Failed reason -> false <$ log ("  ✗ " <> title <> ": " <> reason)

-- ── A browser to test in ──

-- | localStorage's stand-in: an old version's entries, room state and all.
type Shelf = Ref (Array LegacyEntry)

shelve :: Array LegacyEntry -> Aff Shelf
shelve = liftEffect <<< Ref.new

-- | Removes an entry only while it still holds the record's value.
removeUnchanged :: Shelf -> RoomRecord -> Effect Boolean
removeUnchanged shelf { key, value } = do
  entries <- Ref.read shelf
  let unchanged = any (_ == { name: key, value }) entries
  when unchanged $ Ref.write (filter ((_ /= key) <<< _.name) entries) shelf
  pure unchanged

-- | A browser that can't remember whether its rooms moved to the database.
legacyOn :: Shelf -> Legacy
legacyOn shelf =
  { snapshot: legacyRecords <$> Ref.read shelf
  , remove: removeUnchanged shelf
  , moved: pure false
  , markMoved: pure unit
  }

-- | A browser that remembers, in `moved`, that its rooms are in the database.
legacyRemembering :: Ref Boolean -> Shelf -> Legacy
legacyRemembering moved shelf = (legacyOn shelf) { moved = Ref.read moved, markMoved = Ref.write true moved }

unreachable :: Aff (Either BrowserFailure Connection)
unreachable = pure $ Left { name: "TimeoutError", message: "IndexedDB did not open" }

-- | An old tab that writes `values` to an entry, one each time the entry is
-- | about to leave localStorage.
legacyRewrittenBy :: Ref (Array String) -> String -> Shelf -> Legacy
legacyRewrittenBy values name shelf = (legacyOn shelf)
  { remove = \record -> do
      next <- Array.uncons <$> Ref.read values
      for_ next \{ head, tail } -> do
        Ref.write tail values
        Ref.modify_ (map \held -> if held.name == name then held { value = head } else held) shelf
      removeUnchanged shelf record
  }

-- | Asks for the database and comes back once the browser has the request.
asked :: Aff (Fiber (Either BrowserFailure Connection))
asked = forkAff connecting <* delay (Milliseconds 1.0)

connecting :: Aff (Either BrowserFailure Connection)
connecting = RoomDatabase.open $ Milliseconds 5000.0

openRoom :: Legacy -> Room -> Aff RoomStore
openRoom legacy = RoomStore.open connecting legacy <<< roomScope

-- | The connections a page opened, newest last, and whether the database
-- | can be reached at all.
type Line = { opened :: Ref (Array Connection), reachable :: Ref Boolean }

line :: Aff Line
line = liftEffect $ { opened: _, reachable: _ } <$> Ref.new [] <*> Ref.new true

connectingOn :: Line -> Aff (Either BrowserFailure Connection)
connectingOn { opened, reachable } = liftEffect (Ref.read reachable) >>= if _
  then connecting >>= traverse \connection -> connection <$ liftEffect (Ref.modify_ (_ <> [ connection ]) opened)
  else pure $ Left { name: "UnknownError", message: "unreachable" }

-- | Closes every connection the page opened, behind its back.
cut :: Line -> Aff Unit
cut { opened } = liftEffect $ Ref.read opened >>= traverse_ closeUnannounced

-- | A page of a browser whose localStorage holds no room state.
visit :: Room -> Aff RoomStore
visit room = shelve [] >>= \shelf -> openRoom (legacyOn shelf) room

-- | Everything the database holds, once every write requested so far has
-- | ended: a write is sent right after the code that saved, and the database
-- | runs transactions in the order they were asked for.
stored :: Aff (Array StoredEntry)
stored = delay (Milliseconds 1.0) *> fromEffectFnAff (storedEntriesImpl databaseName)

-- | The same, once a write that had to find a new connection has ended too.
settled :: Aff (Array (Tuple String String))
settled = delay (Milliseconds 50.0) *> storedValues

storedValues :: Aff (Array (Tuple String String))
storedValues = sort <<< map (\{ key, value } -> Tuple key value) <$> stored

-- | Collects the saves the database refuses after `save` accepted them.
refusals :: RoomStore -> Aff (Ref (Array SaveError))
refusals store = liftEffect do
  heard <- Ref.new []
  void $ Subscription.subscribe (RoomStore.lateFailures store) \refusal -> Ref.modify_ (_ <> [ refusal ]) heard
  pure heard

save :: RoomStore -> StorageKey -> String -> Aff (Either SaveError Unit)
save store key value = liftEffect $ saveIn key value store

load :: RoomStore -> StorageKey -> Aff (Either LoadError String)
load store key = liftEffect $ loadFrom key store

generation :: Room -> Aff Int
generation room = connecting >>= case _ of
  Left _ -> pure (-1)
  Right connection -> either (const (-1)) (generationOf (roomScope room) <<< _.generations)
    <$> RoomDatabase.readRoom connection (roomScope room)

roomA :: Room
roomA = GameRoom $ unsafeCode "abc"

roomB :: Room
roomB = GameRoom $ unsafeCode "xyz"

game :: Room -> StorageKey
game room = InRoom room CurrentGame

-- | The value `save` stores for a string: its JSON text.
json :: String -> String
json = show

entry :: StorageKey -> String -> LegacyEntry
entry key value = { name: printKey key, value: json value }

isSuperseded :: SaveError -> Boolean
isSuperseded = case _ of
  Superseded _ -> true
  _ -> false

samples :: forall a. Int -> Gen a -> Aff (Array a)
samples count = liftEffect <<< randomSample' count

-- ── Tests ──

room_store_tests :: Array AffTest
room_store_tests = schema_tests <> saving_tests <> import_tests <> generation_tests <> reconnection_tests <> unavailable_tests <> inspection_tests <> kept_room_tests

schema_tests :: Array AffTest
schema_tests =
  [ { name: "a new database is at version 2, with entries keyed by key and indexed by room, generations, and learning"
    , test: do
        _ <- visit GlobalRoom
        schema <- fromEffectFnAff $ schemaImpl databaseName
        pure $ assertEquals schema
          { version: 2, stores: [ "entries", "generations", "learning" ], entriesKeyPath: "key", entriesIndexes: [ "room" ] }
    }
  , { name: "a room never saved opens empty, in the database, at generation 0"
    , test: do
        store <- visit roomA
        loaded <- load store $ game roomA
        reached <- generation roomA
        pure $ all_success
          [ assertEquals (RoomStore.databaseFault store) Nothing
          , assertEquals loaded (Left $ Absent { key: "room/abc/game_state" })
          , assertEquals reached 0
          ]
    }
  ]

saving_tests :: Array AffTest
saving_tests =
  [ { name: "a page reads its own save back at once, and the database has it a moment later"
    , test: do
        store <- visit roomA
        saved <- save store (game roomA) "turn 1"
        loaded <- load store $ game roomA
        later <- storedValues
        pure $ all_success
          [ assertEquals saved (Right unit)
          , assertEquals loaded (Right "turn 1")
          , assertEquals later [ Tuple "room/abc/game_state" $ json "turn 1" ]
          ]
    }
  , { name: "∀ saves in a room: a page opening the room afterwards loads the last value saved at each key"
    , test: do
        scenarios <- samples 25 $ arrayOf $ Tuple <$> roomKeyGen <*> (show <$> chooseInt 0 9)
        all_success <$> for scenarios \saves -> do
          liftEffect freshBrowser
          first <- visit roomA
          for_ saves \(Tuple key value) -> save first (InRoom roomA key) value
          _ <- stored
          second <- visit roomA
          loaded <- for (Array.nubEq $ fst <$> saves) \key -> Tuple key <$> load second (InRoom roomA key)
          let lastSaved key = snd <$> Array.last (filter ((_ == key) <<< fst) saves)
          pure $ all (\(Tuple key value) -> hush value == lastSaved key) loaded <?> show saves
    }
  , { name: "saves made together reach the database together, each tagged with its room and when it was saved"
    , test: do
        store <- visit GlobalRoom
        _ <- save store (InRoom GlobalRoom $ UndoStep 3) "step 3"
        _ <- save store (game GlobalRoom) "step 3"
        _ <- save store (InRoom GlobalRoom Chat) "hello"
        entries <- stored
        pure $ all_success
          [ assertEquals (sort $ _.key <$> entries) [ "chat", "game_state", "game_state_3" ]
          , assertEquals (Array.nub $ _.room <$> entries) [ "*" ]
          , assertEquals (length $ Array.nub $ _.savedAt <$> entries) 1
          , all ((_ > 0.0) <<< _.savedAt) entries <?> "a record has no time"
          ]
    }
  , { name: "a save the database confirmed is not sent again; one changed since is"
    , test: do
        store <- visit roomA
        _ <- save store (game roomA) "turn 1"
        first <- stored
        _ <- save store (InRoom roomA Chat) "hello"
        second <- stored
        let savedAt key = map _.savedAt <<< Array.find ((_ == key) <<< _.key)
        pure $ all_success
          [ assertEquals (savedAt "room/abc/game_state" second) (savedAt "room/abc/game_state" first)
          , isJust (savedAt "room/abc/chat" second) <?> "the later save is missing"
          ]
    }
  , { name: "a page saves and loads only its own room: another room's key is refused, and nothing is written"
    , test: do
        store <- visit roomA
        saved <- save store (game roomB) "theirs"
        loaded <- load store $ game roomB
        entries <- stored
        pure $ all_success
          [ assertEquals saved $ Left $ SaveRejected
              { key: "room/xyz/game_state", chars: 27, detail: "this page holds room \"abc\" only" }
          , assertEquals loaded $ Left $ LoadUnavailable
              { key: "room/xyz/game_state", detail: "this page holds room \"abc\" only" }
          , assertEquals (_.key <$> entries) []
          ]
    }
  , { name: "a stored value that isn't the JSON asked for is unreadable, not absent"
    , test: do
        _ <- visit roomA
        fromEffectFnAff $ putAnythingImpl databaseName { key: "room/abc/game_state", room: "abc", value: "{ not json" }
        store <- visit roomA
        loaded <- load store $ game roomA
        pure $ case loaded of
          Left (Unreadable { key }) -> assertEquals key "room/abc/game_state"
          other -> Failed $ show other
    }
  ]

import_tests :: Array AffTest
import_tests =
  [ { name: "∀ localStorage: opening a room moves exactly the room state into the database, and leaves every other entry"
    , test: do
        scenarios <- samples 25 legacyEntriesGen
        all_success <$> for scenarios \entries -> do
          liftEffect freshBrowser
          shelf <- shelve entries
          store <- openRoom (legacyOn shelf) roomA
          left <- liftEffect $ Ref.read shelf
          moved <- storedValues
          let roomState = legacyRecords entries
          pure $ all_success
            [ assertEquals (RoomStore.databaseFault store) Nothing
            , assertEquals moved (sort $ (\{ key, value } -> Tuple key value) <$> roomState)
            , assertEquals left (filter (\{ name } -> not $ any ((_ == name) <<< _.key) roomState) entries)
            ]
    }
  , { name: "moved room state loads in its own room, and only there"
    , test: do
        shelf <- shelve [ entry (game roomA) "their game", entry (game GlobalRoom) "global game", { name: "username", value: json "me" } ]
        here <- openRoom (legacyOn shelf) roomA
        elsewhere <- openRoom (legacyOn shelf) GlobalRoom
        empty <- openRoom (legacyOn shelf) roomB
        loaded <- traverse (\(Tuple store room) -> load store $ game room)
          [ Tuple here roomA, Tuple elsewhere GlobalRoom, Tuple empty roomB ]
        pure $ assertEquals loaded
          [ Right "their game", Right "global game", Left $ Absent { key: "room/xyz/game_state" } ]
    }
  , { name: "moved records keep their rooms: each is indexed under its own room's scope"
    , test: do
        shelf <- shelve [ entry (game roomA) "a", entry (InRoom roomB Chat) "b", entry (game GlobalRoom) "g" ]
        _ <- openRoom (legacyOn shelf) roomA
        entries <- stored
        pure $ assertEquals (sort $ (\{ key, room } -> Tuple key room) <$> entries)
          [ Tuple "game_state" "*", Tuple "room/abc/game_state" "abc", Tuple "room/xyz/chat" "xyz" ]
    }
  , { name: "opening again moves nothing and replaces no room"
    , test: do
        shelf <- shelve [ entry (game roomA) "their game" ]
        _ <- openRoom (legacyOn shelf) roomA
        first <- stored
        reached <- generation roomA
        _ <- openRoom (legacyOn shelf) roomA
        second <- stored
        again <- generation roomA
        pure $ all_success [ assertEquals second first, assertEquals again reached, assertEquals reached 1 ]
    }
  , { name: "room state still in localStorage replaces what the database holds: it was written after the last move"
    , test: do
        shelf <- shelve []
        first <- openRoom (legacyOn shelf) roomA
        _ <- save first (game roomA) "from the database"
        _ <- stored
        liftEffect $ Ref.write [ entry (game roomA) "from an old tab" ] shelf
        second <- openRoom (legacyOn shelf) roomA
        loaded <- load second $ game roomA
        left <- liftEffect $ Ref.read shelf
        pure $ all_success [ assertEquals loaded (Right "from an old tab"), assertEquals left [] ]
    }
  , { name: "a record an old tab rewrites while it is moved stays in localStorage, and the next round moves the newer value"
    , test: do
        shelf <- shelve [ entry (game roomA) "turn 1", entry (InRoom roomA Chat) "hi" ]
        rewrites <- liftEffect $ Ref.new [ json "turn 2" ]
        store <- openRoom (legacyRewrittenBy rewrites "room/abc/game_state" shelf) roomA
        loaded <- load store $ game roomA
        left <- liftEffect $ Ref.read shelf
        moved <- storedValues
        pure $ all_success
          [ assertEquals loaded (Right "turn 2")
          , assertEquals left []
          , assertEquals moved [ Tuple "room/abc/chat" $ json "hi", Tuple "room/abc/game_state" $ json "turn 2" ]
          ]
    }
  , { name: "a record that never stops changing is never lost: it stays in localStorage after the last round"
    , test: do
        shelf <- shelve [ entry (game roomA) "turn 0" ]
        rewrites <- liftEffect $ Ref.new $ json <<< append "turn " <<< show <$> Array.range 1 20
        store <- openRoom (legacyRewrittenBy rewrites "room/abc/game_state" shelf) roomA
        left <- liftEffect $ Ref.read shelf
        unused <- liftEffect $ Ref.read rewrites
        pure $ all_success
          [ assertEquals (RoomStore.databaseFault store) Nothing
          , assertEquals (_.name <$> left) [ "room/abc/game_state" ]
          , assertEquals (20 - length unused) RoomStore.maxImportRounds
          ]
    }
  , { name: "when the database can't take the room state, none of it leaves localStorage"
    , test: do
        fromEffectFnAff $ upgradeBeyondImpl databaseName
        shelf <- shelve [ entry (game roomA) "their game" ]
        store <- openRoom (legacyOn shelf) roomA
        left <- liftEffect $ Ref.read shelf
        pure $ all_success
          [ isJust (RoomStore.databaseFault store) <?> "opened a database from a later version"
          , assertEquals left [ entry (game roomA) "their game" ]
          ]
    }
  ]

generation_tests :: Array AffTest
generation_tests =
  [ { name: "a page that read a room before it was replaced can't write it: the write is refused whole, and the page is told"
    , test: do
        shelf <- shelve []
        stale <- openRoom (legacyOn shelf) roomA
        heard <- refusals stale
        liftEffect $ Ref.write [ entry (game roomA) "from an old tab" ] shelf
        _ <- openRoom (legacyOn shelf) roomA
        accepted <- save stale (game roomA) "from the stale page"
        _ <- save stale (InRoom roomA Chat) "also stale"
        entries <- storedValues
        told <- liftEffect $ Ref.read heard
        refused <- save stale (game roomA) "again"
        pure $ all_success
          [ assertEquals accepted (Right unit)
          , assertEquals entries [ Tuple "room/abc/game_state" $ json "from an old tab" ]
          , assertEquals told [ Superseded { key: "abc" } ]
          , assertEquals refused (Left $ Superseded { key: "room/abc/game_state" })
          ]
    }
  , { name: "erasing a room's records deletes them for good: a page holding them can't write them back, and other rooms go on"
    , test: do
        mine <- visit roomA
        theirs <- visit roomB
        heard <- refusals mine
        _ <- save mine (game roomA) "mine"
        _ <- save mine (InRoom roomA Chat) "mine"
        _ <- save theirs (game roomB) "theirs"
        _ <- stored
        erased <- connecting >>= either (pure <<< Left) \connection -> RoomDatabase.revise connection Relaxed
          (pure [ "room/abc/game_state", "room/abc/chat", "room/abc/never-saved" ])
          (pure <<< Commit <<< eraseDecision)
        _ <- save mine (game roomA) "written back"
        _ <- save theirs (game roomB) "theirs, later"
        entries <- storedValues
        told <- liftEffect $ Ref.read heard
        reached <- traverse generation [ roomA, roomB ]
        pure $ all_success
          [ assertEquals erased (Right Committed)
          , assertEquals entries [ Tuple "room/xyz/game_state" $ json "theirs, later" ]
          , all isSuperseded told && length told == 1 <?> show told
          , assertEquals reached [ 1, 0 ]
          ]
    }
  , { name: "erasing records that aren't there changes nothing and replaces no room"
    , test: do
        store <- visit roomA
        _ <- save store (game roomA) "mine"
        _ <- stored
        erased <- connecting >>= either (pure <<< Left) \connection -> RoomDatabase.revise connection Relaxed
          (pure [ "room/abc/chat" ])
          (pure <<< Commit <<< eraseDecision)
        _ <- save store (game roomA) "still mine"
        entries <- storedValues
        pure $ all_success
          [ assertEquals erased (Right Committed)
          , assertEquals entries [ Tuple "room/abc/game_state" $ json "still mine" ]
          ]
    }
  , { name: "a decision not to write leaves the database as it was"
    , test: do
        store <- visit roomA
        _ <- save store (game roomA) "mine"
        _ <- stored
        outcome <- connecting >>= either (pure <<< Left) \connection ->
          RoomDatabase.revise connection Relaxed (pure []) (const $ pure Abandon)
        entries <- storedValues
        pure $ all_success
          [ assertEquals outcome (Right Abandoned)
          , assertEquals entries [ Tuple "room/abc/game_state" $ json "mine" ]
          ]
    }
  , { name: "deleting the database takes it from an open page, which is told and stops saving"
    , test: do
        store <- visit roomA
        heard <- refusals store
        _ <- save store (game roomA) "mine"
        _ <- stored
        fromEffectFnAff $ deleteDatabaseImpl databaseName
        told <- liftEffect $ Ref.read heard
        refused <- save store (game roomA) "after"
        pure $ all_success
          [ assertEquals told [ Superseded { key: "abc" } ]
          , assertEquals refused (Left $ Superseded { key: "room/abc/game_state" })
          ]
    }
  ]

reconnection_tests :: Array AffTest
reconnection_tests =
  [ { name: "a save after the browser closed the connection goes out on a new one, and nobody is told"
    , test: do
        wire <- line
        shelf <- shelve []
        store <- RoomStore.open (connectingOn wire) (legacyOn shelf) $ roomScope roomA
        heard <- refusals store
        _ <- save store (game roomA) "turn 1"
        _ <- stored
        cut wire
        _ <- save store (game roomA) "turn 2"
        entries <- settled
        told <- liftEffect $ Ref.read heard
        connections <- liftEffect $ length <$> Ref.read wire.opened
        pure $ all_success
          [ assertEquals entries [ Tuple "room/abc/game_state" $ json "turn 2" ]
          , assertEquals told []
          , assertEquals connections 2
          ]
    }
  , { name: "when the browser also emptied the database, the page's whole room goes back, at the generation the page read"
    , test: do
        wire <- line
        shelf <- shelve [ entry (InRoom roomA Chat) "hello" ]
        store <- RoomStore.open (connectingOn wire) (legacyOn shelf) $ roomScope roomA
        heard <- refusals store
        _ <- save store (InRoom roomA $ UndoStep 1) "turn 1"
        _ <- stored
        before <- generation roomA
        cut wire
        fromEffectFnAff $ deleteDatabaseImpl databaseName
        _ <- save store (game roomA) "turn 2"
        entries <- settled
        told <- liftEffect $ Ref.read heard
        after <- generation roomA
        pure $ all_success
          [ assertEquals entries
              [ Tuple "room/abc/chat" $ json "hello"
              , Tuple "room/abc/game_state" $ json "turn 2"
              , Tuple "room/abc/game_state_1" $ json "turn 1"
              ]
          , assertEquals told []
          , assertEquals [ before, after ] [ 1, 1 ]
          ]
    }
  , { name: "when the database can't be reached again the save is refused once, and goes out with the next save that can"
    , test: do
        wire <- line
        shelf <- shelve []
        store <- RoomStore.open (connectingOn wire) (legacyOn shelf) $ roomScope roomA
        heard <- refusals store
        cut wire
        liftEffect $ Ref.write false wire.reachable
        _ <- save store (game roomA) "turn 1"
        _ <- settled
        told <- liftEffect $ Ref.read heard
        loaded <- load store $ game roomA
        liftEffect $ Ref.write true wire.reachable
        _ <- save store (InRoom roomA Chat) "hello"
        entries <- settled
        later <- liftEffect $ Ref.read heard
        pure $ all_success
          [ case told of
              [ SaveRejected { key, detail } ] -> all_success
                [ assertEquals key "room/abc/game_state"
                , contains (Pattern "InvalidStateError") detail <?> detail
                ]
              other -> Failed $ show other
          , assertEquals loaded (Right "turn 1")
          , assertEquals entries
              [ Tuple "room/abc/chat" $ json "hello", Tuple "room/abc/game_state" $ json "turn 1" ]
          , assertEquals (length later) 1
          ]
    }
  , { name: "a full storage is refused without trying another connection"
    , test: do
        wire <- line
        shelf <- shelve []
        store <- RoomStore.open (connectingOn wire) (legacyOn shelf) $ roomScope roomA
        heard <- refusals store
        restore <- liftEffect refuseWritesAsFull
        _ <- save store (game roomA) "turn 1"
        _ <- settled
        liftEffect restore
        told <- liftEffect $ Ref.read heard
        connections <- liftEffect $ length <$> Ref.read wire.opened
        pure $ all_success
          [ case told of
              [ QuotaExceeded { key } ] -> assertEquals key "room/abc/game_state"
              other -> Failed $ show other
          , assertEquals connections 1
          ]
    }
  ]

unavailable_tests :: Array AffTest
unavailable_tests =
  [ { name: "in a browser without IndexedDB the room stays in localStorage, and the page says why"
    , test: do
        liftEffect withoutIndexedDb
        shelf <- shelve [ entry (game roomA) "their game" ]
        store <- openRoom (legacyOn shelf) roomA
        kept <- liftEffect $ RoomStore.saveRecord { key: "room/abc/game_state", room: "abc", value: "1" } store
        held <- liftEffect $ RoomStore.loadRecord { key: "room/abc/game_state", room: "abc" } store
        left <- liftEffect $ Ref.read shelf
        pure $ all_success
          [ assertEquals (RoomStore.databaseFault store)
              (Just { detail: "NotSupportedError: IndexedDB is not available in this browser", fallback: ToLocalStorage })
          , isNothing kept <?> "saved to a database that isn't there"
          , isNothing held <?> "loaded from a database that isn't there"
          , assertEquals left [ entry (game roomA) "their game" ]
          ]
    }
  , { name: "opening the database is remembered outside it; failing to open it isn't"
    , test: do
        moved <- liftEffect $ Ref.new false
        shelf <- shelve []
        _ <- RoomStore.open unreachable (legacyRemembering moved shelf) $ roomScope roomA
        before <- liftEffect $ Ref.read moved
        _ <- openRoom (legacyRemembering moved shelf) roomA
        after <- liftEffect $ Ref.read moved
        pure $ assertEquals [ before, after ] [ false, true ]
    }
  , { name: "once rooms are in the database, a page that can't open it keeps its room in memory only, and the next page finds the database's room untouched"
    , test: do
        moved <- liftEffect $ Ref.new false
        shelf <- shelve []
        first <- openRoom (legacyRemembering moved shelf) roomA
        _ <- save first (InRoom roomA Chat) "a long history"
        _ <- stored
        cutOff <- RoomStore.open unreachable (legacyRemembering moved shelf) $ roomScope roomA
        missing <- load cutOff $ InRoom roomA Chat
        saved <- save cutOff (InRoom roomA Chat) "one message"
        held <- load cutOff $ InRoom roomA Chat
        left <- liftEffect $ Ref.read shelf
        later <- openRoom (legacyRemembering moved shelf) roomA
        found <- load later $ InRoom roomA Chat
        reached <- generation roomA
        pure $ all_success
          [ assertEquals (RoomStore.databaseFault cutOff)
              (Just { detail: "TimeoutError: IndexedDB did not open", fallback: ToMemory })
          , assertEquals missing (Left $ Absent { key: "room/abc/chat" })
          , assertEquals saved (Right unit)
          , assertEquals held (Right "one message")
          , assertEquals left []
          , assertEquals found (Right "a long history")
          , assertEquals reached 0
          ]
    }
  , { name: "the page's shared connection is opened again after it was given up, and asked for again after a reopening failed"
    , test: do
        first <- RoomDatabase.connect
        liftEffect $ traverse_ RoomDatabase.discard first
        liftEffect withoutIndexedDb
        failed <- RoomDatabase.connect
        liftEffect freshBrowser
        again <- RoomDatabase.connect
        listed <- either (pure <<< Left) RoomDatabase.list again
        liftEffect $ traverse_ RoomDatabase.discard again
        pure $ all_success
          [ isRight first <?> "didn't open at first"
          , assertEquals (either _.name (const "opened") failed) "NotSupportedError"
          , assertEquals listed (Right [])
          ]
    }
  , { name: "a database left by a later version of Domination isn't opened or changed"
    , test: do
        fromEffectFnAff $ upgradeBeyondImpl databaseName
        store <- visit roomA
        pure $ maybe (Failed "opened it") (\fault -> contains (Pattern "VersionError") fault <?> fault)
          $ _.detail <$> RoomStore.databaseFault store
    }
  , { name: "a database by the same name that something else made is left alone, with its room state still in localStorage"
    , test: do
        fromEffectFnAff $ foreignDatabaseImpl databaseName
        shelf <- shelve [ entry (game roomA) "their game" ]
        store <- openRoom (legacyOn shelf) roomA
        left <- liftEffect $ Ref.read shelf
        schema <- attempt $ fromEffectFnAff $ schemaImpl databaseName
        pure $ all_success
          [ maybe (Failed "opened it") (\fault -> contains (Pattern "NotFoundError") fault <?> fault)
              $ _.detail <$> RoomStore.databaseFault store
          , assertEquals left [ entry (game roomA) "their game" ]
          , isLeft schema <?> "added stores to a database that isn't Domination's"
          ]
    }
  , { name: "a database that doesn't answer in time is given up on, and closed if it opens after all"
    , test: do
        browser <- liftEffect scriptedBrowser
        opened <- RoomDatabase.open $ Milliseconds 20.0
        liftEffect browser.succeed
        closed <- liftEffect browser.closed
        pure $ all_success
          [ assertEquals (either _.name (const "opened") opened) "TimeoutError"
          , closed <?> "left the late connection open"
          ]
    }
  , { name: "a database another tab holds at an older version is given up on, and closed if it opens after all"
    , test: do
        browser <- liftEffect scriptedBrowser
        opening <- asked
        liftEffect browser.block
        opened <- joinFiber opening
        liftEffect browser.succeed
        closed <- liftEffect browser.closed
        pure $ all_success
          [ assertEquals (either _.name (const "opened") opened) "BlockedError"
          , closed <?> "left the late connection open"
          ]
    }
  , { name: "∀ way a browser refuses to open the database: the refusal is reported by name, never thrown"
    , test: do
        failing <- liftEffect scriptedBrowser
        opening <- asked
        liftEffect $ failing.fail "UnknownError"
        failed <- joinFiber opening
        liftEffect $ throwingBrowser "SecurityError"
        thrown <- RoomDatabase.open $ Milliseconds 5000.0
        pure $ assertEquals (either _.name (const "opened") <$> [ failed, thrown ]) [ "UnknownError", "SecurityError" ]
    }
  , { name: "after a database opened in time, a browser that answers once more is ignored"
    , test: do
        browser <- liftEffect scriptedBrowser
        opening <- asked
        liftEffect browser.succeed
        opened <- joinFiber opening
        liftEffect browser.block
        closed <- liftEffect browser.closed
        pure $ all_success
          [ isRight opened <?> "didn't open"
          , not closed <?> "closed the connection it had opened"
          ]
    }
  ]

inspection_tests :: Array AffTest
inspection_tests =
  [ { name: "the list gives every record's key, room and size, whatever the room"
    , test: do
        mine <- visit roomA
        theirs <- visit GlobalRoom
        _ <- save mine (game roomA) "12345"
        _ <- save theirs (InRoom GlobalRoom Chat) ""
        _ <- stored
        listed <- connecting >>= either (pure <<< Left) RoomDatabase.list
        pure $ assertEquals (sortWith _.key <$> listed) $ Right
          [ { key: "chat", room: "*", size: 6 }
          , { key: "room/abc/game_state", room: "abc", size: 26 }
          ]
    }
  , { name: "reading by key gives the records that exist, and no others"
    , test: do
        store <- visit roomA
        _ <- save store (game roomA) "mine"
        _ <- stored
        found <- connecting >>= either (pure <<< Left) (flip RoomDatabase.readKeys [ "room/abc/game_state", "room/abc/chat" ])
        pure $ assertEquals (_.records <$> found)
          $ Right [ { key: "room/abc/game_state", room: "abc", value: json "mine" } ]
    }
  , { name: "entries of the wrong shape are passed over, not trusted"
    , test: do
        _ <- visit roomA
        fromEffectFnAff $ putAnythingImpl databaseName { key: "room/abc/game_state", room: 7, value: json "wrong room type" }
        fromEffectFnAff $ putAnythingImpl databaseName { key: "room/abc/chat", room: "abc", value: [ 1, 2 ] }
        store <- visit roomA
        loaded <- load store $ InRoom roomA Chat
        listed <- connecting >>= either (pure <<< Left) RoomDatabase.list
        pure $ all_success
          [ assertEquals loaded (Left $ Absent { key: "room/abc/chat" })
          , assertEquals listed (Right [])
          ]
    }
  ]

-- ── What Home reads ──

-- | The ways to the database of a page whose own connection is `shared`,
-- | which opens any other on `wire`.
doorsOf :: Line -> Either BrowserFailure Connection -> KeptRooms.Doors
doorsOf wire shared = { shared: pure shared, own: connectingOn wire }

-- | What Home reads in a browser whose localStorage holds no room state,
-- | from a page whose connection is `shared`.
keptThrough :: Line -> Either BrowserFailure Connection -> Aff (Either String (Array KeptRoom))
keptThrough wire shared = shelve [] >>= KeptRooms.keptRooms (doorsOf wire shared) <<< legacyOn

kept_room_tests :: Array AffTest
kept_room_tests =
  [ { name: "Home reads every game room's game and seat, with when each was saved, and nothing else"
    , test: do
        mine <- visit roomA
        theirs <- visit roomB
        everyones <- visit GlobalRoom
        _ <- save mine (game roomA) "turn 1"
        _ <- save mine (InRoom roomA Seat) "seat 2"
        _ <- save mine (InRoom roomA Chat) "hello"
        _ <- save theirs (InRoom roomB Chat) "a room with no game and no seat"
        _ <- save everyones (game GlobalRoom) "everyone's game"
        entries <- stored
        wire <- line
        kept <- connecting >>= keptThrough wire
        opened <- liftEffect $ Ref.read wire.opened
        let
          asStored key = { key, value: _, savedAt: _ }
            <$> (_.value <$> Array.find ((_ == key) <<< _.key) entries)
            <*> Just (Milliseconds <<< _.savedAt <$> Array.find ((_ == key) <<< _.key) entries)
        pure $ all_success
          [ assertEquals (map (sortWith _.room) kept) $ Right
              [ { room: "*", records: [] }
              , { room: "abc", records: Array.catMaybes [ asStored "room/abc/game_state", asStored "room/abc/seat" ] }
              , { room: "xyz", records: [] }
              ]
          , assertEquals (map (map $ length <<< _.records) kept) (Right [ 0, 2, 0 ])
          , assertEquals (length opened) 0
          ]
    }
  , { name: "what pages saved in their rooms is what Home lists: each game room with its seat and how its game stands"
    , test: do
        mine <- visit roomA
        theirs <- visit roomB
        _ <- liftEffect $ saveIn (game roomA) (savedGame { players: 2, turn: 1, choosing: [], result: Nothing }) mine
        _ <- liftEffect $ saveIn (InRoom roomA Seat) 1 mine
        _ <- liftEffect $ saveIn (InRoom roomB Seat) 0 theirs
        _ <- stored
        wire <- line
        found <- listed <$> (connecting >>= keptThrough wire)
        pure $ case found of
          Listed [ first, second ] -> assertEquals
            ( (\kept -> { code: show kept.code, seat: kept.seat, status: _.status <$> summary kept, timed: isJust kept.savedAt })
              <$> [ first, second ]
            )
            [ { code: "(RoomCode \"abc\")", seat: Just 1, status: Just "Your turn", timed: true }
            , { code: "(RoomCode \"xyz\")", seat: Just 0, status: Nothing, timed: true }
            ]
          Listed others -> Failed $ "listed " <> show (length others) <> " rooms"
          Unavailable reason -> Failed reason
          Looking -> Failed "still looking"
    }
  , { name: "after the browser closed the page's connection, Home reads on one of its own, and closes it"
    , test: do
        store <- visit roomA
        _ <- save store (InRoom roomA Seat) "seat 1"
        _ <- stored
        wire <- line
        shared <- connecting
        liftEffect $ traverse_ closeUnannounced shared
        kept <- keptThrough wire shared
        opened <- liftEffect $ Ref.read wire.opened
        usable <- traverse (map isRight <<< RoomDatabase.list) opened
        pure $ all_success
          [ assertEquals (map (map _.room) kept) (Right [ "abc" ])
          , assertEquals usable [ false ]
          ]
    }
  , { name: "when no connection can be had, Home says why its rooms can't be read"
    , test: do
        _ <- visit roomA
        wire <- line
        shared <- connecting
        liftEffect $ traverse_ closeUnannounced shared
        liftEffect $ Ref.write false wire.reachable
        kept <- keptThrough wire shared
        pure $ assertEquals kept (Left "UnknownError: unreachable")
    }
  , { name: "in a browser whose rooms never moved to the database, a page without it reads them from localStorage"
    , test: do
        wire <- line
        shelf <- shelve
          [ entry (game roomA) "their game", entry (InRoom roomA Chat) "hi", entry (InRoom roomB Seat) "seat 1"
          , entry (game GlobalRoom) "global game", { name: "username", value: json "me" }
          ]
        kept <- KeptRooms.keptRooms { shared: unreachable, own: connectingOn wire } $ legacyOn shelf
        opened <- liftEffect $ Ref.read wire.opened
        pure $ all_success
          [ assertEquals (map (sortWith _.room) kept) $ Right
              [ { room: "*", records: [] }
              , { room: "abc", records: [ { key: "room/abc/game_state", value: json "their game", savedAt: Nothing } ] }
              , { room: "xyz", records: [ { key: "room/xyz/seat", value: json "seat 1", savedAt: Nothing } ] }
              ]
          , assertEquals (length opened) 0
          ]
    }
  , { name: "in a browser whose rooms did move, a page without the database says why its rooms can't be read"
    , test: do
        wire <- line
        moved <- liftEffect $ Ref.new true
        shelf <- shelve [ entry (game roomA) "written by a tab running an old version" ]
        kept <- KeptRooms.keptRooms { shared: unreachable, own: connectingOn wire } $ legacyRemembering moved shelf
        pure $ assertEquals kept (Left "TimeoutError: IndexedDB did not open")
    }
  , { name: "records of the wrong shape, or filed under another room than their key's, are passed over; one with no time has none"
    , test: do
        _ <- visit roomA
        fromEffectFnAff $ putAnythingImpl databaseName { key: "room/abc/game_state", room: "xyz", value: json "filed under another room" }
        fromEffectFnAff $ putAnythingImpl databaseName { key: "room/abc/seat", room: "abc", value: [ 1, 2 ] }
        fromEffectFnAff $ putAnythingImpl databaseName { key: "room/q/seat", room: 7, value: json "a room that is no text" }
        fromEffectFnAff $ putAnythingImpl databaseName { key: "room/k7/seat", room: "k7", value: json "seat 1" }
        wire <- line
        kept <- connecting >>= keptThrough wire
        pure $ assertEquals (map (sortWith _.room) kept) $ Right
          [ { room: "abc", records: [] }
          , { room: "k7", records: [ { key: "room/k7/seat", value: json "seat 1", savedAt: Nothing } ] }
          , { room: "xyz", records: [] }
          ]
    }
  ]
