module Test.LearningStore (learning_store_tests) where

import Prelude

import Data.Array (sort)
import Data.Either (Either(..), either, isLeft, isRight)
import Data.Maybe (Maybe(..), isJust)
import Data.Traversable (traverse)
import Domination.Capability.LearningStore (LearningStore, LegacyModel)
import Domination.Capability.LearningStore as LearningStore
import Domination.Capability.RoomDatabase (Connection)
import Domination.Capability.RoomDatabase as RoomDatabase
import Domination.Data.AI.Learning (Model, Outcome(..), blankModel, initialModel, learn)
import Domination.Data.AI.Learning.Tuning (defaultTuning)
import Domination.Data.AI.Learning.Archive (lessonKey, modelRecord, restore, settingsRecord, usableModel)
import Domination.Data.AI.Learning.Preferences (defaults)
import Domination.Data.LearningRecord (Stored, modelKey, noChanges)
import Domination.Data.RoomRecord (RoomRecord, databaseName)
import Domination.Data.StorageError (BrowserFailure)
import Effect (Effect)
import Effect.Aff (Aff, Milliseconds(..))
import Effect.Aff.Compat (EffectFnAff, fromEffectFnAff)
import Effect.Class (liftEffect)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Test.QuickCheck (assertEquals, (<?>))
import Test.Room (all_success)
import Test.RoomStore (AffTest)
import Util (writeJson)

foreign import withoutIndexedDb :: Effect Unit
foreign import versionOneDatabaseImpl :: String -> Array RoomRecord -> EffectFnAff Unit
foreign import versionImpl :: String -> EffectFnAff Int
foreign import refuseWritesAsFull :: Effect (Effect Unit)
foreign import closeUnannounced :: Connection -> Effect Unit

-- | localStorage's stand-in: the model an older version saved, when it
-- | saved one, and whether this browser's database ever opened.
type Shelf = { model :: Ref (Maybe String), databaseWorked :: Ref Boolean }

shelve :: Maybe String -> Aff Shelf
shelve saved = liftEffect $ { model: _, databaseWorked: _ } <$> Ref.new saved <*> Ref.new false

legacyOn :: Shelf -> LegacyModel
legacyOn shelf =
  { read: Ref.read shelf.model <#> \saved -> saved >>= \text -> if usableModel text then Just text else Nothing
  , remove: \text -> do
      unchanged <- eq (Just text) <$> Ref.read shelf.model
      when unchanged $ Ref.write Nothing shelf.model
      pure unchanged
  , save: \text -> Right unit <$ Ref.write (Just text) shelf.model
  , databaseWorked: Ref.read shelf.databaseWorked
  }

-- | An old tab that saves `later` just as the model is about to leave
-- | localStorage.
legacyRewrittenWith :: String -> Shelf -> LegacyModel
legacyRewrittenWith later shelf = (legacyOn shelf)
  { remove = \text -> Ref.write (Just later) shelf.model *> (legacyOn shelf).remove text }

connecting :: Aff (Either BrowserFailure Connection)
connecting = RoomDatabase.open $ Milliseconds 5000.0

visit :: Shelf -> Aff LearningStore
visit = LearningStore.open connecting <<< legacyOn

-- | What the database's learning store holds, read on a connection of its own.
held :: Aff (Array Stored)
held = connecting >>= either (const $ pure []) \connection ->
  either (const []) identity <$> RoomDatabase.readLearning connection <* liftEffect (RoomDatabase.discard connection)

trained :: Model
trained = learn defaultTuning lesson $ learn defaultTuning lesson initialModel
  where
    lesson = { verdict: { outcome: Won, score: 40 }, experience: mempty }

learning_store_tests :: Array AffTest
learning_store_tests =
  [ { name: "a model in localStorage reads back equal from the database, and leaves localStorage"
    , test: do
        shelf <- shelve $ Just $ writeJson trained
        store <- visit shelf
        left <- liftEffect $ Ref.read shelf.model
        stored <- held
        pure $ all_success
          [ assertEquals (restore $ LearningStore.found store).model (Just trained)
          , assertEquals (restore stored).model (Just trained)
          , assertEquals left Nothing
          , assertEquals (LearningStore.fault store) Nothing
          ]
    }
  , { name: "a model in localStorage replaces the one the database holds"
    , test: do
        _ <- shelve Nothing >>= visit >>= flip LearningStore.write noChanges { puts = [ modelRecord blankModel ] }
        shelf <- shelve $ Just $ writeJson trained
        store <- visit shelf
        pure $ assertEquals (restore $ LearningStore.found store).model (Just trained)
    }
  , { name: "a failed write leaves the model in localStorage, where the page goes on keeping it"
    , test: do
        shelf <- shelve $ Just $ writeJson trained
        allowWrites <- liftEffect refuseWritesAsFull
        store <- visit shelf
        liftEffect allowWrites
        left <- liftEffect $ Ref.read shelf.model
        stored <- held
        saved <- LearningStore.write store noChanges { puts = [ modelRecord blankModel, settingsRecord defaults ] }
        after <- liftEffect $ Ref.read shelf.model
        pure $ all_success
          [ assertEquals left (Just $ writeJson trained)
          , assertEquals stored []
          , isJust (LearningStore.fault store) <?> "the page doesn't say history isn't kept"
          , assertEquals (restore $ LearningStore.found store).model (Just trained)
          , isRight saved <?> "the model wasn't saved to localStorage"
          , assertEquals after (Just $ writeJson blankModel)
          ]
    }
  , { name: "a model saved again while it was being moved stays in localStorage, to be moved next time"
    , test: do
        shelf <- shelve $ Just $ writeJson trained
        _ <- LearningStore.open connecting $ legacyRewrittenWith (writeJson blankModel) shelf
        left <- liftEffect $ Ref.read shelf.model
        store <- visit shelf
        after <- liftEffect $ Ref.read shelf.model
        pure $ all_success
          [ assertEquals left (Just $ writeJson blankModel)
          , assertEquals (restore $ LearningStore.found store).model (Just blankModel)
          , assertEquals after Nothing
          ]
    }
  , { name: "a model this version can't read is left in localStorage and not moved"
    , test: do
        shelf <- shelve $ Just "{\"schema\":1}"
        store <- visit shelf
        left <- liftEffect $ Ref.read shelf.model
        pure $ all_success
          [ assertEquals left (Just "{\"schema\":1}")
          , assertEquals (LearningStore.found store) []
          ]
    }
  , { name: "the model, the settings and lessons are written together and read back by the next page"
    , test: do
        first <- shelve Nothing >>= visit
        written <- LearningStore.write first
          { puts: [ modelRecord trained, settingsRecord defaults, { key: lessonKey 1, value: "one" }, { key: lessonKey 2, value: "two" } ], deletes: [] }
        dropped <- LearningStore.write first { puts: [ { key: lessonKey 3, value: "three" } ], deletes: [ lessonKey 1 ] }
        second <- shelve Nothing >>= visit
        pure $ all_success
          [ isRight written && isRight dropped <?> "a write was refused"
          , assertEquals (sort $ _.key <$> LearningStore.found second) (sort [ modelKey, "settings", lessonKey 2, lessonKey 3 ])
          , assertEquals (restore $ LearningStore.found second).model (Just trained)
          ]
    }
  , { name: "a write the database refuses for lack of space is reported, and one on a closed connection is retried on a new one"
    , test: do
        connections <- liftEffect $ Ref.new []
        let remembered = connecting >>= traverse \connection -> connection <$ liftEffect (Ref.modify_ (_ <> [ connection ]) connections)
        store <- shelve Nothing >>= \shelf -> LearningStore.open remembered $ legacyOn shelf
        allowWrites <- liftEffect refuseWritesAsFull
        refused <- LearningStore.write store noChanges { puts = [ modelRecord trained ] }
        liftEffect allowWrites
        liftEffect $ Ref.read connections >>= traverse closeUnannounced >>> void
        retried <- LearningStore.write store noChanges { puts = [ modelRecord trained ] }
        stored <- held
        pure $ all_success
          [ isLeft refused <?> "a full database accepted the write"
          , isRight retried <?> "the write wasn't retried on a new connection"
          , assertEquals (restore stored).model (Just trained)
          ]
    }
  , { name: "without a database the model is kept in localStorage as before, and no history is kept"
    , test: do
        liftEffect withoutIndexedDb
        shelf <- shelve Nothing
        store <- visit shelf
        _ <- LearningStore.write store { puts: [ modelRecord trained, { key: lessonKey 1, value: "one" } ], deletes: [] }
        saved <- liftEffect $ Ref.read shelf.model
        pure $ all_success
          [ isJust (LearningStore.fault store) <?> "the page doesn't say history isn't kept"
          , assertEquals saved (Just $ writeJson trained)
          ]
    }
  , { name: "without a database that worked before, the model it holds isn't replaced by one in localStorage"
    , test: do
        liftEffect withoutIndexedDb
        shelf <- shelve Nothing
        liftEffect $ Ref.write true shelf.databaseWorked
        store <- visit shelf
        saved <- LearningStore.write store noChanges { puts = [ modelRecord blankModel ] }
        left <- liftEffect $ Ref.read shelf.model
        pure $ all_success
          [ isJust (LearningStore.fault store) <?> "the page doesn't say history isn't kept"
          , isRight saved <?> "the write was reported as failed"
          , assertEquals left Nothing
          ]
    }
  , { name: "opening a version 1 database upgrades it and keeps every room record"
    , test: do
        fromEffectFnAff $ versionOneDatabaseImpl databaseName rooms
        store <- shelve Nothing >>= visit
        version <- fromEffectFnAff $ versionImpl databaseName
        kept <- connecting >>= either (const $ pure []) \connection ->
          either (const []) _.records <$> RoomDatabase.readKeys connection (_.key <$> rooms)
        written <- LearningStore.write store noChanges { puts = [ modelRecord trained ] }
        pure $ all_success
          [ assertEquals version 2
          , assertEquals (sort kept) (sort rooms)
          , assertEquals (LearningStore.fault store) Nothing
          , isRight written <?> "the upgraded database refused the model"
          ]
    }
  , { name: "clearing the learning store leaves nothing of it, and the rooms as they were"
    , test: do
        fromEffectFnAff $ versionOneDatabaseImpl databaseName rooms
        store <- shelve Nothing >>= visit
        _ <- LearningStore.write store noChanges { puts = [ modelRecord trained, settingsRecord defaults ] }
        cleared <- connecting >>= either (pure <<< Left) RoomDatabase.clearLearning
        stored <- held
        kept <- connecting >>= either (const $ pure []) \connection ->
          either (const []) _.records <$> RoomDatabase.readKeys connection (_.key <$> rooms)
        pure $ all_success
          [ isRight cleared <?> "the store wasn't cleared"
          , assertEquals stored []
          , assertEquals (sort kept) (sort rooms)
          ]
    }
  ]
  where
    rooms =
      [ { key: "game_state", room: "*", value: "{\"i\":3}" }
      , { key: "room/abc/game_state", room: "abc", value: "{\"i\":7}" }
      , { key: "room/abc/chat", room: "abc", value: "[]" }
      ]
