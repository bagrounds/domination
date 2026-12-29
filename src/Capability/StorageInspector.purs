-- | The browser edge of the Storage panel: lists what this origin stores in
-- | every area a page can see, and removes entries by their locators.
-- | Domination.Data.StorageInventory makes sense of the results.
module Domination.Capability.StorageInspector
  ( discover
  , isOnline
  , localStorageEntries
  , origin
  , readValue
  , remove
  , serviceWorkerScope
  ) where

import Prelude

import Control.Monad.Except.Trans (ExceptT(..), runExceptT)
import Data.Array (head, mapMaybe, null, partition)
import Domination.Data.LearningRecord (storedSize)
import Data.Either (Either(..), either, hush)
import Data.Maybe (Maybe(..), isJust, maybe)
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Aff (Aff)
import Effect.Aff.Compat (EffectFnAff, fromEffectFnAff)
import Effect.Class (liftEffect)
import Domination.Capability.RoomDatabase (Connection, Durability(..))
import Domination.Capability.RoomDatabase as RoomDatabase
import Domination.Data.RoomRecord (Decision(..), eraseDecision)
import Domination.Data.StorageError (BrowserFailure, describeBrowserFailure)
import Domination.Data.StorageInventory (Area(..), Discovery, Entry, Estimate, Locator(..), Removal(..), WebStorage(..), allAreas)
import Util (mapLeft)

type Named = { name :: String, size :: Int }

type MaybeSized = { name :: String, size :: Maybe Int }

type Failable a result = (String -> Either String a) -> (a -> Either String a) -> result

type Listing a = Failable (Array a) (Effect (Either String (Array a)))

type AsyncListing a = Failable (Array a) (EffectFnAff (Either String (Array a)))

foreign import localEntries :: Listing Named
foreign import sessionEntries :: Listing Named
foreign import cookieEntries :: Listing Named
foreign import databaseEntriesImpl :: AsyncListing { name :: String, version :: Int }
foreign import cacheEntriesImpl :: (forall a. a -> Maybe a) -> (forall a. Maybe a) -> AsyncListing MaybeSized
foreign import registrationEntriesImpl :: AsyncListing { scope :: String, script :: String }
foreign import fileEntriesImpl :: (forall a. a -> Maybe a) -> (forall a. Maybe a) -> AsyncListing MaybeSized

foreign import estimateImpl
  :: (forall a. a -> Maybe a)
  -> (forall a. Maybe a)
  -> EffectFnAff (Maybe Estimate)

foreign import readWebStorageImpl
  :: String
  -> (forall a. a -> Maybe a)
  -> (forall a. Maybe a)
  -> String
  -> Effect (Maybe String)

type Remover = Removal -> (String -> Removal) -> (String -> Removal) -> EffectFnAff Removal

foreign import removeWebStorageImpl :: String -> String -> Remover
foreign import deleteDatabaseImpl :: String -> Remover
foreign import deleteCacheImpl :: String -> Remover
foreign import unregisterImpl :: String -> Remover
foreign import removeFileImpl :: String -> Remover

foreign import origin :: Effect String

foreign import isOnline :: Effect Boolean

-- | The scope Domination's service worker registers with on this page.
foreign import serviceWorkerScope :: Effect String

failable :: forall a result. Failable a result -> result
failable f = f Left Right

webStorageName :: WebStorage -> String
webStorageName = case _ of
  Local -> "local"
  Session -> "session"

sized :: (String -> Locator) -> Named -> Entry
sized locator { name, size } = { locator: locator name, size: Just size }

-- | localStorage alone, synchronously, for the bug report's summary line.
localStorageEntries :: Effect (Array Entry)
localStorageEntries = either (const []) (map $ sized $ WebStorageKey Local) <$> failable localEntries

-- | Runs one operation on this page's connection to the game database,
-- | with any failure as the text the panel shows.
inDatabase :: forall a. (Connection -> Aff (Either BrowserFailure a)) -> Aff (Either String a)
inDatabase operation = mapLeft describeBrowserFailure
  <$> runExceptT (ExceptT RoomDatabase.connect >>= ExceptT <<< operation)

discoverArea :: Area -> Aff (Either String (Array Entry))
discoverArea = case _ of
  GameDatabase -> runExceptT $ append
    <$> (map (\{ key, size } -> { locator: DatabaseRecord key, size: Just size }) <$> ExceptT (inDatabase RoomDatabase.list))
    <*> (learningEntry <$> ExceptT (inDatabase RoomDatabase.readLearning))
  LocalStorage -> liftEffect $ map (map $ sized $ WebStorageKey Local) <$> failable localEntries
  SessionStorage -> liftEffect $ map (map $ sized $ WebStorageKey Session) <$> failable sessionEntries
  Cookies -> liftEffect $ map (map $ sized Cookie) <$> failable cookieEntries
  IndexedDb -> map (map \database -> { locator: Database database, size: Nothing })
    <$> fromEffectFnAff (failable databaseEntriesImpl)
  CacheStorage -> map (map \{ name, size } -> { locator: Cache name, size })
    <$> fromEffectFnAff (failable $ cacheEntriesImpl Just Nothing)
  ServiceWorkers -> map (map \registration -> { locator: Registration registration, size: Nothing })
    <$> fromEffectFnAff (failable registrationEntriesImpl)
  OriginFiles -> map (map \{ name, size } -> { locator: OriginFile name, size })
    <$> fromEffectFnAff (failable $ fileEntriesImpl Just Nothing)

-- | Everything the Learning Bot keeps, as one entry; none when it keeps
-- | nothing.
learningEntry :: forall r. Array { key :: String, value :: String | r } -> Array Entry
learningEntry kept
  | null kept = []
  | otherwise = [ { locator: LearningData, size: Just $ storedSize $ (\{ key, value } -> { key, value }) <$> kept } ]

discover :: Aff Discovery
discover = { origin: _, areas: _, estimate: _ }
  <$> liftEffect origin
  <*> traverse (\area -> { area, found: _ } <$> discoverArea area) allAreas
  <*> fromEffectFnAff (estimateImpl Just Nothing)

-- | A Web Storage value or a database record's, for showing or copying;
-- | other areas have none.
readValue :: Locator -> Aff (Maybe String)
readValue = case _ of
  WebStorageKey which name -> liftEffect $ readWebStorageImpl (webStorageName which) Just Nothing name
  DatabaseRecord key -> (hush >=> map _.value <<< head <<< _.records)
    <$> inDatabase (flip RoomDatabase.readKeys [ key ])
  _ -> pure Nothing

remover :: Locator -> Maybe Remover
remover = case _ of
  WebStorageKey which name -> Just $ removeWebStorageImpl (webStorageName which) name
  Database { name } -> Just $ deleteDatabaseImpl name
  Cache name -> Just $ deleteCacheImpl name
  Registration { scope } -> Just $ unregisterImpl scope
  OriginFile name -> Just $ removeFileImpl name
  DatabaseRecord _ -> Nothing
  LearningData -> Nothing
  Cookie _ -> Nothing

removeOne :: Locator -> Aff Removal
removeOne = case _ of
  LearningData -> either Failed (const Removed) <$> inDatabase RoomDatabase.clearLearning
  locator -> maybe
    (pure $ Failed "a script can't reliably remove cookies")
    (\removeIt -> fromEffectFnAff $ removeIt Removed Waiting Failed)
    (remover locator)

recordKey :: Locator -> Maybe String
recordKey = case _ of
  DatabaseRecord key -> Just key
  _ -> Nothing

-- | Deletes database records all together or not at all, and moves their
-- | rooms to a new generation in the same transaction, so no page that
-- | holds them can write them back.
eraseRecords :: Array String -> Aff Removal
eraseRecords keys = either Failed (const Removed)
  <$> inDatabase \connection -> RoomDatabase.revise connection Relaxed (pure keys) (pure <<< Commit <<< eraseDecision)

-- | Removes the database records in one transaction and every other entry
-- | in turn, reporting how each went.
remove :: Array Locator -> Aff (Array (Tuple Locator Removal))
remove locators = append
  <$> removeRecords (partition (isJust <<< recordKey) locators).yes
  <*> traverse (\locator -> Tuple locator <$> removeOne locator) (partition (isJust <<< recordKey) locators).no
  where
    removeRecords records
      | null records = pure []
      | otherwise = (\removal -> flip Tuple removal <$> records) <$> eraseRecords (mapMaybe recordKey records)
