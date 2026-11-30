-- | Why a value could not be saved to or loaded from the browser's storage,
-- | kept precise enough to tell a missing value from a broken one and a full
-- | storage from any other refusal.
module Domination.Data.StorageError
  ( BrowserFailure
  , DatabaseFault
  , Fallback(..)
  , LoadError(..)
  , SaveError(..)
  , SaveFailure
  , describeBrowserFailure
  , isQuotaFailure
  , maxBrowserErrorLength
  , printLoadError
  , printSaveError
  , quotaErrorNames
  , saveError
  ) where

import Prelude

import Data.Array (elem)
import Data.Generic.Rep (class Generic)
import Data.Show.Generic (genericShow)
import Data.String as String

-- | An exception thrown by a browser storage API, by name and message.
type BrowserFailure = { name :: String, message :: String }

type SaveFailure = { key :: String, chars :: Int, detail :: String }

-- | Where a page keeps its room when it can't open the game database. A
-- | browser whose rooms never moved to the database keeps them in
-- | localStorage, as before there was one. Once they moved, the page keeps
-- | its room in memory only: the database holds the real room, and anything
-- | saved to localStorage meanwhile would replace it on the next load.
data Fallback = ToLocalStorage | ToMemory

derive instance eqFallback :: Eq Fallback
derive instance genericFallback :: Generic Fallback _
instance showFallback :: Show Fallback where
  show = genericShow

-- | Why a page isn't using the game database, and what it does instead.
type DatabaseFault = { detail :: String, fallback :: Fallback }

-- | `Superseded`: the save was skipped because the Storage panel deleted
-- | data this page holds; the page must reload rather than write it back.
data SaveError
  = QuotaExceeded SaveFailure
  | SaveRejected SaveFailure
  | Superseded { key :: String }

data LoadError
  = Absent { key :: String }
  | Unreadable { key :: String, detail :: String }
  | LoadUnavailable { key :: String, detail :: String }

derive instance eqSaveError :: Eq SaveError
derive instance genericSaveError :: Generic SaveError _
instance showSaveError :: Show SaveError where
  show = genericShow

derive instance eqLoadError :: Eq LoadError
derive instance genericLoadError :: Generic LoadError _
instance showLoadError :: Show LoadError where
  show = genericShow

-- | The names browsers give the exception for a full storage; Firefox used
-- | its own name before adopting the standard one.
quotaErrorNames :: Array String
quotaErrorNames = [ "QuotaExceededError", "NS_ERROR_DOM_QUOTA_REACHED" ]

isQuotaFailure :: BrowserFailure -> Boolean
isQuotaFailure { name } = name `elem` quotaErrorNames

saveError :: { key :: String, chars :: Int } -> BrowserFailure -> SaveError
saveError { key, chars } failure = constructor { key, chars, detail: describeBrowserFailure failure }
  where
    constructor
      | isQuotaFailure failure = QuotaExceeded
      | otherwise = SaveRejected

describeBrowserFailure :: BrowserFailure -> String
describeBrowserFailure { name, message } = String.take maxBrowserErrorLength $ name <> ": " <> message

maxBrowserErrorLength :: Int
maxBrowserErrorLength = 200

-- | Describes a failed save by its key and size, never its value: the value
-- | can be megabytes, and an error that carries it grows with every retry.
printSaveError :: SaveError -> String
printSaveError = case _ of
  QuotaExceeded failure -> printSaveFailure failure
  SaveRejected failure -> printSaveFailure failure
  Superseded { key } -> "Skipped saving to browser storage after its data was cleared."
    <> " key: '" <> key <> "'"

printSaveFailure :: SaveFailure -> String
printSaveFailure { key, chars, detail } = "Error saving to browser storage."
  <> " key: '" <> key <> "'"
  <> " (" <> show chars <> " chars)"
  <> " error: '" <> String.take maxBrowserErrorLength detail <> "'"

printLoadError :: LoadError -> String
printLoadError = case _ of
  Absent { key } -> "Error loading item from storage at key: '" <> key <> "'"
  Unreadable { key, detail } -> "Error reading item from storage at key: '" <> key <> "' error: '" <> detail <> "'"
  LoadUnavailable { key, detail } -> "Error accessing browser storage at key: '" <> key <> "' error: '" <> detail <> "'"
