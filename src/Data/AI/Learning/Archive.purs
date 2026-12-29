-- | How the Learning Bot's model, the Learning tab's settings and the
-- | lesson history are laid out in the game database's `learning` store
-- | (Domination.Data.LearningRecord): one record each for the model and
-- | the settings, and one per lesson.
module Domination.Data.AI.Learning.Archive
  ( Restored
  , lessonKey
  , lessonRecord
  , modelRecord
  , restore
  , settingsKey
  , settingsRecord
  , usableModel
  ) where

import Prelude

import Data.Array (filter, find, mapMaybe)
import Data.Either (Either, hush, isRight)
import Data.Maybe (Maybe, fromMaybe, isJust, isNothing)
import Data.String (Pattern(..), stripPrefix)
import Domination.Data.AI.Learning (Model)
import Domination.Data.AI.Learning.Journal (Entry, Journal, fromEntries, serialOf)
import Domination.Data.AI.Learning.Preferences (Preferences, defaults, lessonsKept)
import Domination.Data.LearningRecord (Stored, modelKey)
import Util (readJson, writeJson)

settingsKey :: String
settingsKey = "settings"

lessonPrefix :: String
lessonPrefix = "lesson/"

lessonKey :: Int -> String
lessonKey serial = lessonPrefix <> show serial

modelRecord :: Model -> Stored
modelRecord model = { key: modelKey, value: writeJson model }

settingsRecord :: Preferences -> Stored
settingsRecord preferences = { key: settingsKey, value: writeJson preferences }

lessonRecord :: Entry -> Stored
lessonRecord lesson = { key: lessonKey $ serialOf lesson, value: writeJson lesson }

-- | Whether a saved text is a model this version can play with.
usableModel :: String -> Boolean
usableModel text = isRight (readJson text :: Either String Model)

-- | `model` is Nothing when none is stored that this version can use.
-- | `outdated` names the lesson records to delete: those the settings no
-- | longer keep, and those this version can't read.
type Restored =
  { model :: Maybe Model
  , preferences :: Preferences
  , journal :: Journal
  , outdated :: Array String
  }

restore :: Array Stored -> Restored
restore stored =
  { model: valueAt modelKey >>= readJson >>> hush
  , preferences
  , journal
  , outdated: (lessonKey <$> dropped) <> (_.key <$> filter (isNothing <<< _.lesson) lessons)
  }
  where
    valueAt key = _.value <$> find ((_ == key) <<< _.key) stored
    preferences = fromMaybe defaults $ valueAt settingsKey >>= readJson >>> hush
    lessons = read <$> filter (isJust <<< stripPrefix (Pattern lessonPrefix) <<< _.key) stored
    read :: Stored -> { key :: String, lesson :: Maybe Entry }
    read { key, value } = { key, lesson: hush $ readJson value }
    { journal, dropped } = fromEntries (lessonsKept preferences) $ mapMaybe _.lesson lessons
