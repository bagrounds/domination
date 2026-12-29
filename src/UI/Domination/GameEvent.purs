--| ## AI Generated Module Summary (llama3.2:3b)
--|
--| ### Description
--| Defines a data type for game events in a turn-based strategy game.
--|
--| ### Key Concepts
--| * Game Events
--| * Data Types (GameEvent)
--| * Context (Domination.UI.Domination)
module Domination.UI.Domination.GameEvent where

import Data.Maybe (Maybe)
import Domination.Data.AI.Learning (Lesson)
import Domination.Data.AI.Learning.Checkpoint (Checkpoint)
import Domination.Data.AI.Learning.Episode (Gap)
import Domination.Data.Game (Game)
import Domination.Data.Play (Play)
import Domination.Data.Problem (Problem)
import Domination.UI.Domination.ActiveState (ActiveState)

data GameEvent
  = NewState
    ActiveState
    (Maybe { play :: Play, playerIndex :: Int, state :: Game })
  | SaveGame ActiveState
  | Undo ActiveState
  | ProblemOccurred Problem
  | GameLearned Lesson
  | GameNotLearned Gap
  | SaveCheckpoint Checkpoint
  | LessonRequested
