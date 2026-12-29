-- | What the application's capabilities need from the page they run in.
module Domination.Env where

import Domination.Capability.LearningStore (LearningStore)
import Domination.Capability.RoomStore (RoomStore)

type Env =
  { wsUrl :: String
  , roomStore :: RoomStore
  , learningStore :: LearningStore
  }

env :: RoomStore -> LearningStore -> Env
env roomStore learningStore =
  { wsUrl: "ws://localhost:8080"
  , roomStore
  , learningStore
  }
