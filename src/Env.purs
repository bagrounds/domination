-- | What the application's capabilities need from the page they run in.
module Domination.Env where

import Domination.Capability.RoomStore (RoomStore)

type Env =
  { wsUrl :: String
  , roomStore :: RoomStore
  }

env :: RoomStore -> Env
env roomStore =
  { wsUrl: "ws://localhost:8080"
  , roomStore
  }
