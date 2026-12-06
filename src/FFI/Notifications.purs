module FFI.Notifications
  ( prepare
  , enable
  , disable
  ) where

import Prelude

import Data.Either (Either(..))
import Effect.Aff (Aff)
import Effect.Aff.Compat (EffectFnAff, fromEffectFnAff)

foreign import prepareFFI
  :: (forall l r. l -> Either l r)
  -> (forall l r. r -> Either l r)
  -> String
  -> EffectFnAff (Either String String)

foreign import enableFFI
  :: (forall l r. l -> Either l r)
  -> (forall l r. r -> Either l r)
  -> String
  -> String
  -> EffectFnAff (Either String String)

foreign import disableFFI
  :: (forall l r. l -> Either l r)
  -> (forall l r. r -> Either l r)
  -> String
  -> String
  -> EffectFnAff (Either String String)

prepare :: String -> Aff (Either String String)
prepare = fromEffectFnAff <<< prepareFFI Left Right

enable :: String -> String -> Aff (Either String String)
enable mailboxUrl room = fromEffectFnAff $ enableFFI Left Right mailboxUrl room

disable :: String -> String -> Aff (Either String String)
disable mailboxUrl room = fromEffectFnAff $ disableFFI Left Right mailboxUrl room
