-- | Plain-English labels for the Learning Bot's feature names. A name is
-- | built from parts (Domination.Data.AI.Learning.Features), and so is its
-- | label, so a new combination of known parts needs no new label.
module Domination.Data.AI.Learning.Glossary
  ( label
  , labelled
  ) where

import Prelude

import Data.Array as Array
import Data.List (List(..), (:))
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (Pattern(..), split, stripPrefix)
import Data.String as String

-- | The label for a feature name, or the name itself when a part of it is
-- | unknown.
label :: String -> String
label name = fromMaybe name $ labelled name

-- | Nothing when a part of the name is unknown.
labelled :: String -> Maybe String
labelled name = case split (Pattern "*") name of
  [ base ] -> phrase base
  [ base, modifier ] -> (\what when -> what <> ", " <> when) <$> phrase base <*> moment modifier
  _ -> Nothing

phrase :: String -> Maybe String
phrase = split (Pattern ".") >>> Array.toUnfoldable >>> case _ of
  "buy" : "always" : Nil -> Just "Buying a card"
  "buy" : "unspent" : Nil -> Just "Buying with coins left over"
  "play" : "always" : Nil -> Just "Playing an Action card"
  "play" : "chains" : Nil -> Just "Playing a card that gives actions, with more Actions in hand"
  "play" : "strands" : Nil -> Just "Playing a card that strands the Actions left in hand"
  "endActions" : "always" : Nil -> Just "Ending the action phase"
  "endActions" : "playable" : Nil -> Just "Ending the action phase with Actions still in hand"
  "endBuy" : "always" : Nil -> Just "Ending the buy phase"
  "endBuy" : "cash" : Nil -> Just "Ending the buy phase with coins to spend"
  "endBuy" : "late" : Nil -> Just "Ending the buy phase, late in the game"
  "option" : "accept" : Nil -> Just "Accepting an offer"
  "option" : "decline" : Nil -> Just "Declining an offer"
  "react" : "done" : Nil -> Just "Declining to react"
  "react" : "blocks" : Nil -> Just "Reacting to block an attack"
  "react" : "responds" : Nil -> Just "Reacting with a card"
  "react" : effect : Nil -> append "Reacting to " <$> doing effect
  "choose" : effect : Nil -> append "Choosing to " <$> doing effect
  "gain" : quality -> append "Gaining a card " <$> described quality
  "play" : quality -> append "Playing a card " <$> described quality
  "move" : movement : "count" : Nil -> (_ <> " cards") <$> moving movement
  "move" : movement : quality -> (\gerund what -> gerund <> " a card " <> what) <$> moving movement <*> described quality
  _ -> Nothing

-- | A card by what it costs, what it is and what it does.
described :: List String -> Maybe String
described = case _ of
  "cost" : Nil -> Just "that costs more"
  "treasure" : Nil -> Just "worth more coins"
  "points" : Nil -> Just "worth more points"
  "cards" : Nil -> Just "that draws cards"
  "actions" : Nil -> Just "that gives actions"
  "buys" : Nil -> Just "that gives buys"
  "self" : effect : Nil -> append "that lets you " <$> doing effect
  "others" : effect : Nil -> append "that makes the others " <$> doing effect
  "reaction" : "blocks" : Nil -> Just "that blocks attacks"
  "reaction" : "responds" : Nil -> Just "that can react"
  "reaction" : effect : Nil -> append "whose reaction lets you " <$> doing effect
  kind : Nil -> stripPrefix (Pattern "is") kind >>= cardType
  _ -> Nothing

cardType :: String -> Maybe String
cardType kind
  | String.null kind = Nothing
  | String.take 1 kind == "A" = Just $ "that is an " <> kind
  | otherwise = Just $ "that is a " <> kind

doing :: String -> Maybe String
doing = case _ of
  "actions" -> Just "get actions"
  "buys" -> Just "get buys"
  "cash" -> Just "get coins"
  "discards" -> Just "discard"
  "draws" -> Just "draw"
  "gains" -> Just "gain cards"
  "junk" -> Just "gain junk"
  "options" -> Just "make a choice"
  "returns" -> Just "put cards on the deck"
  "takes" -> Just "take cards into hand"
  "trashes" -> Just "trash"
  "moves" -> Just "move cards"
  "blocks" -> Just "block an attack"
  "responds" -> Just "react"
  _ -> Nothing

moving :: String -> Maybe String
moving = case _ of
  "discards" -> Just "Discarding"
  "trashes" -> Just "Trashing"
  "returns" -> Just "Putting back on the deck"
  "takes" -> Just "Taking into hand"
  "moves" -> Just "Moving"
  _ -> Nothing

moment :: String -> Maybe String
moment = case _ of
  "late" -> Just "late in the game"
  "actionShare" -> Just "in a deck full of Actions"
  _ -> Nothing
