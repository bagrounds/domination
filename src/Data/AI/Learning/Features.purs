-- | What the Learning Bot sees in a play: named numbers describing the play
-- | and the moment it is made in. No feature names a card. Cards are
-- | described by what they cost, what they are and what they do, so a card
-- | the bot never met shares the weights of the cards that work like it.
-- |
-- | A feature only helps if it differs between the plays on offer, so the
-- | state of the game appears only where it is combined with the play.
module Domination.Data.AI.Learning.Features
  ( features
  ) where

import Prelude
import Prim hiding (Constraint)

import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Bifunctor (lmap)
import Data.Foldable (find, foldMap, length)
import Data.Int (toNumber)
import Data.Lens.Fold ((^?))
import Data.Lens.Getter (view)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Tuple (Tuple, fst)
import Data.Tuple.Nested ((/\))
import Domination.Data.AI.Learning.Vector (Vector, clampedTo, fromEntries)
import Domination.Data.Actions as Actions
import Domination.Data.Bonus (Bonus, cashValue)
import Domination.Data.Buys as Buys
import Domination.Data.Card (Card, Command(..), Special)
import Domination.Data.Card as Card
import Domination.Data.Choice (Choice(..))
import Domination.Data.Constraint (Constraint(..))
import Domination.Data.Game (Game)
import Domination.Data.Game as Game
import Domination.Data.Phase (Phase(..))
import Domination.Data.Pile (Pile)
import Domination.Data.Pile as Pile
import Domination.Data.Play (Play(..))
import Domination.Data.Play as Play
import Domination.Data.Player (Player)
import Domination.Data.Player as Player
import Domination.Data.Points as Points
import Domination.Data.Reaction (Reaction(..))
import Domination.Data.StackEvaluation (StackExpression(..))
import Domination.Data.Supply (emptyStackCount, highestVictoryCardStack)
import Domination.Data.Target (Target(..))
import Domination.Data.Var (Var(..))

type Entry = Tuple String Number

type Situation = { game :: Game, player :: Player, seat :: Int }

features :: Game -> Play -> Vector
features game play = clampedTo featureLimit $ fromEntries $ fromMaybe [] do
  seat <- play ^? Play._playerIndex
  player <- NEA.index game.players seat
  pure $ playEntries { game, player, seat } play

-- | Most features lie between 0 and 1. Those that add up over many cards
-- | stop here, so that no one play outweighs a whole game's decisions.
featureLimit :: Number
featureLimit = 3.0

playEntries :: Situation -> Play -> Array Entry
playEntries situation@{ game, player } = case _ of
  NewGame _ -> []
  EndPhase _ -> endPhaseEntries situation
  PlayCard { cardIndex } ->
    foldMap (playedEntries situation) $ Array.index player.hand cardIndex
  Purchase { stackIndex } ->
    foldMap (boughtEntries situation <<< _.card) $ Array.index game.supply stackIndex
  ResolveChoice { choice } -> resolutionEntries situation choice
  React { reaction } -> foldMap (named "react" <<< reactionEntries game) reaction
  DoneReacting _ -> [ "react.done" /\ one ]

endPhaseEntries :: Situation -> Array Entry
endPhaseEntries { game, player } = case game.phase of
  ActionPhase -> named "endActions"
    [ "always" /\ one
    , "playable" /\ (toNumber (actionCardsIn player.hand) / 3.0)
    ]
  BuyPhase -> named "endBuy"
    [ "always" /\ one
    , "cash" /\ (toNumber (Player.cash player) / 8.0)
    , "late" /\ lateness game
    ]
  CleanupPhase -> []

playedEntries :: Situation -> Card -> Array Entry
playedEntries { game, player } card = named "play" $
  [ "always" /\ one
  , "chains" /\ (flag (grantedActions > zero) * waiting)
  , "strands" /\ (flag (grantedActions == zero && remainingActions <= one) * waiting)
  ] <> cardEntries game card
  where
    grantedActions = view Actions._int card.actions
    remainingActions = view Actions._int player.actions
    waiting = toNumber (actionCardsIn player.hand - one) / 3.0

boughtEntries :: Situation -> Card -> Array Entry
boughtEntries situation@{ player } card =
  named "buy"
    [ "always" /\ one
    , "unspent" /\ (toNumber (Player.cash player - card.cost) / 8.0)
    ]
    <> gainedEntries situation card

gainedEntries :: Situation -> Card -> Array Entry
gainedEntries { game, player } card = named "gain" $
  [ "points*late" /\ (pointsOf card * late)
  , "treasure*late" /\ (treasureOf card * late)
  , "isAction*late" /\ (flag (Card.isAction card) * late)
  , "isAction*actionShare" /\ (flag (Card.isAction card) * actionShare player)
  ] <> cardEntries game card
  where
    late = lateness game

resolutionEntries :: Situation -> Choice -> Array Entry
resolutionEntries situation@{ game, seat } = case _ of
  Or { resolution: Just chosen } -> named "choose" $ effectEntries game chosen
  PickN { resolution: Just chosen } -> named "choose" $ foldMap (effectEntries game) chosen
  Option { choice, resolution: Just accepted } ->
    acceptanceEntries accepted $ effectEntries game choice
  MoveFromTo { source, destination, resolution: Just selection } ->
    movedEntries game (movement destination) $ selected source selection
  GainCard { resolution: Just name } ->
    foldMap (gainedEntries situation) $ supplyCard game name
  StackChoice { expression } -> foldMap bound $ Array.uncons expression
  _ -> []
  where
    selected source = Array.mapMaybe (Array.index $ Game.pileCards source seat game)
    bound { head, tail } = case head of
      StackChooseCards { cards: Bound selection, from: Bound source } ->
        movedEntries game (stackMovement tail) $ selected source selection
      StackChooseCardFromSupply { cardName: Bound name } ->
        foldMap (gainedEntries situation) $ supplyCard game name
      StackOption (Bound accepted) ->
        acceptanceEntries accepted $ foldMap stackEntries tail
      _ -> []

acceptanceEntries :: Boolean -> Array Entry -> Array Entry
acceptanceEntries accepted consequences =
  if accepted
  then [ "option.accept" /\ one ] <> named "choose" consequences
  else [ "option.decline" /\ one ]

-- | The cards moved, added up: four average cards weigh as one card does
-- | when it is bought or played.
movedEntries :: Game -> String -> Array Card -> Array Entry
movedEntries game movementName =
  named ("move." <> movementName) <<< scaled 0.25 <<< foldMap moved
  where
    moved card =
      [ "count" /\ one
      , "points*late" /\ (pointsOf card * lateness game)
      ] <> cardEntries game card

-- | A card by what it costs, what it is and what it does.
cardEntries :: Game -> Card -> Array Entry
cardEntries game card =
  [ "cost" /\ (toNumber card.cost / 8.0)
  , "treasure" /\ treasureOf card
  , "points" /\ pointsOf card
  , "cards" /\ (toNumber card.cards / 3.0)
  , "actions" /\ (toNumber (view Actions._int card.actions) / 2.0)
  , "buys" /\ toNumber (view Buys._int card.buys)
  ]
    <> map (\cardType -> ("is" <> show cardType) /\ one) card.types
    <> foldMap (specialEntries game) card.special
    <> foldMap (named "reaction" <<< reactionEntries game <<< fst) card.reaction

specialEntries :: Game -> Special -> Array Entry
specialEntries game { target, command: Choose choice } =
  targets target >>= \whom -> named whom $ effectEntries game choice

targets :: Target -> Array String
targets = case _ of
  Self -> [ "self" ]
  EveryoneElse -> [ "others" ]
  Everyone -> [ "self", "others" ]

reactionEntries :: Game -> Reaction -> Array Entry
reactionEntries game = case _ of
  BlockAttack -> [ "blocks" /\ one ]
  ReactWithChoice choice -> [ "responds" /\ one ] <> effectEntries game choice

-- | What resolving a choice does, as far as can be told without resolving
-- | it: branches that may not happen count for their share.
effectEntries :: Game -> Choice -> Array Entry
effectEntries game = case _ of
  If { choice, otherwise } ->
    scaled 0.5 $ effects choice <> foldMap effects otherwise
  And { choices } -> foldMap effects choices
  Or { choices } ->
    optional <> scaled (one / share choices) (foldMap effects choices)
  PickN { choices, n } ->
    optional <> scaled (toNumber n / share choices) (foldMap effects choices)
  Option { choice } -> optional <> scaled 0.5 (effects choice)
  MoveFromTo { n, destination } ->
    [ movement destination /\ (constraintSize n / 4.0) ]
  GainCard _ -> [ "gains" /\ one ]
  GainCards { cardName, n } ->
    [ gainKind (supplyCard game cardName) /\ toNumber n ]
  GainActions { n } -> [ "actions" /\ (toNumber (view Actions._int n) / 2.0) ]
  GainBuys { n } -> [ "buys" /\ toNumber (view Buys._int n) ]
  Discard _ -> [ "discards" /\ one ]
  Draw { n } -> [ "draws" /\ (toNumber n / 3.0) ]
  GainBonus { bonus } -> cashEntries bonus
  StackChoice { expression } -> foldMap stackEntries expression
  where
    effects choice = effectEntries game choice
    optional = [ "options" /\ one ]
    share choices = toNumber $ max one $ length choices

stackEntries :: StackExpression -> Array Entry
stackEntries = case _ of
  StackChooseCards _ -> [ "options" /\ one ]
  StackChooseCardFromSupply _ -> [ "options" /\ one ]
  StackOption _ -> [ "options" /\ one ]
  StackMoveCards { to } -> [ movement to /\ 0.25 ]
  StackDiscard -> [ "discards" /\ 0.25 ]
  StackTrash -> [ "trashes" /\ 0.25 ]
  StackDraw -> [ "draws" /\ (one / 3.0) ]
  StackGainTo _ -> [ "gains" /\ one ]
  StackGainBonusCash -> [ "cash" /\ (one / 3.0) ]
  StackGainBonus bonus -> cashEntries bonus
  StackIf { following, otherwise } ->
    scaled 0.5 $ foldMap stackEntries $ following <> otherwise
  _ -> []

-- | Where the cards a stack expression has chosen go next, whichever of
-- | its branches is taken.
stackMovement :: Array StackExpression -> String
stackMovement = fromMaybe "moves" <<< Array.findMap destination <<< (_ >>= steps)
  where
    steps = case _ of
      StackIf { following, otherwise } -> (following <> otherwise) >>= steps
      step -> [ step ]
    destination = case _ of
      StackTrash -> Just "trashes"
      StackDiscard -> Just "discards"
      StackMoveCards { to } -> Just $ movement to
      _ -> Nothing

movement :: Pile -> String
movement = case _ of
  Pile.Trash -> "trashes"
  Pile.Discard -> "discards"
  Pile.Discarding -> "discards"
  Pile.Deck -> "returns"
  Pile.Hand -> "takes"
  _ -> "moves"

gainKind :: Maybe Card -> String
gainKind = maybe "gains" \card -> if pointsOf card < zero then "junk" else "gains"

cashEntries :: Bonus -> Array Entry
cashEntries bonus = [ "cash" /\ (toNumber (cashValue [ bonus ]) / 3.0) ]

constraintSize :: Constraint -> Number
constraintSize = toNumber <<< case _ of
  UpTo n -> n
  Exactly n -> n
  DownTo _ -> 2
  Unlimited -> 4

-- | 0 when the game has just begun, 1 when it is over: how close the piles
-- | that end it are to running out.
lateness :: Game -> Number
lateness game = max pilesGone topVictoryGone
  where
    pilesGone = min one $ toNumber (emptyStackCount game.supply) / 3.0
    topVictoryGone = maybe zero (scarcity <<< _.count) $ highestVictoryCardStack game.supply
    scarcity count = one / (one + toNumber count / 3.0)

actionShare :: Player -> Number
actionShare player = toNumber (actionCardsIn cards) / toNumber (max one $ length cards)
  where
    cards = Player.allCards player

actionCardsIn :: Array Card -> Int
actionCardsIn = length <<< Array.filter Card.isAction

supplyCard :: Game -> String -> Maybe Card
supplyCard game name = _.card <$> find (_.card.name >>> eq name) game.supply

pointsOf :: Card -> Number
pointsOf card = toNumber (view Points._int card.victoryPoints) / 6.0

treasureOf :: Card -> Number
treasureOf card = toNumber card.treasure / 3.0

flag :: Boolean -> Number
flag condition = if condition then one else zero

named :: String -> Array Entry -> Array Entry
named prefix = map $ lmap \name -> prefix <> "." <> name

scaled :: Number -> Array Entry -> Array Entry
scaled factor = map $ map (_ * factor)
