-- | The home screen: what a page shows when no link leads it into a room.
-- | From here a player starts a game, joins one by its invitation, or goes
-- | back to one of the games this browser keeps.
module Domination.UI.Home (render) where

import Prelude

import AppAction (AppAction(..))
import AppState (Config, HomeScreen)
import Data.Foldable (foldMap)
import Data.Maybe (Maybe(..), maybe)
import Data.String (joinWith)
import Domination.Data.Home (Entry, Listing(..), Summary, ago, summarize, summary)
import Domination.Data.Room (Room(..), unRoomCode)
import Domination.Data.Route (Route(..), routeHash)
import Domination.UI.Css as Css
import Halogen.HTML (HTML)
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Web.UIEvent.KeyboardEvent as KeyboardEvent

type Shown r =
  { home :: HomeScreen
  , roomNotice :: Maybe String
  , dominationConfig :: Config
  | r
  }

render :: forall w r. Shown r -> HTML w AppAction
render { home, roomNotice, dominationConfig } = HH.div
  [ HP.class_ Css.homeScreen ]
  [ HH.h1 [ HP.class_ Css.title ] [ HH.text "Domination" ]
  , HH.div
    [ HP.class_ Css.homeContent ]
    $ foldMap (pure <<< renderIgnoredLink) roomNotice
    <> [ renderNewGame
       , renderJoin home
       , renderGames home
       , renderGlobalRoom $ summarize dominationConfig.nextPlayerIndex <$> home.here
       ]
  ]

renderIgnoredLink :: forall w i. String -> HTML w i
renderIgnoredLink fragment = HH.p
  [ HP.class_ Css.homeNotice
  , HP.attr (HH.AttrName "role") "status"
  ]
  [ HH.text $ "That link (#" <> fragment <> ") doesn't lead to a game." ]

renderNewGame :: forall w. HTML w AppAction
renderNewGame = HH.section_
  [ HH.button
    [ HP.class_ Css.homeNewGame
    , HE.onClick \_ -> CreateRoom
    ]
    [ HH.text "New game" ]
  , hint "Opens a private room, where you add bots or invite friends, then start."
  ]

renderJoin :: forall w. HomeScreen -> HTML w AppAction
renderJoin { invite, inviteRefused } = HH.section_
  $ [ HH.div
      [ HP.class_ Css.homeJoin ]
      [ HH.input
        [ HP.type_ HP.InputText
        , HP.value invite
        , HP.placeholder invitationLabel
        , HP.attr (HH.AttrName "aria-label") invitationLabel
        , HP.attr (HH.AttrName "autocapitalize") "off"
        , HP.attr (HH.AttrName "autocomplete") "off"
        , HP.attr (HH.AttrName "spellcheck") "false"
        , HE.onValueInput WriteInvite
        , HE.onKeyDown \event -> if KeyboardEvent.key event == "Enter" then AcceptInvite else DoNothing
        ]
      , HH.button
        [ HE.onClick \_ -> AcceptInvite ]
        [ HH.text "Join" ]
      ]
    ]
  <> if inviteRefused then [ refusal ] else []
  where
    invitationLabel = "Invite link or room code"
    refusal = HH.p
      [ HP.class_ Css.homeNotice
      , HP.attr (HH.AttrName "role") "alert"
      ]
      [ HH.text "That isn't an invite link or a room code." ]

renderGames :: forall w. HomeScreen -> HTML w AppAction
renderGames home = HH.section_
  $ [ HH.h2_ [ HH.text "Your games" ] ]
  <> case home.games of
      Looking -> [ hint "Looking for your games…" ]
      Listed [] -> [ hint "No games on this device yet." ]
      Listed games ->
        [ HH.ul_ $ renderGame home <$> games
        , hint "Each as this device last saw it. Opening a game catches it up."
        ]
      Unavailable reason ->
        [ HH.p
          [ HP.class_ Css.homeNotice
          , HP.attr (HH.AttrName "role") "alert"
          ]
          [ HH.text $ "Couldn't read the games saved on this device (" <> reason <> ")." ]
        ]

renderGame :: forall w. HomeScreen -> Entry -> HTML w AppAction
renderGame { readAt, copied } kept@{ code, savedAt } = renderRoom
  { room
  , name: "Room " <> unRoomCode code
  , summary: summary kept
  , age: ago readAt <$> savedAt
  }
  [ HH.button
    [ HE.onClick \_ -> CopyInviteLink room ]
    [ HH.text $ if copied == Just room then "Link copied" else "Copy invite link" ]
  ]
  where
    room = GameRoom code

renderGlobalRoom :: forall w i. Maybe Summary -> HTML w i
renderGlobalRoom shared = HH.section_
  [ HH.h2_ [ HH.text "Global room" ]
  , HH.ul_ [ renderRoom { room: GlobalRoom, name: "Everyone's game", summary: shared, age: Nothing } [] ]
  , hint "One game, shared by everyone who opens Domination without an invite link."
  ]

type RoomRow =
  { room :: Room
  , name :: String
  , summary :: Maybe Summary
  , age :: Maybe String
  }

-- | A room as a link into it, with what else can be done with the room
-- | beside the link.
renderRoom :: forall w i. RoomRow -> Array (HTML w i) -> HTML w i
renderRoom row besides = HH.li
  [ HP.classes $ [ Css.homeGame ] <> if maybe false _.yourTurn row.summary then [ Css.yourTurn ] else [] ]
  $ [ HH.a
      [ HP.class_ Css.homeGameLink
      , HP.href $ routeHash $ Into row.room
      ]
      [ HH.span [ HP.class_ Css.homeGameName ] [ HH.text row.name ]
      , HH.span [ HP.class_ Css.homeGameStatus ] [ HH.text $ maybe "No game yet" _.status row.summary ]
      , HH.span [ HP.class_ Css.homeGameDetail ] [ HH.text detail ]
      ]
    ]
  <> besides
  where
    detail = joinWith " · " $ foldMap (pure <<< _.seat) row.summary <> foldMap pure row.age

hint :: forall w i. String -> HTML w i
hint text = HH.p [ HP.class_ Css.homeHint ] [ HH.text text ]
