# Matchmaking: Retire the Shared Global Game

**Source:** [Matchmaking design](../docs/2026-10-31-matchmaking-design.md) §6.2, §7.2 (iteration 3, contract step)

**Status:** Open (blocked until pre-MVP clients are rare)

## Description

During the transition, clients from before rooms existed cannot filter by room. They
adopt games from every room and may rebroadcast them into the global room on startup
(design §7.1). Once those clients are rare, make the global room a **lobby only**:

- Starting a game always creates a room.
- The global room shows *Open games* and lobby chat.
- A dedicated `LobbyWireMessage` body becomes safe, because every client checks the
  header before decoding the body.

## Update, 2026-12-22 (v0.50.0)

The page's bare address now shows a home screen instead of the global room's game
([home screen](../../ai-blog/2026-12-22-home-screen.md)). A page at Home is still in the
global room: it holds that room's game, and lists it as *Everyone's game*, a link to
`#global`. *New game* on Home already creates a room. What is left of this issue is to
stop starting games in the global room (Settings → Game there), and to drop its row from
Home.

## Acceptance Criteria

- [ ] There is a way to tell that pre-MVP clients are rare, for example the version
      reported in the Debug tab, or a `dom/1` share of traffic seen in the global room.
- [ ] *Start game* in the global room creates a room and moves the player into it.
- [ ] The global room never holds a game state.
