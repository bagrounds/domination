# Home Screen: Games Are Listed As the Device Last Saw Them

**Source:** [Home screen](../../ai-blog/2026-12-22-home-screen.md)

**Status:** Open

## Description

The home screen lists each game room with how its game stood when this device last saved
it: *Your turn*, *Waiting for Player 2*, *Game over*. A page holds one room's state, and
a page at Home is in the global room, so it never hears what happened since in the other
rooms. A player whose turn came while they were away still reads *Waiting for Player 1*
until they open the game, which then catches up from its mailbox. Home says so under the
list.

For asynchronous play this is the question Home should answer by itself: which of my
games wait for me?

## Approach (suggestions only)

- Each room's saved `mailbox_sync` record holds the last revision the device confirmed.
  Ask the room's mailbox with `If-None-Match` for that revision: `304` costs almost
  nothing, and `200` carries the newer game envelope.
- Read the envelope as `Main` does (`adoptEnvelope`: check the header's room, then decode
  the game), and show its standing in the row without saving it. A page writes only its
  own room, so the room's own page still does the catching up.
- Ask only when Home comes into view, and only for games that aren't over, newest first,
  up to a small number: the free mailbox counts requests.
- `Domination.Data.SavedGame.standing` already tells how a game stands for a seat.

## Acceptance Criteria

- [ ] With the mailbox reachable, Home shows *Your turn* for a game another player moved
      in, without the game having been opened.
- [ ] With the mailbox unreachable, Home shows what it shows today, and says how old it is.
- [ ] No request for finished games, and none while Home isn't shown.

## See Also

- [Turn notifications](2026-11-03-async-play-turn-notifications.md) would tell a player
  whose page is closed.
