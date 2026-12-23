# Home Screen: Rooms Are Listed by Their Codes

**Source:** [Home screen](../../ai-blog/2026-12-22-home-screen.md)

**Status:** Open

## Description

The home screen names each game room by its code: *Room k7m2x9qp*. With a few games on a
device, the player tells them apart by seat, player count and age, not by name. A room
joined by a code friends agreed on (*Room tuesday7*) reads better, but the room a host
gets from *New game* always has a random code.

## Approach (suggestions only)

- Let the host type the room's code when starting it: codes are already any
  `[a-z0-9]{1,32}`, and the home screen's join box already takes a code alone.
- Or keep a name for the room on the device (a room key like `seat`), shown on Home and
  editable in Settings → Game. A name shared with the other players would have to travel
  with the game, which the wire format doesn't carry today.
- List who else plays, once seats are shared
  ([seat claiming](2026-10-31-matchmaking-seat-claiming.md)).

## Acceptance Criteria

- [ ] A player with three games can tell which is which from the home screen alone.
