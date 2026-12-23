# Matchmaking: Seat Claiming

**Source:** [Matchmaking design](../docs/2026-10-31-matchmaking-design.md) §6.3

**Status:** Open

## Description

Players in a room still pick their seat with the *Player #* control and agree on it in
chat, so two players can end up in the same seat. Share each member's chosen seat in
presence data, so the control can show which seats are taken and disable them.

## Update, 2026-12-22 (v0.50.0)

Each room now keeps the seat a device takes in it (the `seat` room key,
[home screen](../../ai-blog/2026-12-22-home-screen.md)), so a device with games in several
rooms is shown the right player in each. Seats are still not shared between devices: a
guest who joins a game from the home screen arrives in the seat they chose last, usually
Player 1, the host's. To move, they raise *Players* in Settings → Game to the game's
count, pick *Player #*, and press *Load Game* (`takeSeat` in `e2e/home.js` does exactly
that). Offering the game's free seats on arrival needs the shared seats this issue asks
for.

## Approach

- Add the seat to presence data without changing the `WireMessage` layout, for example
  through a `dom/1` header extension or a body that old clients decode harmlessly. Do not
  append `WireMessage` constructors.
- Resolve conflicts with a single-owner rule (Steam): the lowest live member id keeps the seat.

## Acceptance Criteria

- [ ] Taken seats are visible and disabled in Settings → Game while in a room.
- [ ] Conflict resolution is a pure, property-tested function.
