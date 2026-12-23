# Home Screen: Watch a Game Without Playing

**Source:** [GitHub issue #78](https://github.com/bagrounds/domination/issues/78);
[home screen research](../../ai-blog/2026-12-20-home-screen-research.md);
[home screen](../../ai-blog/2026-12-22-home-screen.md)

**Status:** Open (needs a design first)

## Description

Issue #78 asks for a home screen that also shows games to watch. The home screen of
v0.50.0 doesn't: there is no way to be in a game without a seat.

Today a page shows a game from a seat. A seat outside the game shows "You cannot be
player 4 in a 3 player game", and a seat inside it shows that player's hand and lets the
page play for them. Every device in a room holds the whole game, every hand included, so
what a watcher may see is a matter of what the page shows, not of what it receives.

## Questions to Answer First

- What does a watcher see: the supply, the plays and the scores only, or one player's
  hand, or every hand?
- Does the host decide whether a room can be watched?
- How does a watcher appear to the players (the room's count of others is the only
  presence today)?
- Should the bots a watcher's device has configured stay out of the game?

## Acceptance Criteria

- [ ] A written answer to the questions above, agreed before any code.
- [ ] A page can show a game without a seat: no hand, no controls that play.
- [ ] The home screen offers *Watch* only where that view exists.
