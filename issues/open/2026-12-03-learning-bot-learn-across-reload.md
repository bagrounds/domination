# Learning Bot: keep learning from a game across a page reload

**Source:** Feedback on the Learning Bot (v0.48.0): a finished game went uncounted

**Status:** Open

## Description

The Learning Bot learns from a game only if one page followed it from its first play to its last. What the page has followed (`Domination.Data.AI.Learning.Episode`) lives in memory, so a reload during a game loses it: the game ends with "The Learning Bot didn't learn from this game: this page didn't follow it from its first play."

Phones reload a page on their own when a tab has been in the background for a while, so a long game played on a phone can go uncounted through no action of the player.

Undoing no longer costs the game (the decisions made after the state returned to are dropped), and the game-over screen, the game log and Settings → Bots now say whether a game counted and why not. A reload is the common cause that is left.

## Potential Approaches

- Save the episode on the device after each of the bot's plays, and take it up again when the saved game it belongs to is restored.
- The saved episode must name its game: the room, the step, and something that tells one game from another at the same step (the game's version, or a hash of its state), so that a game changed by another tab or device isn't taken for the one followed.
- Size: a decision is a sparse vector of a few dozen numbers and a game has a few hundred of them. Only the decisions of the last 10 steps need keeping apart, since Undo reaches back no further; older ones can be added up.
- A save that fails must not stop the game: the game then simply doesn't count, with its reason shown.

## Also Worth Doing

- Tell in Settings → Bots, while a game is on, whether it is still being followed.
- Learn from games played on several devices at once, where each page sees only some of the plays.
