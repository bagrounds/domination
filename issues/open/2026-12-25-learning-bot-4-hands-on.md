# Learning Bot: Edit Weights and Ask Why It Played That

**Source:** [Seeing and tuning what the Learning Bot learns](../../ai-blog/2026-12-25-learning-bot-transparency-and-tuning.md) · [issue #85](https://github.com/bagrounds/domination/issues/85)

**Status:** Open

**Order:** 4 of 4. Needs 1; the before-and-after check needs 3. **Decision needed first:** is showing the bot's alternatives acceptable, and is "after the game, or during local-only games by setting" the right rule? If not, ship the weight editing alone.

## Description

The last step of understanding the bot is changing one thing and watching what happens, and asking why it made a play. Let a player edit any weight on the Learning tab, and see, for a play the bot made, what else it could have done and how likely each was.

Everything is used from the web app. Nothing here may need a terminal or a checkout.

## Scope

- **Edit a weight.** Tapping a weight in the model view lets you type a value. Any finite number is accepted; one beyond the weight limit is refused with the reason, since the next lesson would pull it back. "Back to start" on each row, and "Back to start" for all edited weights. Edits are saved at once and apply to the bot's next play.
- **Edits are visible.** An edited weight is marked, the journal records an edit as its own entry (which weight, from, to), and the reward chart marks where edits happened, so a change in results can be traced to it.
- **Add a weight.** A feature name the model doesn't hold yet can be given a weight; names come from a list of every feature the app can produce, not free text.
- **Why this play (decide before building, see below).** For each of the Learning Bot's plays in the current game: the plays it could have made, the likelihood of each, the draw, and the features that most separated the chosen play from the likeliest other. Kept in memory for the current game only.
- **Privacy rule for "why".** The alternatives can show cards the bot held. Default: shown only once the game is over. A setting allows it during the game, for games on this device with no remote players.

## How we'll know it works

- Write the tests first: each item below starts as a failing test.
- Run `TEST_SECTIONS="learning" npm test` while iterating, the whole suite before finishing, and `cd e2e && npm run learning-bot` after `npm run bundle`.

### Types

- An edit is a value of its own type (feature, from, to); the model is changed only by applying one, and applying returns the reason when refused.
- The list of producible feature names is derived from the same code that builds features, so the two can't drift.
- A decision's explanation is built by the same function that makes the decision: `decideWith` returns its likelihoods, and choosing is a field of that result.
- Whether an explanation may be shown is a pure function of the game's state and the setting, returning a sum type the view must match on.

### Property tests

- Applying an edit then reading the weight gives the value typed; every other weight is unchanged.
- "Back to start" gives the starting weight exactly; on every edited weight it gives the starting weights exactly.
- An edit beyond the weight limit, or not a finite number, is refused and the model is unchanged.
- The option `decideWith` returns is the one its explanation marks as chosen, for any model, options and draw; the explanation's likelihoods sum to 1.
- The separating features listed are exactly those where the two plays' features differ.
- Every feature name produced over generated games and plays is in the producible list.
- No explanation is shown for a game in progress with a remote player, for any setting.

### Browser test (`e2e/learning-bot.js`)

- Edit a weight, reload: the value and its mark remain; a trial run before and after gives different results under the same seed.
- "Back to start" restores it and the mark goes.
- Type a value beyond the limit: refused with the reason.
- After a game ends, a bot play opens to show its alternatives with likelihoods summing to 100%.
- During a game, with the setting off, no alternatives are shown.

### Checked by hand, with a screenshot in the pull request

- An edited weight in the model view; one explained play.

## Acceptance Criteria

- [ ] Any weight can be typed, restored, and seen as edited; edits persist in IndexedDB.
- [ ] If "why this play" is approved: every Learning Bot play in a finished game can be opened, and nothing hidden is shown during a game with remote players.
- [ ] Minor version bump, and an `ai-blog` post that reports what was measured and what was not.
