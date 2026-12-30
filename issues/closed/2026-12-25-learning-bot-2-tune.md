# Learning Bot: Tune How It Plays and Learns

**Source:** [Seeing and tuning what the Learning Bot learns](../../ai-blog/2026-12-25-learning-bot-transparency-and-tuning.md) · [issue #85](https://github.com/bagrounds/domination/issues/85)

**Status:** Closed

**Order:** 2 of 4. Needs 1 (the Learning tab, its store, and `study`).

## Description

The numbers that govern the Learning Bot are constants in `src/Data/AI/Learning.purs`. Turn them into settings on the Learning tab that can be changed, restored, exported and imported, so that a player can experiment. An untouched device must play and learn exactly as it does today.

Everything is used from the web app. Nothing here may need a terminal or a checkout.

## Scope

- **`Tuning`.** A newtype holding `temperature`, `learningRate`, `averagingRate`, `advantageLimit`, `stepLimit`, `weightLimit`, `scoreScale` and a new `outcomeShare` (how much of the reward is the outcome and how much the score; half today). `likelihoods`, `decide`, `reward`, `study` and `learn` take it as an argument. `defaultTuning` holds today's values.
- **Any number.** Each parameter is a field you type into. A value is refused only where the arithmetic has no meaning: `temperature`, `advantageLimit`, `stepLimit`, `weightLimit`, `scoreScale` above 0; `learningRate` 0 or more; `averagingRate` above 0 and up to 1; `outcomeShare` 0 to 1; always a finite number. A refused value shows its reason beside the field and changes nothing. No sliders with fixed ends, no lists of choices.
- **Applies at once.** The bot's next play uses the new tuning; the next game to end is learned under it. Each lesson in the journal records its tuning, and the lesson view shows it.
- **Stored in IndexedDB,** apart from the model. "Reset learning" keeps tuning; "Restore default tuning" keeps the model.
- **Export and import.** "Copy" puts model and tuning on the clipboard as JSON; "Import" reads pasted JSON through the same decoders, refusing a wrong schema or an unusable value with the reason.
- `smallestDeviation` and `featureLimit` stay constants: the first guards a division, the second defines what the weights mean.

## How we'll know it works

- Write the tests first: each item below starts as a failing test.
- Run `TEST_SECTIONS="learning" npm test` while iterating, the whole suite before finishing, and `cd e2e && npm run learning-bot` after `npm run bundle`.

### Types

- `Tuning`'s constructor is not exported; the only way to make one is the validating function, which returns either a `Tuning` or the parameters refused and why.
- The parameters are one list of descriptions (name, label, explanation, what is accepted, getter, setter); the screen and the tests both walk that list, so a new parameter can't be shown without being tested.
- No function in `Learning` reads a tuning constant from module scope any more; the compiler enforces it once the constants are deleted.

### Property tests

- With `defaultTuning`, every existing Learning Bot test passes unchanged, and `study` gives the same result as before this change for any lesson and model.
- For any accepted tuning, model and options: likelihoods are finite, non-negative and sum to 1; every weight after a lesson is finite and within `weightLimit`.
- At `learningRate` 0 no weight moves, for any lesson.
- Lower `temperature` never lowers the likelihood of the best-scoring option.
- At `outcomeShare` 1 the reward depends only on the outcome; at 0 only on the score; the reward is always between -1 and 1.
- Any accepted tuning survives a JSON round trip; any value outside what is accepted is refused, including `NaN` and infinities.
- Setting a parameter through its description then reading it gives the value set, for every parameter.
- Export then import gives back the same model and tuning.

### Browser test (`e2e/learning-bot.js`)

- Type a temperature of 0.05, play a game, reload: the field still reads 0.05 and the lesson records it.
- Type 0 for temperature: the reason appears, and the stored tuning is unchanged.
- Type a value far outside anything sensible (learning rate 1000): it is accepted.
- "Restore default tuning" brings back today's values and leaves the games-learned count alone.
- Copy, reset learning, import: the weights are those copied.

### Checked by hand, with a screenshot in the pull request

- The tuning view with one refused value showing its reason.

## Acceptance Criteria

- [ ] All eight parameters can be typed, with any number the arithmetic allows.
- [ ] A device that never opens the tab plays and learns exactly as before.
- [ ] Tuning persists in IndexedDB, restores to defaults, and exports and imports with the model.
- [ ] Minor version bump, and an `ai-blog` post that reports what was measured and what was not.
