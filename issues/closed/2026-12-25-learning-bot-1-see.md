# Learning Bot: See What a Game Changed

**Source:** [Seeing and tuning what the Learning Bot learns](../../ai-blog/2026-12-25-learning-bot-transparency-and-tuning.md) · [issue #85](https://github.com/bagrounds/domination/issues/85)

**Status:** Closed

**Order:** 1 of 4. Start here; the others build on its store and tab.

## Description

After a game the app says only that the Learning Bot learned. Show the whole update: the reward, what the bot expected, how unusual the game was, which limits applied, and every weight that moved. Show the model: all its weights, where each started and how far it has drifted. Keep a history of lessons. Put it in a new **Learning** tab in Settings. This pull request changes nothing about how the bot plays or learns.

Everything is used from the web app. Nothing here may need a terminal or a checkout.

## Scope

- **Storage in IndexedDB.** Add a `learning` object store to the game database as the next upgrade step in `src/Capability/RoomDatabase.js`, behind a new `LearningStore` capability. It holds the model, the Learning tab's settings and one record per lesson. Move the model out of localStorage (`learning_model`): copy it in, and remove the old copy only after the database confirms the write. When the database can't be used, keep today's localStorage behaviour and say on the tab that history isn't kept.
- **`study`.** A pure function returning the working of one update (reward, expected, typical surprise, advantage wanted and used, step wanted and used, weights left at the limit, the new model). `learn` becomes its `model` field, so what is shown is what was applied.
- **Lesson view.** The numbers above in plain words, then the weights that moved, largest first, with before, after and a bar; smaller moves behind "Show smaller changes". The first game says it only set expectations. A game that didn't count keeps its reason. The game-over line links here.
- **Journal.** Lessons kept, newest first, with a reward chart and a wins chart. Tapping one opens it.
- **Model view.** Every weight with its starting value, value now and drift; sort by size, drift or name; filter by text; weights at the limit marked. The eight learning constants shown read-only with one sentence each.
- **Labels.** A plain-English label built from the parts of a feature name, beside the raw name.
- **Settings, each a number you type, each stored, each with "Restore default":** lessons kept (200; any whole number from 0), smallest change listed (0.001; 0 or more), smallest change stored (0.001; 0 or more), decimal places (3; 0 to 10), games per point on the wins chart (10; 1 or more). No setting is a fixed list of choices.
- **Storage tab.** Shows the learning data as one entry with its size, and clears it.

## How we'll know it works

- Write the tests first: each item below starts as a failing test.
- Run `TEST_SECTIONS="learning" npm test` while iterating, the whole suite before finishing, and `cd e2e && npm run learning-bot` after `npm run bundle`.

### Types

- `Study` is a record whose `model` is the only way `learn` gets its result; no second calculation exists for display.
- Settings are a newtype built only by a validating function that returns the reason a value is refused; the screen renders from one list of setting descriptions.
- Journal length, decimal places and thresholds are their own newtypes, not bare `Int` and `Number`.
- A lesson record carries the model schema; a record from another schema is refused on decode.

### Property tests

- `learn lesson model == (study lesson model).model`, for any lesson and model.
- Weights after equal weights before plus `step.used`, held to the weight limit.
- `step.used` never exceeds the step limit in any weight; `advantage.used` never exceeds the advantage limit; where neither limit applied, wanted equals used.
- A model's first lesson moves no weight.
- `pinned` names exactly the weights at the limit afterwards.
- Every existing Learning Bot test passes unchanged.
- The journal never holds more lessons than its setting, for any sequence of lessons and setting changes; shortening drops the oldest; lessons and settings survive a JSON round trip.
- Any setting value inside what is accepted is taken as typed; any outside is refused with a reason.
- Every feature name in the starting weights has a label; a label is never empty; an unknown name falls back to itself.
- On `fake-indexeddb` (as `test/RoomStore.purs` does): a model in localStorage reads back equal from the database; the old copy is removed only after a confirmed write; a failed write leaves it in place; opening a version 1 database upgrades it and keeps every room record.

### Browser test (`e2e/learning-bot.js`)

- After the second finished game, the Learning tab shows a lesson whose listed changes are the differences between the saved model before and after.
- After the first game it says no weight moved.
- Typing 3 into "lessons kept" and finishing five games leaves three lessons, and they survive a reload.
- A page seeded with a localStorage model shows the same games-learned count, and `learning_model` is gone from localStorage.
- Extend `npm run storage` so a database made by the previous release opens with its rooms intact.

### Checked by hand, with a screenshot in the pull request

- The Learning tab on a phone-width screen and a wide one: lesson, history, model.

## Acceptance Criteria

- [ ] The Learning tab shows the last lesson, the lesson history and the full model, with labels.
- [ ] Learning data, including the model, is in IndexedDB; nothing new is written to localStorage.
- [ ] Every numeric setting accepts any number in its valid domain and persists.
- [ ] Play and learning are unchanged: existing unit and browser tests pass untouched.
- [ ] Minor version bump, and an `ai-blog` post that reports what was measured and what was not.
