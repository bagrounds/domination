# Learning Bot: Measure a Change With Trial Games

**Source:** [Seeing and tuning what the Learning Bot learns](../../ai-blog/2026-12-25-learning-bot-transparency-and-tuning.md) · [issue #85](https://github.com/bagrounds/domination/issues/85)

**Status:** Open

**Order:** 3 of 4. Needs 1. Works without 2, and is most useful with it.

## Description

A handful of real games can't tell a good setting from a lucky one: in eight measured games the bot lost, won five in a row and lost again. Add a **trial** to the Learning tab: a batch of whole bot-against-bot games played in the app, with a result that says how sure it is. The games must not freeze the page, so they run in a Web Worker.

Everything is used from the web app. Nothing here may need a terminal or a checkout.

## Scope

- **Game loop in `src`.** Move the whole-game loop from `test/LearningBot.purs` (`play_game`, `train`) into the app; the tests and `Test.LearningBotTraining` use it from there.
- **Web Worker.** A second bundle with its own entry module (`Domination.Worker.Trial`). The page sends the model, tuning and request; the worker posts progress after each game and the result at the end; Stop ends the worker and keeps the finished games. The worker stores nothing; the page writes results to IndexedDB. `npm run bundle`, `scripts/deploy` and the service worker's cache list all take in the second bundle, so trials work offline.
- **Seeded.** The worker's games draw from a seeded generator, so the same seed, model, tuning and request give the same result. The seed is shown with the result; blank means a fresh one each run.
- **Two modes.** *Measure*: weights frozen, never touches the model or journal. *Practise*: learns after each game on a copy; at the end shows the result and how far the weights moved, with "Keep" and "Discard". Nothing replaces the model without "Keep". Practice lessons stay out of the journal.
- **Results.** Wins, ties, losses, average score, games given up, time taken, and a range for the share of games won. Kept in IndexedDB with their tuning; two can be compared, and the screen says when their ranges overlap.
- **Settings, each typed, stored, with "Restore default":** games (100; any whole number from 1), plays before a game is given up (100,000; 1 or more), results kept (50; 0 or more), confidence of the range (95%; above 0, below 100), seed (blank or any whole number). Chosen, not typed: opponent, the bot's seat (alternate, first, second), kingdom. No fixed list of batch sizes.
- **Estimate.** While running, show games done, wins so far and the time left, from the games played so far.

## How we'll know it works

- Write the tests first: each item below starts as a failing test.
- Run `TEST_SECTIONS="learning" npm test` while iterating, the whole suite before finishing, and `cd e2e && npm run learning-bot` after `npm run bundle`.

### Types

- Messages to and from the worker are two sum types with JSON codecs shared by both bundles; an unknown message is a decode error, not a crash.
- A trial's state is one sum type (idle, running with progress, stopped with partial result, finished, failed with reason, practised and awaiting Keep or Discard); the screen is a function of it, so "running with no worker" can't be written.
- Measure and Practise return different result types: only a Practise result holds a model to keep.
- Game count, play limit, confidence and seed are newtypes with validating constructors.

### Property tests

- Same seed, model, tuning and request: same result, game for game.
- Measure returns no model, and the model given is unchanged by construction; a discarded Practise leaves the stored model equal to what it was.
- A Practise result's model equals folding `learn` over the batch's lessons in order.
- Wins + ties + losses + given up == games asked for, or games finished when stopped.
- The range lies within 0 to 1, contains the share won, and narrows or stays as confidence drops; with 0 games it is the whole of 0 to 1.
- Alternating seats differ by at most one game.
- Every request and reply survives a JSON round trip.
- A game given up at the play limit counts as given up, never as a loss.
- Results kept never exceed the setting.

### Browser test (`e2e/learning-bot.js`)

- Type 7 into Games and run: the result reports 7 games. Type 0: refused with its reason.
- **The page doesn't freeze:** during a trial of 30 games, a timer on the page ticking every 50 ms never falls more than 200 ms behind, and a tab switch in Settings completes.
- Stop during a run: the run ends within a second and reports the games finished.
- Run twice with seed 42: identical results.
- Measure leaves the saved model byte-for-byte the same. Practise then Discard does too. Practise then Keep changes the games-learned count by the batch size.
- Results survive a reload.
- With the network off after first load, a trial still runs (the worker bundle is cached).
- Add a WebKit run of the trial if the [WebKit browser tests](2026-11-14-ios-compatibility-webkit-e2e.md) exist by then; otherwise say in the post that iOS was not tested.

### Checked by hand, with a screenshot in the pull request

- A finished Measure result beside a second one, with the overlap sentence.

## Acceptance Criteria

- [ ] A trial of any typed size runs in a Web Worker while the page stays responsive, with progress and Stop.
- [ ] Measure never changes the model; Practise changes it only on "Keep".
- [ ] Results carry a range, persist in IndexedDB, and can be compared.
- [ ] The post reports how long 100 games took in a real browser.
- [ ] Minor version bump, and an `ai-blog` post that reports what was measured and what was not.
