# Domination

A peer-to-peer deck building game.
Try it at [domination.fun](https://domination.fun/)
or preview the latest push at [bagrounds.github.io/domination](https://bagrounds.github.io/domination/)
(see [Deployments](#deployments)).

## Technology
* peer-to-peer encrypted networking via [Bugout](https://github.com/chr15m/bugout), [WebTorrent](https://webtorrent.io/), [WebRTC](https://webrtc.org/), and [NaCl](http://nacl.cr.yp.to/)
* message compression via [lz-string](https://github.com/pieroxy/lz-string)
* Application written in [PureScript](https://www.purescript.org/)
* Using the [Halogen](https://github.com/purescript-halogen/purescript-halogen) UI framework
* JSON codecs via [Argonaut](https://github.com/purescript-contrib/purescript-argonaut)
* Binary codecs via [arraybuffer-class](https://github.com/athanclark/purescript-arraybuffer-class)
* Sound effects via [webaudio](https://github.com/adkelley/purescript-webaudio) and the [Web Audio API](https://webaudio.github.io/web-audio-api/)
* Effectful capability pattern inspired by [Push Effects To The Edges](https://thomashoneyman.com/guides/real-world-halogen/push-effects-to-the-edges/)
* Light weight, installable, mobile-first, responsive, single page [Progressive Web App](https://web.dev/progressive-web-apps/)
* Light weight [SVG](https://www.w3.org/Graphics/SVG/) icons
* Pure CSS animations
* GitHub Actions CI/CD pipeline deploys every push to GitHub Pages for preview

## Game features
* Custom deck building game logic
* Games are configurable with a custom choice of cards
* Games, undo history and chat persist in the browser's IndexedDB; settings in local storage
* Undo up to 10 actions
* Play alone, or with as many friends as you can find
* Home screen: start a game, join one with an invite link or a room code, and return to any game saved on this device, each listed with how it stood when the device last saw it
* Private games: **New game** on the home screen opens a room; share its invite link (`#room=<code>`)
* The global room, one game shared by everyone without an invite link, is a tap away from the home screen (`#global`)
* In game chat and game log
* Bots (Settings → Bots): Big Money, Random, and a Learning Bot that learns on your device from every game it plays from start to finish, and says at the end of each game whether it did
* Settings → Learning: what the Learning Bot's last game changed, its lesson history, and every weight of its model; type any of the eight numbers that govern how it plays and learns, restore the defaults, and copy its model and tuning to another device
* Asynchronous play in game rooms: moves are kept in a free room mailbox (a Cloudflare Worker, `mailbox/`), so players who were offline catch up when they come back. Without a mailbox (the global room), games are versioned, so a device that comes back with an old game catches up instead of rewinding the others. Visible pages poll the mailbox and replace sockets that went silent, so a phone that slept catches up; a TLA+ model in `tla/` checks the sync algorithm (`tla/check`), and `e2e/` runs browser chaos tests against local servers ([design](docs/2026-11-03-async-play-design.md), [Cloudflare setup](docs/2026-11-03-async-play-cloudflare-setup.md))
* Re-theming form: propose new names for cards, card text and game terms in Settings → Rename, then copy the mapping to share it
* Bug reports: Settings → Debug opens this repository's GitHub bug form with the diagnostics filled in (the newest lines that fit in a link), or copies the full report

## TODO
* Matchmaking: discover and join open games (invite-link rooms and a home screen for this device's games are done)
* Explicit game save and load controls
* Card specific icons
* Reliable message passing
* Custom card editor
* Pseudo-random numbers (for deterministic shuffling and undo, and light weight game state diff based messages)
* More expressive card effect Domain Specific Language (DSL)
* Game AI players
* More thorough tests, including end-to-end browser tests for private game links

## Principles
1. Catch and prevent bugs as early as possible
    1. Write tickets, think, and discuss before doing
    2. Use strong static types to get instant editor squiggles and type-checking errors that prevent writing bugs
    3. Use automated tests to catch bugs we can't catch with static types
    4. Run all quality tests in controlled environments on every build and before allowing merges
    5. Use well-designed, principled abstractions when possible
    6. Constraints liberate; liberties constrain - the less power we have in code, the more guarantees tooling can provide.
2. Automate aggressively
3. Always strive for simplicity
5. Aim for broad platform support by using open, standard technologies
6. Zero cost infrastructure
    1. By running the game code on clients (browsers) we don't need to pay for expensive servers

## Design Decisions & Rationale
1. Progressive Web App
    1. Implement once, support every device, minimizing development and maintenance costs
2. All style, graphics, animations, etc are handled in pure CSS
    1. Complete separation of concerns
    2. All you need to know is CSS to make style, graphic, and animation changes
    3. Avoid all the bugs and complications that come with JavaScript in styling
3. Data is code
    1. The game engine is written such that logic can be programmed with JSON
    2. This allows us to make the logic customizable and put that power in the hands of non-programmer users

## Miscelaneous Notes
- GitHub supports PureScript syntax highlighting natively.

## PureScript
- [purescript.org](https://www.purescript.org)
- [Pursuit](https://pursuit.purescript.org) is the home of PureScript documentation
- [PureScript Discourse](https://discourse.purescript.org)
- [PureScript Discord](https://purescript.org/chat)
- [PureScript by Example](https://book.purescript.org)
- [PureScript: Jordan's Reference](https://jordanmartinez.github.io/purescript-jordans-reference-site)
- [Halogen is better than React at everything](https://chrisdone.com/posts/halogen-is-better-than-react)
- [Client-side web programming in Haskell: A retrospective](https://chrisdone.com/posts/clientside-programming-haskell)
- [PureScript in Production](https://medium.com/@zelenya/purescript-in-production-c27686e2163)

### Libraries
- [Halogen](https://github.com/purescript-halogen/purescript-halogen#halogen) - for building user interfaces
- [Argonaut](https://github.com/purescript-contrib/purescript-argonaut#argonaut) - for working with JSON
- [arraybuffer-class](https://github.com/athanclark/purescript-arraybuffer-class) - for binary serialization
- [webaudio](https://github.com/adkelley/purescript-webaudio#purescript-webaudio) - for the HTML5 [Web Audio API](https://webaudio.github.io/web-audio-api)

## Development
### Install
```sh
npm install
```

### Build
```sh
npm run build
```

### Test
```sh
npm run test
```

The run ends with its slowest sections and the total time. A failing test is followed by what it wrote
to the console, which is otherwise left out (the Game Database section still prints its `Storage:` lines).
To run some sections only, or to see everything:
```sh
TEST_SECTIONS="chat,bug form" npm run test   # sections whose names contain these, in any case
TEST_VERBOSE=1 npm run test                  # every console line, as it is written
```
A run of some sections says so in its last line, and a term that matches no section fails the run.

Browser chaos tests of room sync (needs Chrome, or set `CHROME`; run `npm run bundle` first so `dist/app.js` exists):
```sh
cd e2e && npm ci
npm run chaos -- --room mailbox --runs 3
npm run chaos -- --scenario away --leave pagehide --room global
npm run chaos -- --scenario turns --seed 41 --steps 20 --fill-storage-kb 3500 --heap-mb 512
```

`--scenario turns` plays a long game on two devices, one away each turn, so every turn starts
with a catch-up. A tab crash fails the run with exit code 2. The journal, the JS heap,
DOM size and localStorage probes, and each device's persisted debug log are kept in `e2e/runs/`.
That last command used to crash a tab within a minute
([storage error chat loop](issues/closed/2026-11-07-browser-crash-storage-error-chat-loop.md));
it now passes. With `--fill-storage-kb 4800` the `chaos` scenario still finds
[a device left a play behind](issues/open/2026-11-07-async-play-stale-game-after-failed-save.md).

Browser tests of the move from local storage to the game database (IndexedDB). They play a game in the
previous release, redeploy this build over it, and check what each tab then holds, so they need
the previous release's bundle:
```sh
git fetch origin 19aa52d2f61796b68ecf4fbbbd5788dc4c071766 && git worktree add /tmp/old 19aa52d2f61796b68ecf4fbbbd5788dc4c071766  # v0.46.0
(cd /tmp/old && npm ci && npm run bundle)
npm run bundle
cd e2e && npm ci
npm run storage -- --old-bundle /tmp/old/dist/app.js
```
The `previous release` scenario checks that a database made before the Learning Bot's data moved into it
(version 1) opens with its rooms intact. It needs that release's bundle too, built the same way from commit
`4d56001abc8f51ee08757bb0cdb4fe60ae07303c` and passed as `--previous-bundle <its app.js>`.

Browser test of the Learning Bot: it plays games against the bot, then checks what the bot learned,
what Settings → Learning shows of each lesson, that a typed tuning applies, persists, restores, copies and imports,
that the model moves from local storage to the game database, and what a reload, an undo and a reset do to it (run `npm run bundle` first):
```sh
cd e2e && npm ci
npm run learning-bot
```

Browser test of the home screen: a host starts a game from Home and invites a guest, each of a device's
games keeps its own seat, and links, the Back button, a relay that doesn't answer and a game database
that doesn't open all lead where they should (run `npm run bundle` first):
```sh
cd e2e && npm ci
npm run home
```

Watch a blank Learning Bot learn over a few hundred games against Big Money and Random (takes several minutes):
```sh
npx spago run --main Test.LearningBotBenchmark
```

Have the Learning Bot practise on from the weights it ships with, and print `src/Data/AI/Learning/Pretrained.purs` afresh
(takes several minutes; runs differ a lot, so compare several before keeping one):
```sh
npx spago run --main Test.LearningBotTraining
```

Model-check the sync algorithm with TLA+ (needs Java 11+):
```sh
tla/check
```

### Deploy
```sh
# compiles, bundles, minifies, and gzips all assets in public directory
npm run deploy
```

### Deployments
There are two independent deployments:

| Site | Deployed by | Triggered by |
| --- | --- | --- |
| [bagrounds.github.io/domination](https://bagrounds.github.io/domination/) | `.github/workflows/deploy.yml` (GitHub Actions to GitHub Pages) | every push to **any branch** on GitHub |
| [domination.fun](https://domination.fun/) | the `pages` job in `.gitlab-ci.yml` (GitLab CI to GitLab Pages) | pushes to `master` in the **GitLab** project only |

- The GitHub Pages site is a single shared preview. Whichever branch was pushed most recently is what it serves,
  so it can show unmerged pull request work. Check the version shown in the app to know which build you are on.
- Pushing or merging on GitHub does **not** update domination.fun.
  To release to production, push `master` to the GitLab project and let its `pages` job finish.
- Both sites install a service worker that serves cached assets first.
  After a deploy, reload (or clear site data on mobile) to pick up the new version.

### Start an HTTP server to host the public directory
```sh
# prompts to install node-static if it isn't already installed
# then starts a web server to host the static files in the public directory
# on port 8080
# open localhost:8080 in your browser to view the web app after this
npm run serve
```

### Write header comments for PureScript files with Ollama
Assumes Ollama is installed locally. See the script for more info.
2025-01-12: This script ran for about an hour and a half after I went to bed (😎) to generate comments for all 100 PureScript files in the codebase.
```sh
./scripts/ai-header-comments
```

### Generate Pursuit API Documentation
```sh
npm run docs
```

## AI Summaries
### Project Overview
Domination is a modern web-based deck building game that emphasizes peer-to-peer gameplay. The core architecture features:

- A state-driven game engine written in PureScript using the Halogen framework
- Real-time multiplayer support through WebRTC-based peer-to-peer networking
- Persistent game state in the browser's IndexedDB with 10-action undo capability
- Built-in chat system that integrates with the game state
- Configurable game settings including:
  - Custom kingdom card selection
  - Flexible player counts
  - Game rule variations (e.g. long game option)
- Audio feedback system using the Web Audio API
- Robust message passing system for game state synchronization between peers

The application follows modern web architecture patterns with clear separation of capabilities (audio, broadcasting, storage, etc.) and a strong focus on type safety through PureScript's type system.

The game also features progressive enhancement with PWA support, making it installable and mobile-friendly while maintaining a lightweight footprint.

### Project Architecture
Domination follows a modern, capability-based architecture pattern:

**Core Architecture Layers:**
- UI Components (Halogen-based)
  - Game HUD for displaying player state
  - Card chooser for deck building
  - Chat interface for player communication
  - Settings menu for game configuration
- Game Engine
  - Card and supply management system
  - Player state tracking
  - Turn-based game loop
  - Action resolution system
- Network Layer
  - P2P message broadcasting
  - Game state synchronization
  - Player presence management

**Key Technical Components:**
- State Management
  - Uses PureScript's lens system for immutable state updates
  - Maintains game history for undo functionality
  - Persists each room's state to IndexedDB, and device settings to local storage
- Type System
  - Leverages PureScript's strong typing for game rules
  - Uses algebraic data types for card actions and effects
  - Type-safe message passing between peers
- Data Serialization
  - JSON encoding for storage (via Argonaut)
  - Binary encoding for network messages
  - Compressed wire format for efficient transmission

**Framework Integration:**
- Halogen Components
  - Hierarchical component structure
  - Type-safe component communication
  - Pure render functions with effectful edges
- Web Audio
  - Managed audio context
  - Effect-based sound triggering
  - Dynamic sound loading
- WebRTC
  - Peer discovery and connection management
  - Encrypted data channels
  - Connection state monitoring

This architecture enables a fully distributed multiplayer game without requiring a central server, while maintaining type safety and pure functional programming principles throughout the codebase.

