# IndexedDB: A Browser Can Empty the Game Database

**Source:** quota testing for the [IndexedDB migration](../../ai-blog/2026-11-30-indexed-db-migration.md)

**Status:** Open (partly mitigated)

## Description

Reaching the origin's storage quota is handled: the write aborts with
`QuotaExceededError`, the problem dialog says storage is full, and the unsaved records go
out with the next save that fits.

A physically full disk is different. In Chrome, on a 260 MB file system filled through
IndexedDB, the browser closed every open connection and then recreated the origin's
databases empty. Every room saved in that browser was gone, without any error reaching
the page beforehand.

## What happens now

- A page that is open keeps its own copy of its room. Its next save finds the connection
  closed, opens a new one, and writes the whole room back, at the generation the page
  read (`flushDecision` in `src/Data/RoomRecord.purs`, `send` in
  `src/Capability/RoomStore.purs`). This is tested against `fake-indexeddb` in
  `test/RoomStore.purs`, not in a browser on a full disk.
- Rooms that no open page holds are lost. In a game room, the mailbox or another player
  sends the game back; undo history and chat don't come back.

## Approach (suggestions only)

- Ask for persistent storage (`navigator.storage.persist()`) once a player has a game
  worth keeping. It lowers the risk of eviction; it doesn't protect against a full disk.
- Offer export and import of a room, as
  [save and load controls](2026-03-11-save-load-controls.md) proposes.
- Reproduce on a full disk in a browser test, and in Firefox and Safari.
