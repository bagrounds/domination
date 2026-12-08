# IndexedDB: The Migration Is Tested in Chrome Only

**Source:** [IndexedDB migration](../../ai-blog/2026-11-30-indexed-db-migration.md)

**Status:** Open

## Description

`e2e/storage.js` runs the move from localStorage to the game database in Chrome. The
store's logic also runs against `fake-indexeddb` in `npm run test`. Neither is Safari or
Firefox.

Known differences worth testing:

- Safari can drop a page's IndexedDB connection while the page is in the background;
  later transactions fail until the page reconnects. The store reconnects once per failed
  save (`send` in `src/Capability/RoomStore.purs`), tested in Chrome and `fake-indexeddb`
  by closing the page's connection from the test.
- `IDBTransaction.commit()` and the `durability` option are used when present and
  skipped when not.
- Private browsing modes can refuse or shrink IndexedDB. Where rooms never moved to the
  database, a database that can't be opened leaves the room in localStorage and says so.
  Where they did, the page keeps its room in memory only and says it isn't saved.

## Tasks

- [ ] Run `e2e/storage.js` in WebKit and Firefox
      (see [WebKit e2e](2026-11-14-ios-compatibility-webkit-e2e.md)).
- [ ] Try a real iPhone: play, background the app for a few minutes, come back, play.
