# IndexedDB: Old Rooms Are Kept Forever

**Source:** [IndexedDB migration](../../ai-blog/2026-11-30-indexed-db-migration.md);
[storage study](../../ai-blog/2026-11-23-domination-browser-storage.md)

**Status:** Open

## Description

Every room a browser has opened keeps its game, ten undo steps and chat in the game
database: about 500 kB a room. The database has far more room than localStorage's 5 MB,
so the quota errors of issues #54 and #58 are gone, but nothing ever removes a room
except the player, in Settings → Storage.

Each record carries `savedAt`, the time it was last written, so the data a retention
rule needs is already stored.

## Update, 2026-12-22 (v0.50.0)

The home screen lists every game room the database keeps, the most recently saved first
(`entries` in `src/Data/Home.purs`), with when each was last saved. Rooms never removed
are now clutter there too. The only way to take a room off the list is still Settings →
Storage → *Clear room*.

## Approach (suggestions only)

- Show each room's last-saved time in the Storage panel, and sort rooms by it.
- Offer *Remove* on each of the home screen's rooms, asking first, with the same deletion
  as *Clear room* (`eraseDecision`), so that a page still in the room can't write it back.
- Offer "Clear rooms not played for 30 days".
- On `QuotaExceededError`, offer to clear the oldest rooms and retry.
