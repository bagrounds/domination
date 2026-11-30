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

## Approach (suggestions only)

- Show each room's last-saved time in the Storage panel, and sort rooms by it.
- Offer "Clear rooms not played for 30 days".
- On `QuotaExceededError`, offer to clear the oldest rooms and retry.
