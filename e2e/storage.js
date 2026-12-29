// Room state moves from localStorage to the game database (IndexedDB), in
// real browsers, starting from state the previous release really wrote.
//
// Each scenario gets its own browser profile, so its own localStorage and
// databases. "old" is the last release before the game database; a scenario
// plays in it, then the site is redeployed (`/dist/app.js` now serves this
// build) and pages reload into the new one, as they do after a real deploy.
//
// usage: node storage.js --old-bundle <path to the old release's app.js>
//                        [--previous-bundle <path to the app.js of the release before the learning store>]
//                        [--only <scenario name>]
//
// The old bundle is built from the commit before the game database:
//   git worktree add /tmp/old 19aa52d2f61796b68ecf4fbbbd5788dc4c071766 && cd /tmp/old && npm ci && npm run bundle
// (then pass /tmp/old/dist/app.js), and this build with `npm run bundle` at
// the root. The "previous release" scenario needs the last release whose
// database was at version 1, built the same way from
//   4d56001abc8f51ee08757bb0cdb4fe60ae07303c
// and passed as --previous-bundle.
import { chromium } from 'playwright-core'
import { fileURLToPath } from 'node:url'
import { startServers } from './servers.js'

const args = Object.fromEntries(process.argv.slice(2).reduce((pairs, arg, i, all) =>
  arg.startsWith('--') ? [...pairs, [arg.slice(2), all[i + 1]]] : pairs, []))
const chrome = process.env.CHROME ?? '/usr/bin/google-chrome'
const oldBundle = args['old-bundle']
const previousBundle = args['previous-bundle']
const newBundle = fileURLToPath(new URL('../dist/app.js', import.meta.url))
const bundlePath = '/dist/app.js'

if (oldBundle === undefined) {
  console.error('usage: node storage.js --old-bundle <path to the old release\'s app.js> [--only <scenario>]')
  process.exit(2)
}

const sleep = ms => new Promise(resolve => setTimeout(resolve, ms))

const until = async (what, condition, timeoutMs = 10_000) => {
  const deadline = Date.now() + timeoutMs
  while (Date.now() < deadline) {
    if (await condition()) return
    await sleep(50)
  }
  throw new Error(`timed out waiting for ${what}`)
}

// ── What runs in the page ──

const roomKeyPattern = '^(room/[a-z0-9]{1,32}/)?(game_state(_[0-9])?|chat|mailbox_sync|game_version|learning_checkpoint|seat)$'

// The servers a page talks to, set before the app first loads.
const pointAtServers = ({ relay, mailbox }) => {
  if (location.protocol !== 'http:') return
  const seed = (key, value) => {
    try {
      if (localStorage.getItem(key) === null) localStorage.setItem(key, JSON.stringify(value))
    } catch (_) {}
  }
  seed('server-url', relay)
  seed('mailbox-url', mailbox)
}

// Everything the page's origin stores for rooms, wherever it is. The game
// database is opened only if it exists: opening a missing one would create
// an empty database by its name.
const readStorage = async pattern => {
  const roomKey = new RegExp(pattern)
  const local = Object.fromEntries(Object.keys(localStorage).map(key => [key, localStorage.getItem(key)]))
  const exists = typeof indexedDB !== 'undefined'
    && (await indexedDB.databases()).some(({ name }) => name === 'domination')
  const database = !exists ? null : await new Promise((resolve, reject) => {
    const request = indexedDB.open('domination')
    request.onerror = () => reject(request.error)
    request.onsuccess = () => {
      const opened = request.result
      const stores = Array.from(opened.objectStoreNames)
      if (!stores.includes('entries')) {
        opened.close()
        resolve({ version: opened.version, entries: [], generations: [] })
        return
      }
      const transaction = opened.transaction(['entries', 'generations'])
      const entries = transaction.objectStore('entries').getAll()
      const generations = transaction.objectStore('generations').getAll()
      transaction.oncomplete = () => {
        opened.close()
        resolve({ version: opened.version, entries: entries.result, generations: generations.result })
      }
    }
  })
  return {
    local,
    localRoomKeys: Object.keys(local).filter(key => roomKey.test(key)).sort(),
    database,
  }
}

// ── A device: one browser profile ──

// `relay: false` leaves the device without a relay, so its tabs can't hand
// each other a game: what a tab then holds, it read from storage.
const noRelay = 'ws://localhost:9'

const openDevices = []

const launchOptions = { executablePath: chrome, args: ['--no-sandbox', '--headless=new'] }

const makeDevice = async (browser, servers, { before = [], relay = true } = {}) => {
  const context = await browser.newContext()
  openDevices.push(context)
  await context.addInitScript(pointAtServers, {
    relay: relay ? servers.relay.url(`storage${Date.now()}`) : noRelay,
    mailbox: servers.mailbox.url,
  })
  for (const script of before) await context.addInitScript(script)
  const pages = []
  const open = async (room = null) => {
    const page = await context.newPage()
    page.lines = []
    page.loads = 0
    page.on('console', message => {
      page.lines.push(message.text())
      if (args.trace !== undefined && /Storage:|rror|Refused|Superseded|Skipped|Initialize completed|Client joined/.test(message.text())) {
        console.log(`     [tab ${pages.indexOf(page)}] ${message.text().slice(0, 220)}`)
      }
    })
    page.on('pageerror', error => page.lines.push(`PAGE ERROR: ${error.message}`))
    page.on('load', () => { page.loads += 1 })
    pages.push(page)
    await page.goto('about:blank')
    await page.goto(`${servers.site.url}/assets/index.html${room === null ? '#global' : `#room=${room}`}`)
    await ready(page)
    return page
  }
  return { context, open }
}

const ready = async page => {
  await page.waitForSelector('.domination', { timeout: 20_000 })
  await until('the app to finish starting', () => page.lines.some(line => line.includes('Initialize completed')), 20_000)
}

const reload = async page => {
  page.lines.length = 0
  await page.reload()
  await ready(page)
}

// Waits for a page to reload on its own, into whatever the site now serves.
const reloaded = async (page, loadsBefore) => {
  await until('the page to reload itself', () => page.loads > loadsBefore, 15_000)
  await until('the reloaded app to start', async () =>
    page.lines.filter(line => line.includes('Initialize completed')).length > 0
      && await page.isVisible('.domination'), 20_000)
}

const storage = page => page.evaluate(readStorage, roomKeyPattern)

const prefix = room => room === null ? '' : `room/${room}/`

const record = (stored, key) => {
  const inDatabase = stored.database?.entries.find(entry => entry.key === key)
  return inDatabase !== undefined ? inDatabase.value : stored.local[key] ?? null
}

const step = (stored, room = null) => {
  const game = record(stored, `${prefix(room)}game_state`)
  return game === null ? null : JSON.parse(game).i
}

const savedStep = async (page, room = null) => step(await storage(page), room)

const databaseKeys = stored => (stored.database?.entries ?? []).map(entry => entry.key).sort()

// A page sits down in the room it opens: the room keeps the seat it takes.
const withSeat = (keys, room = null) => [...keys, `${prefix(room)}seat`].sort()

const generation = (stored, scope) =>
  stored.database?.generations.find(entry => entry.scope === scope)?.generation ?? 0

const startGame = async page => {
  if (!await page.isVisible('button.new-game-button')) await page.click('.settings-button')
  await page.click('button.new-game-button')
  await until('the new game to be saved', async () => await savedStep(page, roomOf(page)) === 0)
}

const roomOf = page => {
  const match = /#room=([a-z0-9]+)/.exec(page.url())
  return match === null ? null : match[1]
}

// Completes phases until the saved game has moved on by `count` steps.
const play = async (page, count) => {
  const room = roomOf(page)
  const target = await savedStep(page, room) + count
  for (let tries = 0; tries < count * 6 && await savedStep(page, room) < target; tries++) {
    await page.click('button.next-phase')
    await sleep(120)
  }
  await until(`the game to reach step ${target}`, async () => await savedStep(page, room) === target)
  return target
}

const undo = async page => {
  await page.click('.undo')
  await sleep(300)
}

// A save reaches the database a few milliseconds after the page shows it;
// `saved: false` is for a page that saves nowhere.
const say = async (page, text, { saved = true } = {}) => {
  await page.fill('.chat-input', text)
  await page.click('.send-chat')
  await until('the chat message to show', async () => (await page.textContent('.chat-history')).includes(text))
  if (saved) {
    await until('the chat message to be saved', async () =>
      (record(await storage(page), `${prefix(roomOf(page))}chat`) ?? '').includes(text))
  }
}

const problem = async page => await page.isVisible('#problem-dialog')
  ? { headline: await page.textContent('#problem-headline'), message: await page.textContent('.problem-message') }
  : null

const dismissProblem = page => page.click('#problem-dialog .problem-close')

const openStoragePanel = async page => {
  if (!await page.isVisible('[role=tablist]')) await page.click('.settings-button')
  await page.click('[role=tab]:text-is("Storage")')
  await page.waitForSelector('.storage-group')
}

const storageGroup = (page, title) => page.locator('.storage-group', { has: page.locator(`summary:has-text("${title}")`) })

const deploy = (servers, bundle) => servers.site.substitute(bundlePath, bundle)

const logged = (page, text) => page.lines.filter(line => line.includes(text))

// ── Checking ──

const checker = () => {
  const failures = []
  return {
    failures,
    equal: (what, actual, expected) => {
      if (JSON.stringify(actual) !== JSON.stringify(expected)) {
        failures.push(`${what}: expected ${JSON.stringify(expected)}, got ${JSON.stringify(actual)}`)
      }
    },
    ok: (what, condition, detail = '') => {
      if (!condition) failures.push(`${what}${detail === '' ? '' : `: ${detail}`}`)
    },
  }
}

// Makes the database refuse every write the way a full disk does: the
// transaction aborts, with a QuotaExceededError as its error.
const refuseCommitsWhenFull = () => {
  const commit = IDBTransaction.prototype.commit
  IDBTransaction.prototype.commit = function () {
    if (!window.__databaseFull || this.mode !== 'readwrite') return commit.call(this)
    Object.defineProperty(this, 'error', { get: () => new DOMException('', 'QuotaExceededError') })
    this.abort()
  }
}

// Keeps every connection the page opens, so a test can close them the way a
// browser does when it suspends a page or runs out of disk.
const rememberConnections = () => {
  window.__connections = []
  const open = IDBFactory.prototype.open
  IDBFactory.prototype.open = function (...openArguments) {
    const request = open.apply(this, openArguments)
    request.addEventListener('success', () => window.__connections.push(request.result))
    return request
  }
}

// A save the database refuses is reported once, play and Undo go on from the
// page's own copy, and the first save that fits brings the database up to
// date with everything it missed.
const quotaScenario = ({ name, device: makeQuotaDevice, fill, free }) => ({
  name,
  about: 'a save the database refuses is reported, play goes on, and the next save that fits brings the database up to date',
  run: async ({ browser, servers, check }) => {
    deploy(servers, newBundle)
    const device = await makeQuotaDevice(browser, servers)
    const page = await device.open()
    await startGame(page)
    await play(page, 2)
    await fill(page)
    await page.click('button.next-phase')
    await until('the refused save to be reported', async () => await problem(page) !== null)
    const refused = await problem(page)
    check.ok('the problem is a full storage', refused.headline.includes('storage is full'), refused.headline)
    check.ok('the message names the records and the error',
      /key: '[^']*game_state[^']*' \([0-9]+ chars\).*QuotaExceededError/.test(refused.message), refused.message)
    check.equal('the database still holds the last save that fit', await savedStep(page), 2)
    await dismissProblem(page)
    await page.click('button.next-phase')
    await sleep(300)
    await undo(page)
    check.equal('problems after Undo from the page\'s own copy', await problem(page), null)

    await free(page)
    await page.click('button.next-phase')
    await until('the database to catch up', async () => await savedStep(page) === 4)
    const stored = await storage(page)
    check.equal('undo steps the database missed',
      ['game_state_3', 'game_state_4'].filter(key => !databaseKeys(stored).includes(key)), [])
    check.equal('undo step 3 as the page had it', JSON.parse(record(stored, 'game_state_3')).i, 3)
    await reload(page)
    check.equal('step after a reload', await savedStep(page), 4)
  },
})

// ── Scenarios ──

const scenarios = [
  {
    name: 'fresh install',
    about: 'a new player\'s game is saved in the database, survives a reload, and Undo goes back',
    run: async ({ browser, servers, check }) => {
      deploy(servers, newBundle)
      const device = await makeDevice(browser, servers)
      const page = await device.open()
      await startGame(page)
      await play(page, 3)
      const stored = await storage(page)
      check.equal('room keys in localStorage', stored.localRoomKeys, [])
      check.equal('database version', stored.database.version, 2)
      check.equal('database records', databaseKeys(stored),
        ['game_state', 'game_state_0', 'game_state_1', 'game_state_2', 'game_state_3', 'game_version', 'seat'])
      check.equal('record rooms', [...new Set(stored.database.entries.map(entry => entry.room))], ['*'])
      check.ok('records are stamped', stored.database.entries.every(entry => entry.savedAt > 0))
      await reload(page)
      check.equal('step after reload', await savedStep(page), 3)
      await undo(page)
      await play(page, 0)
      await page.click('button.next-phase')
      await sleep(400)
      check.equal('step after undo and one more play', await savedStep(page), 3)
      check.equal('problems', await problem(page), null)
      check.equal('save errors', logged(page, 'Error saving'), [])
    },
  },
  {
    name: 'upgrade',
    about: 'a game, its undo history and its chat saved by the old release move to the database unchanged, once',
    run: async ({ browser, servers, check }) => {
      deploy(servers, oldBundle)
      const device = await makeDevice(browser, servers)
      const page = await device.open()
      await startGame(page)
      await play(page, 4)
      await say(page, 'saved by the old release')
      const before = await storage(page)
      check.equal('the old release has no database', before.database, null)
      check.ok('the old release saved room keys', before.localRoomKeys.length >= 7, before.localRoomKeys.join(', '))

      deploy(servers, newBundle)
      await reload(page)
      const after = await storage(page)
      check.equal('room keys left in localStorage', after.localRoomKeys, [])
      check.equal('records moved, beside the seat taken', databaseKeys(after), withSeat(before.localRoomKeys))
      check.equal('values moved unchanged',
        before.localRoomKeys.filter(key => record(after, key) !== before.local[key]), [])
      check.equal('player id kept', after.local['player-id'], before.local['player-id'])
      check.equal('server url kept', after.local['server-url'], before.local['server-url'])
      check.equal('step restored', step(after), 4)
      check.ok('chat restored', (await page.textContent('.chat-history')).includes('saved by the old release'))
      check.equal('lines about moving', logged(page, 'Storage: moved').length, 1)
      check.equal('generation after moving', generation(after, '*'), 1)
      check.equal('problems', await problem(page), null)

      await reload(page)
      const again = await storage(page)
      check.equal('lines about moving on the next load', logged(page, 'Storage: moved').length, 0)
      check.equal('generation on the next load', generation(again, '*'), 1)
      check.equal('step on the next load', step(again), 4)

      await undo(page)
      await page.click('button.next-phase')
      await sleep(400)
      check.equal('step after undoing into moved history and playing once', await savedStep(page), 4)
    },
  },
  {
    name: 'upgrade in a room',
    about: 'a game room\'s state, with its mailbox bookkeeping, moves under its own room',
    run: async ({ browser, servers, check }) => {
      deploy(servers, oldBundle)
      const device = await makeDevice(browser, servers)
      const page = await device.open('upgrade1')
      await startGame(page)
      await play(page, 3)
      await until('the old release to reach the mailbox', async () =>
        (await page.textContent('.mailbox-status')).includes('✓'))
      const before = await storage(page)
      check.ok('the old release saved mailbox bookkeeping', before.localRoomKeys.includes('room/upgrade1/mailbox_sync'))

      deploy(servers, newBundle)
      await reload(page)
      const after = await storage(page)
      check.equal('room keys left in localStorage', after.localRoomKeys, [])
      check.equal('records moved, beside the seat taken', databaseKeys(after), withSeat(before.localRoomKeys, 'upgrade1'))
      check.equal('record rooms', [...new Set(after.database.entries.map(entry => entry.room))], ['upgrade1'])
      check.equal('mailbox bookkeeping unchanged',
        record(after, 'room/upgrade1/mailbox_sync'), before.local['room/upgrade1/mailbox_sync'])
      check.equal('step restored', step(after, 'upgrade1'), 3)
      await play(page, 2)
      await until('the new release to reach the mailbox', async () =>
        (await page.textContent('.mailbox-status')).includes('✓'))
      check.equal('mailbox revision after two more plays', servers.mailbox.revision('upgrade1') >= 3, true)
      check.equal('problems', await problem(page), null)
    },
  },
  {
    name: 'old tab',
    about: 'a tab still running the old release reloads when another tab moves the room, and then agrees with it',
    run: async ({ browser, servers, check }) => {
      deploy(servers, oldBundle)
      const device = await makeDevice(browser, servers)
      const oldTab = await device.open()
      await startGame(oldTab)
      await play(oldTab, 3)
      const loadsBefore = oldTab.loads
      oldTab.lines.length = 0

      deploy(servers, newBundle)
      const newTab = await device.open()
      await reloaded(oldTab, loadsBefore)
      check.ok('the old tab now runs the new release', logged(oldTab, 'is in the game database').length > 0)
      await sleep(1500)
      const stored = await storage(newTab)
      check.equal('room keys left in localStorage', stored.localRoomKeys, [])
      check.equal('step in the database', step(stored), 3)
      await play(oldTab, 1)
      check.equal('step after the reloaded tab plays', await savedStep(newTab), 4)
      check.equal('room keys in localStorage after playing', (await storage(newTab)).localRoomKeys, [])
      check.equal('problems in the reloaded tab', await problem(oldTab), null)
      check.equal('problems in the new tab', await problem(newTab), null)
    },
  },
  {
    name: 'full localStorage',
    about: 'with localStorage full the old release can\'t save; the new one moves the room out and saves',
    run: async ({ browser, servers, check }) => {
      deploy(servers, oldBundle)
      const device = await makeDevice(browser, servers)
      const page = await device.open()
      await startGame(page)
      await play(page, 2)
      // Fill what is left, but for a little room for small entries.
      await page.evaluate(() => {
        const chunks = [1 << 20, 1 << 16, 1 << 12, 1 << 8]
        chunks.forEach((size, n) => {
          for (let i = 0; i < 64; i++) {
            try { localStorage.setItem(`filler-${n}-${i}`, 'x'.repeat(size)) } catch (_) { break }
          }
        })
        Object.keys(localStorage).filter(key => key.startsWith('filler-3-')).slice(0, 8)
          .forEach(key => localStorage.removeItem(key))
      })
      await page.click('button.next-phase')
      await until('the old release to report full storage', async () => await problem(page) !== null)
      check.ok('the old release can\'t save',
        (await problem(page)).headline.includes('storage is full'), (await problem(page)).headline)
      const full = await storage(page)
      check.equal('the old release\'s current game', step(full), 3)
      check.equal('the old release\'s undo step 3', full.local.game_state_3 ?? null, null)

      deploy(servers, newBundle)
      await reload(page)
      check.equal('problems after moving', await problem(page), null)
      check.equal('room keys left in localStorage', (await storage(page)).localRoomKeys, [])
      check.equal('step restored', await savedStep(page), 3)
      await play(page, 12)
      check.equal('step after twelve plays', await savedStep(page), 15)
      await undo(page)
      await page.click('button.next-phase')
      await sleep(400)
      check.equal('step after undo and one more play', await savedStep(page), 15)
      check.equal('problems after playing', await problem(page), null)
      check.equal('save errors', logged(page, 'Error saving'), [])
    },
  },
  {
    name: 'clear room in another tab',
    about: 'clearing a room in the Storage panel deletes it for every tab, and no tab writes it back',
    run: async ({ browser, servers, check }) => {
      deploy(servers, newBundle)
      const device = await makeDevice(browser, servers, { relay: false })
      const first = await device.open()
      await startGame(first)
      await play(first, 3)
      const second = await device.open()
      check.equal('the second tab sees the game', await savedStep(second), 3)
      const loads = { first: first.loads, second: second.loads }
      first.lines.length = 0
      second.lines.length = 0

      await openStoragePanel(second)
      const group = storageGroup(second, 'Global room (this room)')
      await group.locator('summary').click()
      await group.locator('button:text-is("Clear room")').click()
      check.ok('the confirmation warns of the reload',
        (await group.locator('.storage-confirm').first().textContent()).includes('This page will reload.'))
      await group.locator('.storage-confirm button:text-is("Delete")').first().click()
      await reloaded(second, loads.second)
      await reloaded(first, loads.first)
      await sleep(2000)
      const stored = await storage(first)
      check.equal('records after clearing, beside the seat the reloaded tabs take', databaseKeys(stored), withSeat([]))
      check.equal('room keys in localStorage', stored.localRoomKeys, [])
      check.equal('generation after clearing', generation(stored, '*'), 1)
      check.equal('problems in the first tab', await problem(first), null)
      check.equal('problems in the second tab', await problem(second), null)

      await startGame(first)
      await play(first, 1)
      check.equal('a new game saves after the clear', await savedStep(first), 1)
    },
  },
  {
    name: 'storage panel',
    about: 'the panel lists, shows and deletes single records; another room\'s goes without a reload',
    run: async ({ browser, servers, check }) => {
      deploy(servers, newBundle)
      const device = await makeDevice(browser, servers)
      const away = await device.open('other1')
      await startGame(away)
      await play(away, 1)
      await away.close()
      const page = await device.open()
      await startGame(page)
      await play(page, 2)
      const loadsBefore = page.loads

      await openStoragePanel(page)
      const panel = await page.textContent('.storage-panel')
      check.ok('the panel sums the game database', /Game database: [0-9,]+ characters in [0-9]+ records/.test(panel), panel.slice(0, 300))
      const mine = storageGroup(page, 'Global room (this room)')
      await mine.locator('summary').click()
      const game = mine.locator('.storage-item', { has: page.locator('.storage-item-label:text-is("Current game")') })
      check.equal('current game rows', await game.count(), 1)
      await game.locator('button:text-is("Show")').click()
      await until('the value to show', async () => await game.locator('textarea').count() === 1)
      check.equal('the shown value is the saved game',
        (await game.locator('textarea').inputValue()).slice(0, 2000), record(await storage(page), 'game_state').slice(0, 2000))

      const theirs = storageGroup(page, 'Room other1')
      await theirs.locator('summary').click()
      await theirs.locator('button:text-is("Clear room")').click()
      check.ok('clearing another room doesn\'t reload this page',
        !(await theirs.locator('.storage-confirm').first().textContent()).includes('This page will reload.'))
      await theirs.locator('.storage-confirm button:text-is("Delete")').first().click()
      await until('the other room to go', async () =>
        databaseKeys(await storage(page)).every(key => !key.startsWith('room/other1/')))
      await sleep(500)
      check.equal('page loads', page.loads, loadsBefore)
      const stored = await storage(page)
      check.equal('this room\'s step', step(stored), 2)
      check.equal('the other room\'s generation', generation(stored, 'other1'), 1)
      check.equal('this room\'s generation', generation(stored, '*'), 0)
      await page.click('.back-button-container button')
      await play(page, 1)
      check.equal('this page still saves', await savedStep(page), 3)

      await openStoragePanel(page)
      await page.click('[role=tab]:text-is("Debug")')
      await until('the bug report', async () => (await page.inputValue('textarea')).includes('Game database:'))
      check.ok('the bug report says where rooms are kept', (await page.inputValue('textarea')).includes('Game database: in use'))
      check.equal('problems', await problem(page), null)
    },
  },
  {
    name: 'delete the database',
    about: 'deleting the whole database from the panel reloads the page into an empty one',
    run: async ({ browser, servers, check }) => {
      deploy(servers, newBundle)
      const device = await makeDevice(browser, servers)
      const page = await device.open()
      await startGame(page)
      await play(page, 2)
      const loadsBefore = page.loads
      page.lines.length = 0
      await openStoragePanel(page)
      const databases = storageGroup(page, 'IndexedDB')
      await databases.locator('summary').click()
      const whole = databases.locator('.storage-item', { has: page.locator('.storage-item-label:text-is("Game database")') })
      await whole.locator('button:text-is("Delete")').click()
      const confirmation = await whole.locator('.storage-confirm').textContent()
      check.ok('the confirmation says every room goes', confirmation.includes('Every room saved in this browser is gone'), confirmation)
      check.ok('the confirmation warns of the reload', confirmation.includes('This page will reload.'))
      await whole.locator('.storage-confirm button:text-is("Delete")').click()
      await reloaded(page, loadsBefore)
      await sleep(500)
      const stored = await storage(page)
      check.equal('records after deleting, beside the seat the reloaded page takes', databaseKeys(stored), withSeat([]))
      check.equal('problems', await problem(page), null)
      await startGame(page)
      check.equal('a new game saves in the new database', await savedStep(page), 0)
    },
  },
  quotaScenario({
    name: 'full database',
    device: (browser, servers) => makeDevice(browser, servers, { before: [refuseCommitsWhenFull] }),
    fill: page => page.evaluate(() => { window.__databaseFull = true }),
    free: page => page.evaluate(() => { window.__databaseFull = false }),
  }),
  {
    name: 'connection closed by the browser',
    about: 'a save after the browser closed the database connection goes out on a new one, with no error shown',
    run: async ({ browser, servers, check }) => {
      deploy(servers, newBundle)
      const device = await makeDevice(browser, servers, { before: [rememberConnections] })
      const page = await device.open()
      await startGame(page)
      await play(page, 2)
      page.lines.length = 0
      await page.evaluate(() => window.__connections.forEach(database => database.close()))
      await play(page, 2)
      check.equal('step saved after the connection closed', await savedStep(page), 4)
      check.equal('problems', await problem(page), null)
      check.equal('reconnections', logged(page, 'Storage: reconnected').length, 1)
      check.equal('save errors', logged(page, 'Error saving'), [])
      await reload(page)
      check.equal('step after a reload', await savedStep(page), 4)
    },
  },
  {
    name: 'no IndexedDB',
    about: 'without a database the room stays in localStorage and says so; it moves once the database is there',
    run: async ({ browser, servers, check }) => {
      deploy(servers, newBundle)
      const withoutDatabase = () => {
        if (sessionStorage.getItem('database-works') === null) {
          Object.defineProperty(window, 'indexedDB', { get: () => undefined, configurable: true })
        }
      }
      const device = await makeDevice(browser, servers, { before: [withoutDatabase] })
      const page = await device.open()
      const shown = await problem(page)
      check.ok('the page says the database is unavailable',
        shown !== null && shown.headline.includes('couldn\'t open its game database'), JSON.stringify(shown))
      check.ok('the message says why', shown !== null && shown.message.includes('IndexedDB is not available'), shown?.message)
      await dismissProblem(page)
      await startGame(page)
      await play(page, 3)
      check.ok('the room is in localStorage', (await storage(page)).localRoomKeys.includes('game_state'))
      await reload(page)
      await dismissProblem(page)
      check.equal('step after a reload without a database', await savedStep(page), 3)
      await openStoragePanel(page)
      await page.click('[role=tab]:text-is("Debug")')
      await until('the bug report', async () => (await page.inputValue('textarea')).includes('Game database:'))
      check.ok('the bug report says rooms are in localStorage',
        (await page.inputValue('textarea')).includes('Game database: unavailable (NotSupportedError'))

      await page.evaluate(() => sessionStorage.setItem('database-works', 'yes'))
      await reload(page)
      const stored = await storage(page)
      check.equal('problems once the database works', await problem(page), null)
      check.equal('room keys left in localStorage', stored.localRoomKeys, [])
      check.equal('step once the database works', step(stored), 3)
    },
  },
  {
    name: 'database never answers',
    about: 'a database that never opens doesn\'t keep the game from starting',
    run: async ({ browser, servers, check }) => {
      deploy(servers, newBundle)
      const silentDatabase = () => {
        Object.defineProperty(window, 'indexedDB', {
          get: () => ({ open: () => ({}), databases: () => Promise.resolve([]) }),
          configurable: true,
        })
      }
      const device = await makeDevice(browser, servers, { before: [silentDatabase] })
      const started = Date.now()
      const page = await device.open()
      const waited = Date.now() - started
      const shown = await problem(page)
      check.ok('the game started within ten seconds', waited < 10_000, `${waited} ms`)
      check.ok('the page says the database timed out', shown !== null && shown.message.includes('TimeoutError'), JSON.stringify(shown))
      await dismissProblem(page)
      await startGame(page)
      await play(page, 1)
      check.ok('the room is in localStorage', Object.keys(await page.evaluate(() => ({ ...localStorage }))).includes('game_state'))
    },
  },
  {
    name: 'database fails to open once',
    about: 'once rooms are in the database, a page that can\'t open it saves nothing, and the next load finds the room untouched',
    run: async ({ browser, servers, check }) => {
      deploy(servers, newBundle)
      const silentWhenAsked = () => {
        if (sessionStorage.getItem('database-silent') !== null) {
          Object.defineProperty(window, 'indexedDB', {
            get: () => ({ open: () => ({}), databases: () => Promise.resolve([]) }),
            configurable: true,
          })
        }
      }
      const device = await makeDevice(browser, servers, { before: [silentWhenAsked], relay: false })
      const page = await device.open()
      await startGame(page)
      await play(page, 2)
      await say(page, 'kept in the database')
      check.equal('rooms are marked as moved', await page.evaluate(() => localStorage.getItem('rooms_in_database')), 'true')

      await page.evaluate(() => sessionStorage.setItem('database-silent', 'yes'))
      await reload(page)
      const shown = await problem(page)
      check.ok('the page says the database didn\'t open',
        shown !== null && shown.headline.includes('couldn\'t open its game database') && shown.message.includes('TimeoutError'),
        JSON.stringify(shown))
      check.ok('the page says nothing is saved',
        (await page.textContent('#problem-consequence')).includes('nothing you do in this room is saved'))
      await dismissProblem(page)
      check.ok('the saved chat isn\'t shown', !(await page.textContent('.chat-history')).includes('kept in the database'))
      await say(page, 'typed without the database', { saved: false })
      await sleep(300)
      check.equal('room keys written to localStorage', (await storage(page)).localRoomKeys, [])

      await page.evaluate(() => sessionStorage.removeItem('database-silent'))
      await reload(page)
      const stored = await storage(page)
      const chat = await page.textContent('.chat-history')
      check.equal('problems once the database opens', await problem(page), null)
      check.equal('step once the database opens', step(stored), 2)
      check.ok('the saved chat is back', chat.includes('kept in the database'))
      check.ok('nothing from the unsaved page replaced it', !chat.includes('typed without the database'))
      check.equal('generation', generation(stored, '*'), 0)
    },
  },
  {
    name: 'previous release',
    about: 'a database made by the release before the learning store opens with its rooms intact, one version on',
    run: async ({ browser, servers, check }) => {
      if (previousBundle === undefined) {
        check.ok('--previous-bundle names the app.js of the release before the learning store', false)
        return
      }
      deploy(servers, previousBundle)
      const device = await makeDevice(browser, servers)
      const away = await device.open('other1')
      await startGame(away)
      await play(away, 2)
      await away.close()
      const page = await device.open()
      await startGame(page)
      await play(page, 3)
      await say(page, 'kept across the upgrade')
      const before = await storage(page)
      check.equal('the previous release\'s database version', before.database.version, 1)

      deploy(servers, newBundle)
      await reload(page)
      const after = await storage(page)
      const games = stored => stored.database.entries
        .filter(entry => /game_state|chat/.test(entry.key))
        .map(({ key, room, value }) => ({ key, room, value }))
      check.equal('database version after the upgrade', after.database.version, 2)
      check.ok('the previous release saved both rooms', games(before).some(entry => entry.room === 'other1')
        && games(before).some(entry => entry.room === '*'), JSON.stringify(databaseKeys(before)))
      check.equal('every room\'s games and chat', games(after), games(before))
      check.equal('generations', after.database.generations, before.database.generations)
      check.equal('room keys in localStorage', after.localRoomKeys, [])
      check.equal('step after the upgrade', await savedStep(page), 3)
      check.ok('the chat is shown', (await page.textContent('.chat-history')).includes('kept across the upgrade'))
      check.equal('problems', await problem(page), null)
      await play(page, 1)
      check.equal('the upgraded database takes the next save', await savedStep(page), 4)
      check.ok('the Learning Bot\'s data is in the database', logged(page, 'the Learning Bot\'s data is in the game database').length > 0)
    },
  },
  {
    name: 'database from a later release',
    about: 'a database upgraded by a later release is left alone',
    run: async ({ browser, servers, check }) => {
      deploy(servers, newBundle)
      const laterRelease = () => new Promise(resolve => {
        const request = indexedDB.open('domination', 7)
        request.onupgradeneeded = () => request.result.createObjectStore('something-new')
        request.onsuccess = () => {
          request.result.close()
          resolve()
        }
      })
      const device = await makeDevice(browser, servers)
      const blank = await device.context.newPage()
      await blank.goto(`${servers.site.url}/assets/stylesheet.css`)
      await blank.evaluate(laterRelease)
      await blank.close()
      const page = await device.open()
      const shown = await problem(page)
      check.ok('the page says the database is unavailable', shown !== null && shown.message.includes('VersionError'), JSON.stringify(shown))
      await dismissProblem(page)
      await startGame(page)
      const stored = await storage(page)
      check.equal('the later release\'s database version', stored.database.version, 7)
      check.ok('the room is in localStorage', stored.localRoomKeys.includes('game_state'))
    },
  },
]

// ── Running ──

const main = async () => {
  const servers = await startServers({ staticPort: 8395, relayPort: 8396, mailboxPort: 8397, journal: () => {} })
  const browser = await chromium.launch(launchOptions)
  const chosen = scenarios.filter(scenario => args.only === undefined || scenario.name === args.only)
  const results = []
  try {
    for (const scenario of chosen) {
      const check = checker()
      try {
        await scenario.run({ browser, servers, check })
      } catch (error) {
        check.failures.push(`stopped: ${error.message.split('\n').slice(0, args.trace === undefined ? 1 : 12).join(' | ')}`)
      }
      // A tab left open would hand its game to the next scenario's tabs.
      await Promise.all(openDevices.splice(0).map(context => context.close().catch(() => {})))
      const passed = check.failures.length === 0
      console.log(`${passed ? 'PASS' : 'FAIL'} ${scenario.name}: ${scenario.about}`)
      check.failures.forEach(failure => console.log(`     ${failure}`))
      results.push(passed)
    }
    const failed = results.filter(passed => !passed).length
    console.log(failed === 0 ? `All ${results.length} storage scenarios passed` : `${failed} of ${results.length} storage scenarios failed`)
    process.exitCode = failed === 0 ? 0 : 1
  } finally {
    await browser.close()
    servers.close()
  }
}

await main()
