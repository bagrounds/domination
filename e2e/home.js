// The home screen in real browsers: a host starts a game from Home and
// invites a guest, both find the game again at Home, each of a device's games
// keeps its own seat, and links, the Back button and a stalled relay all lead
// where they should.
//
// Each device is its own browser profile, so its own localStorage and game
// database; devices talk through the local relay and room mailbox.
//
// usage: node home.js [--only <scenario name>]   (after `npm run bundle` at the root)
import { chromium } from 'playwright-core'
import { createServer } from 'node:net'
import { startServers } from './servers.js'

const args = Object.fromEntries(process.argv.slice(2).reduce((pairs, arg, i, all) =>
  arg.startsWith('--') ? [...pairs, [arg.slice(2), all[i + 1]]] : pairs, []))
const chrome = process.env.CHROME ?? '/usr/bin/google-chrome'

const phone = { viewport: { width: 360, height: 640 }, hasTouch: true, isMobile: true }
const desktop = { viewport: { width: 1280, height: 800 } }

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

// Settings a device starts with, set before the app first loads.
const seedStorage = entries => {
  if (location.protocol !== 'http:') return
  Object.entries(entries).forEach(([key, value]) => {
    if (localStorage.getItem(key) === null) localStorage.setItem(key, value)
  })
}

// What Home shows: each room it lists, top to bottom, and its notices.
const readHome = () => {
  const text = (row, part) => row.querySelector(`.home-game-${part}`).textContent
  return {
    rooms: [...document.querySelectorAll('.home-game')].map(row => ({
      name: text(row, 'name'),
      status: text(row, 'status'),
      detail: text(row, 'detail'),
      yourTurn: row.classList.contains('your-turn'),
    })),
    notices: [...document.querySelectorAll('.home-notice')].map(notice => notice.textContent),
    text: document.querySelector('.home-content').textContent,
  }
}

// Whether a tap at the centre of the last element of its kind lands on it.
const tappable = selector => {
  const elements = document.querySelectorAll(selector)
  const element = elements[elements.length - 1]
  const box = element.getBoundingClientRect()
  const hit = document.elementFromPoint(box.left + box.width / 2, box.top + box.height / 2)
  return hit !== null && (hit === element || element.contains(hit))
}

// Whether that element is on screen whole.
const onScreen = selector => {
  const elements = document.querySelectorAll(selector)
  const box = elements[elements.length - 1].getBoundingClientRect()
  return box.top >= 0 && box.bottom <= innerHeight && box.left >= 0 && box.right <= innerWidth
}

const deleteRecord = key => new Promise((resolve, reject) => {
  const opening = indexedDB.open('domination')
  opening.onerror = () => reject(opening.error)
  opening.onsuccess = () => {
    const database = opening.result
    const deleting = database.transaction('entries', 'readwrite')
    deleting.objectStore('entries').delete(key)
    deleting.onerror = () => reject(deleting.error)
    deleting.oncomplete = () => {
      database.close()
      resolve()
    }
  }
})

// Makes the game database never answer, as long as the tab's session says so.
const silentDatabaseWhenAsked = () => {
  if (sessionStorage.getItem('database-silent') !== null) {
    Object.defineProperty(window, 'indexedDB', {
      get: () => ({ open: () => ({}), databases: () => Promise.resolve([]) }),
      configurable: true,
    })
  }
}

// ── A device: one browser profile ──

const openDevices = []

const makeDevice = async (browser, servers, { screen = phone, settings = {}, relay = null, before = [] } = {}) => {
  const context = await browser.newContext(screen)
  openDevices.push(context)
  await context.addInitScript(seedStorage, {
    'server-url': JSON.stringify(relay ?? servers.relay.url(`home${openDevices.length}`)),
    'mailbox-url': JSON.stringify(servers.mailbox.url),
    ...settings,
  })
  for (const script of before) await context.addInitScript(script)
  const open = async (fragment = '') => {
    const page = await context.newPage()
    page.loads = 0
    page.starts = 0
    page.problems = []
    page.on('load', () => { page.loads += 1 })
    page.on('console', message => { if (message.text().includes('Initialize completed')) page.starts += 1 })
    page.on('pageerror', error => page.problems.push(String(error)))
    await page.goto('about:blank')
    await restarting(page, () => page.goto(`${servers.site.url}/assets/index.html${fragment}`))
    return page
  }
  return { context, open }
}

// Does what loads the page anew, as going from one room to another does,
// and waits for the app to have started again.
const restarting = async (page, action) => {
  const starts = page.starts
  await action()
  await until('the app to start', () => page.starts > starts, 20_000)
}

const base = servers => `${servers.site.url}/assets/index.html`

// Waits for Home with its games read, and tells what it shows.
const home = async page => {
  await page.waitForSelector('.home-screen')
  await page.waitForFunction(() => !document.querySelector('.home-content').textContent.includes('Looking for your games'))
  return page.evaluate(readHome)
}

// Home and the global room are one page; any other room is left by a page load.
const goHome = async page => {
  const leave = () => page.click('.home-button')
  await (page.url().includes('#room=') ? restarting(page, leave) : leave())
  return home(page)
}

const roomRow = (page, name) => page.locator('.home-game', { has: page.locator(`.home-game-name:text-is("${name}")`) })

// Follows a game room's row on Home into the room.
const enter = (page, name) => restarting(page, () => roomRow(page, name).locator('.home-game-link').click())

const listed = (shown, name) => shown.rooms.find(room => room.name === name)

const gameShown = page => page.waitForSelector('.next-phase')

const playerShown = page => page.textContent('.player-name')

const myTurn = page => page.evaluate(() =>
  /^Complete/.test(document.querySelector('.next-phase')?.textContent ?? ''))

// Completes phases until the turn has passed to another player.
const playTurn = async page => {
  await until('this device\'s turn', () => myTurn(page))
  for (let tries = 0; tries < 20 && await myTurn(page); tries++) {
    await page.click('button.next-phase')
    await sleep(150)
  }
  if (await myTurn(page)) throw new Error('the turn did not pass')
}

const inMailbox = page => until('the game to reach the room mailbox', async () =>
  (await page.textContent('.mailbox-status')).includes('✓'))

// Sets one of game setup's counts, which start from what the device chose last.
const setCount = async (page, label, target) => {
  const control = page.locator('.container', { has: page.locator(`label:text-is("${label}")`) })
  const shown = async () => Number(await control.locator('input').inputValue())
  for (let tries = 0; tries < 20 && await shown() !== target; tries++) {
    await control.locator(`button:text-is("${await shown() < target ? '+' : '-'}")`).click()
  }
}

// Waits for a game of so many players to be shown, with game setup closed.
const gameOf = (page, players) => until(`a game of ${players} to be shown`, async () =>
  !await page.isVisible('[role=tablist]')
    && await page.$$eval('.stats-container .stats', all => all.length) === players)

// Starts a game from a room's setup, which a room without a game opens with.
const startGame = async (page, { players = 1, seat = 1 } = {}) => {
  await page.waitForSelector('button.new-game-button')
  await setCount(page, 'Players: ', players)
  await setCount(page, 'Player #: ', seat)
  await page.click('button.new-game-button')
  await gameOf(page, players)
}

// Moves to another seat of the game shown, as a guest does who arrived
// after it began: game setup offers the seats of the game it would start.
const takeSeat = async (page, { players, seat }) => {
  await page.click('.settings-button')
  await setCount(page, 'Players: ', players)
  await setCount(page, 'Player #: ', seat)
  await page.click('button.load-game-button')
  await until(`the game to be shown from seat ${seat}`, async () => await playerShown(page) === `Player ${seat}`)
}

// Starts a room from Home; tells its invite link and its name on Home.
const newRoom = async page => {
  await restarting(page, () => page.click('.home-new-game'))
  await page.waitForSelector('.invite-link')
  const invite = await page.inputValue('.invite-link')
  return { invite, name: `Room ${(/#room=([0-9a-z]{8})$/.exec(invite) ?? [])[1]}` }
}

// The same, with a game started in it.
const newGame = async (page, setup) => {
  const room = await newRoom(page)
  await startGame(page, setup)
  return room
}

const join = async (page, invitation) => {
  await page.fill('.home-join input', invitation)
  await page.click('.home-join button')
}

// A relay that takes connections and never answers them.
const startSilentRelay = port => new Promise(resolve => {
  const sockets = new Set()
  const server = createServer(socket => {
    sockets.add(socket)
    socket.on('error', () => {})
  })
  server.listen(port, '127.0.0.1', () => resolve({
    url: `ws://localhost:${port}`,
    connections: () => sockets.size,
    close: () => {
      sockets.forEach(socket => socket.destroy())
      server.close()
    },
  }))
})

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

// ── Scenarios ──

const told = ({ name, status, yourTurn }) => ({ name, status, yourTurn })

const globalRoom = 'Everyone\'s game'

const scenarios = [
  {
    name: 'first visit',
    about: 'the bare address shows Home: no board, no chat, no games yet, and the global room',
    run: async ({ browser, servers, check }) => {
      const device = await makeDevice(browser, servers)
      const page = await device.open()
      const shown = await home(page)
      check.equal('rooms listed', shown.rooms.map(told), [{ name: globalRoom, status: 'No game yet', yourTurn: false }])
      check.ok('Home says there are no games yet', shown.text.includes('No games on this device yet.'))
      check.equal('notices', shown.notices, [])
      for (const hidden of ['.domination', '.chat', '.connections', '.home-button']) {
        check.ok(`${hidden} isn't shown at Home`, !await page.isVisible(hidden))
      }
      check.ok('Settings can be opened from Home', await page.isVisible('.settings-button'))
      check.equal('headings', await page.$$eval('.home-screen h1, .home-screen h2', all => all.map(h => h.textContent)),
        ['Domination', 'Your games', 'Global room'])
      check.equal('page errors', page.problems, [])
    },
  },
  {
    name: 'host and guest',
    about: 'a host starts a game from Home and invites a guest; each finds the game at Home, as their device last saw it',
    run: async ({ browser, servers, check }) => {
      const host = await makeDevice(browser, servers)
      const guest = await makeDevice(browser, servers)
      await host.context.grantPermissions(['clipboard-read', 'clipboard-write'], { origin: servers.site.url })

      const hostPage = await host.open()
      await home(hostPage)
      const { invite, name } = await newRoom(hostPage)
      check.ok('New game opens a new room', invite.startsWith(`${base(servers)}#room=`) && hostPage.url() === invite, invite)
      check.ok('the room opens at its setup, with its invite link', await hostPage.isVisible('button.new-game-button'))

      await hostPage.click('.back-button')
      check.equal('a room without a game yet is on Home', (await goHome(hostPage)).rooms.map(told),
        [ { name, status: 'No game yet', yourTurn: false }, { name: globalRoom, status: 'No game yet', yourTurn: false } ])
      await enter(hostPage, name)
      await startGame(hostPage, { players: 2 })
      await inMailbox(hostPage)
      check.equal('the host plays as', await playerShown(hostPage), 'Player 1')

      const hostHome = await goHome(hostPage)
      check.equal('the host\'s Home', hostHome.rooms.map(told),
        [ { name, status: 'Your turn', yourTurn: true }, { name: globalRoom, status: 'No game yet', yourTurn: false } ])
      check.ok('the game\'s row tells the host\'s seat and when the game was saved',
        /^Player 1 of 2 · (just now|1 minute ago)$/.test(listed(hostHome, name).detail), listed(hostHome, name).detail)
      check.ok('Home says its games are as last seen', hostHome.text.includes('Each as this device last saw it.'))
      await roomRow(hostPage, name).locator('button').click()
      await until('the copy to be acknowledged', async () =>
        await roomRow(hostPage, name).locator('button').textContent() === 'Link copied')
      check.equal('the link copied from Home', await hostPage.evaluate(() => navigator.clipboard.readText()), invite)

      const guestPage = await guest.open()
      await home(guestPage)
      await restarting(guestPage, () => join(guestPage, `  ${invite}\n`))
      await gameOf(guestPage, 2)
      check.equal('the guest is in the room', guestPage.url(), invite)
      check.equal('the guest arrives in the seat chosen last, as before', await playerShown(guestPage), 'Player 1')
      await takeSeat(guestPage, { players: 2, seat: 2 })
      await inMailbox(guestPage)
      const guestHome = await goHome(guestPage)
      check.equal('the guest\'s Home', guestHome.rooms.map(told),
        [ { name, status: 'Waiting for Player 1', yourTurn: false }, { name: globalRoom, status: 'No game yet', yourTurn: false } ])
      check.ok('the game\'s row tells the guest\'s seat', listed(guestHome, name).detail.startsWith('Player 2 of 2 · '), listed(guestHome, name).detail)

      await enter(hostPage, name)
      await gameOf(hostPage, 2)
      check.equal('the host is back in the room', hostPage.url(), invite)
      await playTurn(hostPage)
      await inMailbox(hostPage)
      check.equal('the host\'s Home after playing', told(listed(await goHome(hostPage), name)),
        { name, status: 'Waiting for Player 2', yourTurn: false })

      await restarting(guestPage, () => guestPage.reload())
      check.equal('the guest\'s Home, before the guest\'s device has seen the play',
        listed(await home(guestPage), name).status, 'Waiting for Player 1')
      await enter(guestPage, name)
      await until('the guest to catch up', () => myTurn(guestPage))
      await sleep(300)
      check.equal('the guest\'s Home, once it has', told(listed(await goHome(guestPage), name)),
        { name, status: 'Your turn', yourTurn: true })
      check.equal('page errors', [...hostPage.problems, ...guestPage.problems], [])
    },
  },
  {
    name: 'a seat in each room',
    about: 'each of a device\'s games keeps its own seat, and Home lists the games waiting for the device first',
    run: async ({ browser, servers, check }) => {
      const device = await makeDevice(browser, servers)
      const page = await device.open()
      await home(page)
      const first = await newGame(page, { players: 2 })
      await goHome(page)
      const second = await newGame(page, { players: 3, seat: 2 })
      check.equal('the second game is played as', await playerShown(page), 'Player 2')
      const shown = await goHome(page)
      check.equal('Home, with the game that waits for this device first',
        shown.rooms.map(({ name, status, detail }) => ({ name, status, seat: detail.split(' · ')[0] })),
        [ { name: first.name, status: 'Your turn', seat: 'Player 1 of 2' }
        , { name: second.name, status: 'Waiting for Player 1', seat: 'Player 2 of 3' }
        , { name: globalRoom, status: 'No game yet', seat: '' }
        ])

      await enter(page, first.name)
      await gameOf(page, 2)
      check.equal('the first game is still played as', await playerShown(page), 'Player 1')
      await goHome(page)
      await enter(page, second.name)
      await gameOf(page, 3)
      check.equal('the second game is still played as', await playerShown(page), 'Player 2')

      await goHome(page)
      await newRoom(page)
      check.ok('a new room starts from the seat chosen last',
        (await page.textContent('button.new-game-button')).includes('3 Player Game as Player 2'),
        await page.textContent('button.new-game-button'))
      check.equal('page errors', page.problems, [])
    },
  },
  {
    name: 'a game saved before rooms kept seats',
    about: 'a room with no seat of its own is played from the seat its saved game was shown from, whatever seat was chosen last',
    run: async ({ browser, servers, check }) => {
      const device = await makeDevice(browser, servers)
      const page = await device.open()
      await home(page)
      const room = await newGame(page, { players: 2, seat: 2 })
      const code = room.name.replace('Room ', '')
      await inMailbox(page)
      await goHome(page)
      await page.evaluate(deleteRecord, `room/${code}/seat`)
      await page.evaluate(() => localStorage.setItem('player_index', '0'))
      await restarting(page, () => page.reload())
      check.equal('Home tells the seat of the saved game', listed(await home(page), room.name).detail.split(' · ')[0], 'Player 2 of 2')
      await enter(page, room.name)
      await gameOf(page, 2)
      check.equal('the game is played as', await playerShown(page), 'Player 2')
      check.equal('page errors', page.problems, [])
    },
  },
  {
    name: 'links and the Back button',
    about: 'Home and the global room\'s game are one page; other rooms are a page load away; Back and Forward retrace them',
    run: async ({ browser, servers, check }) => {
      const device = await makeDevice(browser, servers, { screen: desktop })
      const page = await device.open('#global')
      await gameShown(page)
      check.ok('the global room\'s game has a way Home', await page.isVisible('.home-button'))
      const loads = page.loads
      await goHome(page)
      check.equal('the address at Home', page.url(), `${base(servers)}#`)
      await roomRow(page, globalRoom).locator('.home-game-link').click()
      await gameShown(page)
      check.equal('the global room\'s address', page.url(), `${base(servers)}#global`)
      await goHome(page)
      await page.click('.settings-button')
      await startGame(page, { players: 2 })
      check.equal('a game started from Home\'s settings is shown, in the global room', page.url(), `${base(servers)}#global`)
      check.equal('the global room on Home', told(listed(await goHome(page), globalRoom)),
        { name: globalRoom, status: 'Your turn', yourTurn: true })
      check.equal('page loads between Home and the global room', page.loads - loads, 0)

      const room = await newGame(page, { players: 2 })
      await goHome(page)
      await restarting(page, () => page.goBack())
      await gameOf(page, 2)
      check.equal('Back from Home leads into the room left', page.url(), room.invite)
      await restarting(page, () => page.goForward())
      await home(page)
      check.equal('Forward leads Home again', page.url(), `${base(servers)}#`)
      await restarting(page, () => page.reload())
      check.equal('rooms on Home after a reload', (await home(page)).rooms.map(({ name }) => name), [room.name, globalRoom])

      await restarting(page, () => page.goto(room.invite.replace(/[0-9a-z]{8}$/, code => code.toUpperCase())))
      await gameOf(page, 2)
      check.ok('a link in capitals leads into the same room', await playerShown(page) === 'Player 1')
      check.equal('rooms on Home after it', (await goHome(page)).rooms.map(({ name }) => name), [room.name, globalRoom])
      check.equal('page errors', page.problems, [])
    },
  },
  {
    name: 'invitations',
    about: 'a link that leads nowhere shows Home and says so; a room code alone joins its room; what is neither is refused in place',
    run: async ({ browser, servers, check }) => {
      const device = await makeDevice(browser, servers)
      const page = await device.open('#room=<script>')
      const shown = await home(page)
      check.equal('notices for a link that leads nowhere, as the address bar spells it',
        shown.notices, ['That link (#room=%3Cscript%3E) doesn\'t lead to a game.'])
      check.equal('rooms listed', shown.rooms.map(room => room.name), [globalRoom])

      await join(page, 'not a link!')
      await page.waitForSelector('.home-notice[role=alert]')
      check.equal('a refused invitation', await page.textContent('.home-notice[role=alert]'), 'That isn\'t an invite link or a room code.')
      check.ok('the page stays at Home', await page.isVisible('.home-screen'))
      await page.fill('.home-join input', 'Tuesday7')
      check.ok('the refusal goes once the invitation changes', !await page.isVisible('.home-notice[role=alert]'))
      await restarting(page, () => page.press('.home-join input', 'Enter'))
      await page.waitForSelector('button.new-game-button')
      check.equal('a room code alone joins its room', page.url(), `${base(servers)}#room=tuesday7`)
      await page.click('.back-button')
      const after = await goHome(page)
      check.equal('the room joined is on Home', after.rooms.map(room => room.name), ['Room tuesday7', globalRoom])
      check.equal('notices after leaving the link behind', after.notices, [])
      check.equal('page errors', page.problems, [])
    },
  },
  {
    name: 'the global room from Home',
    about: 'Home tells how the global room\'s game stands as it changes, without being asked',
    run: async ({ browser, servers, check }) => {
      const watcher = await makeDevice(browser, servers, { settings: { player_index: '1', player_count: '2' } })
      const starter = await makeDevice(browser, servers)
      const watching = await watcher.open()
      const loads = watching.loads
      check.equal('the global room before a game', listed(await home(watching), globalRoom).status, 'No game yet')
      const starting = await starter.open('#global')
      await starting.click('.settings-button')
      await startGame(starting, { players: 2 })
      const globalStatus = async () => listed(await watching.evaluate(readHome), globalRoom).status
      await until('Home to tell of the game', async () => await globalStatus() === 'Waiting for Player 1')
      await playTurn(starting)
      await until('Home to tell of the turn', async () => await globalStatus() === 'Your turn')
      check.equal('the game\'s row tells the watcher\'s seat', listed(await watching.evaluate(readHome), globalRoom).detail, 'Player 2 of 2')
      check.equal('page loads at Home meanwhile', watching.loads - loads, 0)
      check.equal('page errors', [...watching.problems, ...starting.problems], [])
    },
  },
  {
    name: 'a relay that doesn\'t answer',
    about: 'while the relay keeps its connection waiting, Home lists its games, its links lead where they say, and a game can be started and played',
    run: async ({ browser, servers, check }) => {
      const relay = await startSilentRelay(8408)
      try {
        const device = await makeDevice(browser, servers, { relay: relay.url })
        const page = await device.open()
        const shown = await home(page)
        check.ok('the page is waiting for the relay', relay.connections() > 0)
        check.equal('rooms listed', shown.rooms.map(room => room.name), [globalRoom])
        await restarting(page, () => join(page, 'quiet1'))
        await page.waitForSelector('button.new-game-button')
        check.equal('the address after joining a room', page.url(), `${base(servers)}#room=quiet1`)
        await startGame(page, { players: 2 })
        await playTurn(page)
        await inMailbox(page)
        check.equal('rooms on Home after starting a game there and playing a turn',
          (await goHome(page)).rooms.map(({ name, status }) => ({ name, status })),
          [ { name: 'Room quiet1', status: 'Waiting for Player 2' }, { name: globalRoom, status: 'No game yet' } ])
        check.equal('page errors', page.problems, [])
      } finally {
        relay.close()
      }
    },
  },
  {
    name: 'many games on a small phone',
    about: 'with more games than fit the screen, the list scrolls under a title and settings button that stay put, down to its last room',
    run: async ({ browser, servers, check }) => {
      const rooms = Object.fromEntries(Array.from({ length: 14 }, (_, n) => [`room/table${n}/seat`, '0']))
      const device = await makeDevice(browser, servers, { settings: rooms })
      const page = await device.open()
      const shown = await home(page)
      check.equal('rooms listed', shown.rooms.length, 15)
      check.ok('the last room starts off screen', !await page.evaluate(onScreen, '.home-game-link'))
      const cdp = await device.context.newCDPSession(page)
      const scrolled = () => page.evaluate(() => document.querySelector('.home-content').scrollTop)
      for (let tries = 0, before = -1; tries < 40 && await scrolled() !== before; tries++) {
        before = await scrolled()
        await cdp.send('Input.dispatchTouchEvent', { type: 'touchStart', touchPoints: [{ x: 180, y: 500 }] })
        for (const y of [440, 380, 320, 260, 200]) {
          await cdp.send('Input.dispatchTouchEvent', { type: 'touchMove', touchPoints: [{ x: 180, y }] })
        }
        await cdp.send('Input.dispatchTouchEvent', { type: 'touchEnd', touchPoints: [] })
        await sleep(200)
      }
      for (const [what, selector] of [['the last room', '.home-game-link'], ['the title', '.home-screen > .title'], ['the settings button', '.settings-button']]) {
        check.ok(`${what} is on screen after scrolling to the end`, await page.evaluate(onScreen, selector))
        check.ok(`${what} can be tapped there`, await page.evaluate(tappable, selector))
      }
      await page.screenshot({ path: 'runs/home-many-games.png' })
      check.equal('page errors', page.problems, [])
    },
  },
  {
    name: 'no game database',
    about: 'when the database that holds this browser\'s rooms doesn\'t open, Home says its games couldn\'t be read, and not that there are none',
    run: async ({ browser, servers, check }) => {
      const device = await makeDevice(browser, servers, { before: [silentDatabaseWhenAsked] })
      const page = await device.open()
      await home(page)
      const room = await newGame(page)
      await goHome(page)
      await page.evaluate(() => sessionStorage.setItem('database-silent', 'yes'))
      await restarting(page, () => page.reload())
      await page.click('#problem-dialog .problem-close')
      const shown = await home(page)
      check.ok('Home says why its games can\'t be read',
        shown.notices.length === 1 && /^Couldn't read the games saved on this device \(TimeoutError: .*\)\.$/.test(shown.notices[0]),
        JSON.stringify(shown.notices))
      check.ok('Home doesn\'t say there are no games', !shown.text.includes('No games on this device yet.'))
      await page.evaluate(() => sessionStorage.removeItem('database-silent'))
      await restarting(page, () => page.reload())
      check.equal('rooms on Home once the database opens', (await home(page)).rooms.map(({ name }) => name), [room.name, globalRoom])
    },
  },
  {
    name: 'screens',
    about: 'Home and the way Home fit a small phone, a phone on its side and a desktop',
    run: async ({ browser, servers, check }) => {
      const screens = [
        { name: 'phone', screen: phone },
        { name: 'landscape', screen: { viewport: { width: 844, height: 390 }, hasTouch: true, isMobile: true } },
        { name: 'desktop', screen: desktop },
      ]
      for (const { name, screen } of screens) {
        const device = await makeDevice(browser, servers, { screen })
        const page = await device.open()
        await home(page)
        const room = await newGame(page, { players: 2 })
        const titleBar = await page.evaluate(() => {
          const box = selector => document.querySelector(selector).getBoundingClientRect()
          const [homeButton, bar, settings] = ['.home-button', '.title-bar', '.settings-button'].map(box)
          const { scrollWidth, clientWidth } = document.querySelector('.title-bar')
          return { underHome: homeButton.right > bar.left, underSettings: bar.right > settings.left, cut: scrollWidth > clientWidth }
        })
        check.equal(`${name}: the title bar between the buttons`, titleBar, { underHome: false, underSettings: false, cut: false })
        await until(`${name}: game setup to fold away from over the way Home`, () => page.evaluate(tappable, '.home-button'))
        await page.screenshot({ path: `runs/home-${name}-game.png` })
        check.equal(`${name}: rooms on Home`, (await goHome(page)).rooms.map(({ name }) => name), [room.name, globalRoom])
        for (const control of ['.home-new-game', '.home-join button', '.settings-button', '.home-screen > .title']) {
          check.ok(`${name}: ${control} is on screen`, await page.evaluate(onScreen, control))
          check.ok(`${name}: ${control} can be tapped`, await page.evaluate(tappable, control))
        }
        check.ok(`${name}: the game's row can be tapped`, await roomRow(page, room.name).locator('.home-game-link').evaluate(link => {
          const box = link.getBoundingClientRect()
          const hit = document.elementFromPoint(box.left + box.width / 2, box.top + box.height / 2)
          return hit !== null && link.contains(hit)
        }))
        check.ok(`${name}: nothing spills past the screen's width`, await page.evaluate(() => {
          const { scrollWidth, clientWidth } = document.querySelector('.home-content')
          return scrollWidth <= clientWidth
        }))
        await page.screenshot({ path: `runs/home-${name}.png` })
        check.equal(`${name}: page errors`, page.problems, [])
      }
    },
  },
]

// ── Running ──

const main = async () => {
  const servers = await startServers({ staticPort: 8405, relayPort: 8406, mailboxPort: 8407, journal: () => {} })
  const browser = await chromium.launch({ executablePath: chrome, args: ['--no-sandbox', '--headless=new'] })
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
    console.log(failed === 0 ? `All ${results.length} home scenarios passed` : `${failed} of ${results.length} home scenarios failed`)
    process.exitCode = failed === 0 ? 0 : 1
  } finally {
    await browser.close()
    servers.close()
  }
}

await main()
