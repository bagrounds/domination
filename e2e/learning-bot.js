// The Learning Bot in a real browser: it plays whole games, learns once from
// each game the page followed from start to finish, says so when the game
// ends, keeps what it learned across a reload, takes a game in progress up
// again after a reload, and forgets what it learned when asked. The Learning
// tab shows what each game changed and keeps as many lessons as it is told
// to, and a model an older version left in localStorage moves into the game
// database. The numbers that govern the bot can be typed there, restored,
// copied and imported.
//
// One device plays against one Learning Bot. The game ends with the last
// Estate: the device buys one every few turns, and on every turn of a game
// that drags on, so each game ends whatever the bot has learned to do. Most
// games use three cards (Copper, Estate, Curse) to be over quickly; the last
// ones add action cards that give the bot cards to play and choices to make,
// none of them an attack the device would have to answer. For those the
// device holds a saved bot whose plays are all equally likely, since the bot
// as it starts out buys the Estates before it buys an action card. Whether
// games changed the bot's weights is checked there too: the quick games can
// all end with the same score, and a game that went as usual changes nothing.
// Bots play without delay.
//
// usage: node learning-bot.js   (after `npm run bundle` at the root)
import { chromium } from 'playwright-core'
import { startServers } from './servers.js'

const chrome = process.env.CHROME ?? '/usr/bin/google-chrome'

const quickKingdom = ['Copper', 'Estate', 'Curse']

const actionKingdom =
  [ ...quickKingdom, 'Silver', 'Village', 'Smithy', 'Chapel', 'Cellar', 'Steward', 'Pawn', 'Workshop', 'Remodel' ]

const seedStorage = entries =>
  Object.entries(entries).forEach(([key, value]) => localStorage.setItem(key, value))

const openSettings = async (page, tab) => {
  if (!await page.isVisible('[role=tablist]')) await page.click('.settings-button')
  await page.click(`[role=tab]:text-is("${tab}")`)
}

const closeSettings = async page => {
  if (await page.isVisible('[role=tablist]')) await page.click('.back-button')
}

const gamesLearned = async page => {
  await openSettings(page, 'Bots')
  const status = await page.textContent('.learning-status')
  await closeSettings(page)
  return Number(status.replace(/\D+/g, ''))
}

// What the game database's learning store holds, by key: null when there is
// no record.
const learningRecords = page => page.evaluate(() => new Promise((resolve, reject) => {
  const opening = indexedDB.open('domination')
  opening.onerror = () => reject(opening.error)
  opening.onsuccess = () => {
    const database = opening.result
    const reading = database.transaction('learning').objectStore('learning').getAll()
    reading.onerror = () => reject(reading.error)
    reading.onsuccess = () => {
      database.close()
      resolve(Object.fromEntries(reading.result.map(({ key, value }) => [key, JSON.parse(value)])))
    }
  }
}))

const savedModel = async page => (await learningRecords(page)).model ?? null

const keptLessons = async page =>
  Object.keys(await learningRecords(page)).filter(key => key.startsWith('lesson/')).length

// The weights that differ between two saved models by at least `least`.
const weightChanges = (before, after, least) =>
  [...new Set([...Object.keys(before.weights), ...Object.keys(after.weights)])]
    .map(name => ({ name, before: before.weights[name] ?? 0, after: after.weights[name] ?? 0 }))
    .filter(change => change.before !== change.after && Math.abs(change.after - change.before) >= least)
    .sort((a, b) => a.name.localeCompare(b.name))

// The changes the Learning tab lists for the lesson it shows, the smaller
// ones included.
const listedChanges = async page => {
  await openSettings(page, 'Learning')
  const changes = await page.$$eval('.learning-lesson .learning-change', rows => rows.map(row =>
    ({ name: row.dataset.feature, before: Number(row.dataset.before), after: Number(row.dataset.after) })))
  await closeSettings(page)
  return changes.sort((a, b) => a.name.localeCompare(b.name))
}

const lessonText = async page => {
  await openSettings(page, 'Learning')
  const text = await page.textContent('.learning-lesson')
  await closeSettings(page)
  return text
}

const lessonLinks = async page => {
  await openSettings(page, 'Learning')
  const count = await page.locator('.learning-lesson-link').count()
  await closeSettings(page)
  return count
}

const typeSetting = async (page, name, text) => {
  await openSettings(page, 'Learning')
  const field = page.locator(`[data-setting="${name}"]`)
  await field.fill(text)
  await field.blur()
  await page.waitForTimeout(200)
}

const typedValue = async (page, name) => {
  await openSettings(page, 'Learning')
  const value = await page.inputValue(`[data-setting="${name}"]`)
  await closeSettings(page)
  return value
}

const latestLesson = async page =>
  Object.entries(await learningRecords(page))
    .filter(([key]) => key.startsWith('lesson/'))
    .map(([, lesson]) => lesson)
    .reduce((latest, lesson) => lesson.serial > latest.serial ? lesson : latest)

const defaultTuning =
  { temperature: 1, learningRate: 6, averagingRate: 0.1, advantageLimit: 1.5, stepLimit: 1, weightLimit: 8, scoreScale: 30, outcomeShare: 0.5 }

// Equal whatever order their fields were written in.
const same = (a, b) => {
  const sorted = value => JSON.stringify(value, (_, held) =>
    held !== null && typeof held === 'object' && !Array.isArray(held)
      ? Object.fromEntries(Object.entries(held).sort(([x], [y]) => x < y ? -1 : 1))
      : held)
  return sorted(a) === sorted(b)
}

const importText = async (page, text) => {
  await openSettings(page, 'Learning')
  await page.fill('.learning-pasted', text)
  await page.click('.learning-transfer button:text-is("Import")')
  await page.waitForTimeout(200)
}

// What the game-over screen says about the bot's learning; '' when nothing.
const gameOverReport = async page =>
  await page.isVisible('.learning-report') ? page.textContent('.learning-report') : ''

// What the room keeps of the bot's game in progress, read straight from
// IndexedDB: null when there is no record.
const checkpoint = page => page.evaluate(() => new Promise((resolve, reject) => {
  const opening = indexedDB.open('domination')
  opening.onerror = () => reject(opening.error)
  opening.onsuccess = () => {
    const database = opening.result
    const reading = database.transaction('entries').objectStore('entries').get('learning_checkpoint')
    reading.onerror = () => reject(reading.error)
    reading.onsuccess = () => {
      database.close()
      resolve(reading.result === undefined ? null : JSON.parse(reading.result.value))
    }
  }
}))

const forgetCheckpoint = page => page.evaluate(() => new Promise((resolve, reject) => {
  const opening = indexedDB.open('domination')
  opening.onerror = () => reject(opening.error)
  opening.onsuccess = () => {
    const database = opening.result
    const deleting = database.transaction('entries', 'readwrite')
    deleting.objectStore('entries').delete('learning_checkpoint')
    deleting.onerror = () => reject(deleting.error)
    deleting.oncomplete = () => {
      database.close()
      resolve()
    }
  }
}))

const gameLog = page => page.evaluate(() => document.body.textContent)

const chooseKingdom = async (page, cards) => {
  await openSettings(page, 'Kingdom')
  await page.click('button:text-is("Select None")')
  for (const card of cards) await page.click(`.kingdom button[aria-label="${card}"]`)
}

// A saved bot that has yet to prefer any play, one game into its learning.
const impartialBot = { schema: 2, weights: {}, averageReward: 0, rewardDeviation: 0.5, gamesLearned: 1 }

// The weights for one kind of decision that differ between two models.
const changedWeights = (decision, before, after) =>
  Object.keys(after.weights).filter(name =>
    name.startsWith(`${decision}.`) && after.weights[name] !== before.weights[name])

const seatLearningBot = async page => {
  await openSettings(page, 'Bots')
  await page.click('.add-bot-button:text-is("+ Learning Bot")')
}

const startGame = async page => {
  await openSettings(page, 'Game')
  await page.click('button.new-game-button')
  await page.waitForSelector('.next-phase')
}

const gameIsOver = page => page.isVisible('.game-over')

const myTurn = page => page.evaluate(() =>
  /^Complete/.test(document.querySelector('.next-phase')?.textContent ?? ''))

const estate = '.supply button[aria-label="Estate"]'

const buysEstate = turn => turn % 5 === 0 || turn > 60

// Takes this device's turn whenever it comes, `turns` times or until the
// game is over, whichever is first. A refused purchase leaves the turn to be
// taken again.
const takeTurns = async (page, turns) => {
  let taken = 0
  for (let polls = 0; polls < 6000 && taken < turns && !await gameIsOver(page); polls++) {
    if (await myTurn(page)) {
      taken++
      await page.click(buysEstate(taken) && await page.isVisible(estate) ? estate : '.next-phase')
    }
    await page.waitForTimeout(20)
  }
  return taken
}

// Waits for this device's turn, when nothing is left to save.
const awaitMyTurn = async page => {
  await page.waitForFunction(() =>
    /^Complete/.test(document.querySelector('.next-phase')?.textContent ?? ''))
  await page.waitForTimeout(300)
}

const reload = async page => {
  await page.reload()
  await page.waitForSelector('.next-phase')
}

const finishGame = async page => {
  await takeTurns(page, Infinity)
  if (!await gameIsOver(page)) throw new Error('the game did not end')
}

const playGame = async page => {
  await startGame(page)
  await finishGame(page)
}

const main = async () => {
  const servers = await startServers({ staticPort: 8105, relayPort: 8106, mailboxPort: 8107, journal: () => {} })
  const browser = await chromium.launch({ executablePath: chrome, args: ['--no-sandbox', '--headless=new'] })
  const results = []
  const check = (name, passed, detail = '') => {
    console.log(`${passed ? 'PASS' : 'FAIL'} ${name}${detail === '' ? '' : `: ${detail}`}`)
    results.push(passed)
  }
  try {
    const context = await browser.newContext({ viewport: { width: 1280, height: 800 } })
    await context.grantPermissions(['clipboard-read', 'clipboard-write'])
    await context.addInitScript(seedStorage, {
      'server-url': JSON.stringify(servers.relay.url('learning')),
      'mailbox-url': JSON.stringify(servers.mailbox.url),
      'bot_delay': '0',
    })
    const page = await context.newPage()
    const problems = []
    page.on('pageerror', error => problems.push(String(error)))
    await page.goto(`${servers.site.url}/assets/index.html#global`)
    await page.waitForSelector('.settings-button')

    check('a new Learning Bot has learned no games', await gamesLearned(page) === 0)

    await chooseKingdom(page, quickKingdom)
    await seatLearningBot(page)
    check('a table seats one Learning Bot at most',
      !await page.isVisible('.add-bot-button:text-is("+ Learning Bot")')
        && await page.isVisible('.add-bot-button:text-is("+ Big Money Bot")'))

    await playGame(page)
    const firstReport = await gameOverReport(page)
    check('the game-over screen says the bot learned from the game',
      /learned from this game/.test(firstReport) && /Games learned on this device: 1\./.test(firstReport), firstReport)
    check('the game log says so too', /The Learning Bot learned from this game\. Games learned on this device: 1\./.test(await gameLog(page)))
    check('a game played to the end is learned', await gamesLearned(page) === 1)
    await openSettings(page, 'Bots')
    const lastGame = await page.textContent('.learning-last-game')
    await closeSettings(page)
    check('Settings tells how the last game went', /Last game: The Learning Bot learned from this game\./.test(lastGame), lastGame)
    const firstLesson = await lessonText(page)
    check('the Learning tab says the first game moved no weight', /first game on this device.*no weight moved/.test(firstLesson), firstLesson.slice(0, 300))
    await page.click('.learning-report-link')
    check('the game-over line leads to the Learning tab', await page.isVisible('.learning-tab .learning-lesson'))
    await closeSettings(page)
    const afterFirst = await savedModel(page)
    check('the model is in the game database, not in localStorage',
      afterFirst?.gamesLearned === 1 && await page.evaluate(() => localStorage.getItem('learning_model')) === null)

    await playGame(page)
    const afterSecond = await savedModel(page)
    const secondChanges = await listedChanges(page)
    check('the lesson lists the differences between the saved model before and after',
      JSON.stringify(secondChanges) === JSON.stringify(weightChanges(afterFirst, afterSecond, 0.001)),
      `${secondChanges.length} listed, ${weightChanges(afterFirst, afterSecond, 0.001).length} differ`)

    await typeSetting(page, 'lessonsKept', '3')
    check('a setting typed is stored', (await learningRecords(page)).settings?.lessonsKept === 3)
    await typeSetting(page, 'decimalPlaces', '11')
    check('a value outside what a setting accepts is refused with the reason',
      /10 or less/.test(await page.textContent('.learning-refusal')) && (await learningRecords(page)).settings?.decimalPlaces === 3)
    await typeSetting(page, 'decimalPlaces', '3')
    await closeSettings(page)

    for (const _ of [3, 4, 5]) await playGame(page)
    const trained = await savedModel(page)
    check('the journal keeps as many lessons as it was told to', await lessonLinks(page) === 3 && await keptLessons(page) === 3,
      `${await lessonLinks(page)} shown, ${await keptLessons(page)} stored`)
    check('every further game is learned once', await gamesLearned(page) === 5)
    check('the game-over screen keeps count', /Games learned on this device: 5\./.test(await gameOverReport(page)))
    check('no weight names a card',
      Object.keys(trained.weights).every(name => !/Copper|Estate/.test(name)),
      Object.keys(trained.weights).slice(0, 5).join(', '))

    await page.reload()
    await page.waitForSelector('.settings-button')
    check('what was learned survives a reload', await gamesLearned(page) === 5)
    check('the kept lessons and the setting survive a reload', await lessonLinks(page) === 3
      && await page.inputValue('[data-setting="lessonsKept"]').catch(() => null) === null
      && (await learningRecords(page)).settings?.lessonsKept === 3)
    check('a finished game shown again after a reload is not learned twice',
      (await savedModel(page)).gamesLearned === 5 && await gameOverReport(page) === '')

    await startGame(page)
    await takeTurns(page, 3)
    await awaitMyTurn(page)
    const inProgress = await checkpoint(page)
    check('the room keeps the bot\'s game in progress', inProgress?.saved?.episode?.followed !== undefined,
      JSON.stringify(inProgress)?.slice(0, 200))
    await reload(page)
    await finishGame(page)
    const resumed = await gameOverReport(page)
    check('a game interrupted by a reload is learned all the same, once',
      await gamesLearned(page) === 6 && /learned from this game/.test(resumed), resumed)
    check('the room keeps nothing once the game is over', (await checkpoint(page))?.saved === null,
      JSON.stringify(await checkpoint(page))?.slice(0, 200))

    await startGame(page)
    for (const _ of [1, 2, 3]) {
      await takeTurns(page, 2)
      await reload(page)
    }
    await finishGame(page)
    check('a game reloaded again and again, whatever the moment, is learned once',
      await gamesLearned(page) === 7, await gameOverReport(page))

    await startGame(page)
    await takeTurns(page, 3)
    await awaitMyTurn(page)
    await page.click('button.undo')
    await page.waitForTimeout(300)
    await reload(page)
    await finishGame(page)
    check('a game undone and then reloaded is learned all the same',
      await gamesLearned(page) === 8, await gameOverReport(page))

    await startGame(page)
    await takeTurns(page, 3)
    await awaitMyTurn(page)
    await forgetCheckpoint(page)
    await reload(page)
    await finishGame(page)
    const interrupted = await gameOverReport(page)
    check('a game the room kept nothing of teaches nothing after a reload', await gamesLearned(page) === 8)
    check('the game-over screen says why it did not count',
      /didn't learn from this game: this page didn't follow it from its first play/.test(interrupted), interrupted)

    await startGame(page)
    await takeTurns(page, 3)
    await page.click('button.undo')
    await finishGame(page)
    const undone = await gameOverReport(page)
    check('a game with an undo is learned all the same',
      await gamesLearned(page) === 9 && /learned from this game/.test(undone), undone)

    await playGame(page)
    check('the next whole game is learned again', await gamesLearned(page) === 10)

    await openSettings(page, 'Bots')
    await page.click('button:text-is("Reset learning")')
    await page.click('button:text-is("Cancel")')
    check('a cancelled reset keeps what was learned', (await savedModel(page)).gamesLearned === 10)
    await page.click('button:text-is("Reset learning")')
    await page.click('button:text-is("Forget it")')
    const forgotten = await savedModel(page)
    await closeSettings(page)
    check('a confirmed reset returns the bot to how it started',
      await gamesLearned(page) === 0 && forgotten.gamesLearned === 0 && forgotten.averageReward === 0)
    check('the bot starts from its practice games', Object.keys(forgotten.weights).length > 0,
      `${Object.keys(forgotten.weights).length} starting weights`)

    await playGame(page)
    check('the bot learns again after a reset', await gamesLearned(page) === 1)

    await page.evaluate(bot => localStorage.setItem('learning_model', JSON.stringify(bot)), impartialBot)
    await page.reload()
    await page.waitForSelector('.settings-button')
    check('a saved bot is the one that plays after a reload', await gamesLearned(page) === 1)
    check('a model seeded in localStorage moved into the game database',
      (await savedModel(page))?.gamesLearned === 1 && await page.evaluate(() => localStorage.getItem('learning_model')) === null)
    await typeSetting(page, 'smallestStored', '0')
    await closeSettings(page)
    await chooseKingdom(page, actionKingdom)
    for (const _ of [2, 3]) await playGame(page)
    const beforeLast = await savedModel(page)
    await playGame(page)
    const versed = await savedModel(page)

    check('games with action cards are learned too', versed.gamesLearned === 4)
    for (const decision of ['play', 'buy', 'endActions', 'move', 'choose']) {
      const changed = changedWeights(decision, impartialBot, versed)
      check(`the bot learned from its "${decision}" decisions`, changed.length > 0, changed.slice(0, 4).join(', '))
    }
    const placement = await page.evaluate(() => {
      const report = document.querySelector('.learning-report').getBoundingClientRect()
      const standings = document.querySelector('.standings-table').getBoundingClientRect()
      const hit = document.elementFromPoint(report.left + report.width / 2, report.top + report.height / 2)
      const scrolled = Array.from(document.querySelectorAll('*')).filter(element => element.scrollTop > 0)
        .map(element => `${element.tagName}.${element.className}:${element.scrollTop}`)
      return {
        onScreen: report.top >= standings.bottom && report.bottom <= innerHeight && hit !== null && hit.closest('.learning-report') !== null,
        detail: `report ${Math.round(report.top)}-${Math.round(report.bottom)}, standings end ${Math.round(standings.bottom)}, window ${innerHeight}, scrolled: ${scrolled.join(' ')}`,
      }
    })
    check('the game-over report is on screen, under the standings', placement.onScreen, placement.detail)
    await page.screenshot({ path: 'runs/learning-bot-game-over.png' })
    const lastChanges = await listedChanges(page)
    check('a lesson that stores every change lists every weight that moved',
      lastChanges.length > 0 && JSON.stringify(lastChanges) === JSON.stringify(weightChanges(beforeLast, versed, 0)),
      `${lastChanges.length} listed, ${weightChanges(beforeLast, versed, 0).length} differ`)
    await openSettings(page, 'Bots')
    await page.waitForTimeout(500)
    await page.screenshot({ path: 'runs/learning-bot-settings.png' })
    await closeSettings(page)
    await typeSetting(page, 'smallestListed', '0.03')
    await closeSettings(page)
    for (const [name, width] of [['wide', 1280], ['phone', 390]]) {
      await page.setViewportSize({ width, height: 2400 })
      await openSettings(page, 'Learning')
      await page.waitForTimeout(300)
      await page.screenshot({ path: `runs/learning-tab-${name}.png` })
      await closeSettings(page)
    }
    await page.setViewportSize({ width: 1280, height: 800 })

    check('a tuning nobody changed is not stored, and lessons record the defaults',
      (await learningRecords(page)).tuning === undefined && same((await latestLesson(page)).tuning, defaultTuning))
    await typeSetting(page, 'temperature', '0.05')
    await closeSettings(page)
    await playGame(page)
    await page.reload()
    await page.waitForSelector('.settings-button')
    check('a temperature typed is in its field after a game and a reload', await typedValue(page, 'temperature') === '0.05')
    const cooler = { ...defaultTuning, temperature: 0.05 }
    const coolLesson = await lessonText(page)
    check('the lesson records the tuning it was learned under, and shows it',
      same((await latestLesson(page)).tuning, cooler) && /Learned under temperature 0\.05/.test(coolLesson),
      JSON.stringify((await latestLesson(page)).tuning))

    await typeSetting(page, 'temperature', '0')
    const refusal = await page.textContent('.learning-tuning .learning-refusal')
    check('a temperature of 0 is refused with the reason, and the stored tuning stays as it was',
      /Not changed\. It must be above 0\./.test(refusal) && same((await learningRecords(page)).tuning, cooler), refusal)
    for (const [name, width] of [['wide', 1280], ['phone', 390]]) {
      await page.setViewportSize({ width, height: 2400 })
      await page.locator('.learning-tuning').screenshot({ path: `runs/learning-tuning-refused-${name}.png` })
      await page.locator('.learning-transfer').screenshot({ path: `runs/learning-transfer-${name}.png` })
    }
    await page.setViewportSize({ width: 1280, height: 800 })

    await typeSetting(page, 'learningRate', '1000')
    check('a learning rate of 1000 is accepted', (await learningRecords(page)).tuning?.learningRate === 1000)
    await closeSettings(page)
    await playGame(page)
    const fast = await savedModel(page)
    check('a game is learned at a learning rate of 1000, and every weight stays within the limit',
      (await latestLesson(page)).tuning.learningRate === 1000
        && Object.values(fast.weights).every(weight => typeof weight === 'number' && Math.abs(weight) <= 8),
      `largest weight ${Math.max(...Object.values(fast.weights).map(Math.abs))}`)

    const learnedBefore = await gamesLearned(page)
    await openSettings(page, 'Learning')
    await page.click('button:text-is("Restore default tuning")')
    await page.waitForTimeout(200)
    const restored = await page.$$eval('.learning-tuning [data-setting]', fields =>
      Object.fromEntries(fields.map(field => [field.dataset.setting, Number(field.value)])))
    check('restoring the default tuning brings back every default and keeps what was learned',
      same(restored, defaultTuning) && (await learningRecords(page)).tuning === undefined
        && await gamesLearned(page) === learnedBefore && same(await savedModel(page), fast),
      JSON.stringify(restored))

    await typeSetting(page, 'temperature', '0.05')
    await page.click('.learning-transfer button:text-is("Copy")')
    await page.waitForTimeout(200)
    const copied = await page.evaluate(() => navigator.clipboard.readText())
    await openSettings(page, 'Bots')
    await page.click('button:text-is("Reset learning")')
    await page.click('button:text-is("Forget it")')
    check('a reset keeps the tuning',
      (await savedModel(page)).gamesLearned === 0 && same((await learningRecords(page)).tuning, cooler))
    await openSettings(page, 'Learning')
    await page.click('button:text-is("Restore default tuning")')
    await importText(page, copied.replace('"temperature":0.05', '"temperature":0'))
    const refusedImport = await page.textContent('.learning-transfer .learning-refusal')
    check('an import with a number that can\'t be used is refused with the reason, and changes nothing',
      /temperature: It must be above 0\./.test(refusedImport) && (await savedModel(page)).gamesLearned === 0
        && (await learningRecords(page)).tuning === undefined, refusedImport)
    await importText(page, copied)
    check('importing what was copied brings back its weights and its tuning',
      same(await savedModel(page), fast) && same((await learningRecords(page)).tuning, cooler),
      await page.textContent('.learning-transferred'))
    await closeSettings(page)
    await page.reload()
    await page.waitForSelector('.settings-button')
    check('what was imported survives a reload',
      await gamesLearned(page) === fast.gamesLearned && await typedValue(page, 'temperature') === '0.05')

    await openSettings(page, 'Storage')
    await page.waitForSelector('.storage-group')
    const preferences = page.locator('.storage-group', { has: page.locator('summary:has-text("Preferences")') })
    await preferences.locator('summary').click()
    const learningData = preferences.locator('.storage-item', { has: page.locator('.storage-item-label:has-text("Learning Bot: model")') })
    check('the Storage tab lists the learning data as one entry with its size',
      await learningData.count() === 1 && /^[0-9,]+ characters$/.test(await learningData.locator('.storage-item-size').textContent()),
      await learningData.count() === 1 ? await learningData.locator('.storage-item-size').textContent() : `${await learningData.count()} entries`)
    await learningData.locator('button:text-is("Delete")').click()
    const warning = await learningData.locator('.storage-confirm').textContent()
    await Promise.all([
      page.waitForEvent('load'),
      learningData.locator('.storage-confirm button:text-is("Delete")').click(),
    ])
    await page.waitForSelector('.settings-button')
    check('clearing it says the page will reload, and leaves the bot as it started with no lessons',
      /This page will reload/.test(warning) && await gamesLearned(page) === 0 && await lessonLinks(page) === 0
        && Object.keys(await learningRecords(page)).length === 0,
      warning.slice(0, 200))
    check('the page raised no errors', problems.length === 0, problems.join('; '))
    await context.close()

    const failed = results.filter(passed => !passed).length
    console.log(failed === 0 ? `All ${results.length} checks passed` : `${failed} of ${results.length} checks failed`)
    process.exitCode = failed === 0 ? 0 : 1
  } finally {
    await browser.close()
    servers.close()
  }
}

await main()
