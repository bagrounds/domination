// The Learning Bot in a real browser: it plays whole games, learns once from
// each game the page watched from start to finish, keeps what it learned
// across a reload, and forgets it when asked.
//
// One device plays against one Learning Bot. The game ends with the last
// Estate: the device buys one every few turns, and on every turn of a game
// that drags on, so each game ends whatever the bot has learned to do. Most
// games use three cards (Copper, Estate, Curse) to be over quickly; the last
// ones add action cards that give the bot cards to play and choices to make,
// none of them an attack the device would have to answer. Bots play without
// delay.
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

const savedModel = page => page.evaluate(() => JSON.parse(localStorage.getItem('learning_model')))

const chooseKingdom = async (page, cards) => {
  await openSettings(page, 'Kingdom')
  await page.click('button:text-is("Select None")')
  for (const card of cards) await page.click(`.kingdom button[aria-label="${card}"]`)
}

const weightsOf = (model, decision) =>
  Object.keys(model.weights).filter(name => name.startsWith(`${decision}.`))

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
    await context.addInitScript(seedStorage, {
      'server-url': JSON.stringify(servers.relay.url('learning')),
      'mailbox-url': JSON.stringify(servers.mailbox.url),
      'bot_delay': '0',
    })
    const page = await context.newPage()
    const problems = []
    page.on('pageerror', error => problems.push(String(error)))
    await page.goto(`${servers.site.url}/assets/index.html`)
    await page.waitForSelector('.settings-button')

    check('an untrained Learning Bot has learned no games', await gamesLearned(page) === 0)

    await chooseKingdom(page, quickKingdom)
    await seatLearningBot(page)
    check('a table seats one Learning Bot at most',
      !await page.isVisible('.add-bot-button:text-is("+ Learning Bot")')
        && await page.isVisible('.add-bot-button:text-is("+ Big Money Bot")'))

    await playGame(page)
    check('a game played to the end is learned', await gamesLearned(page) === 1)

    for (const _ of [2, 3, 4, 5]) await playGame(page)
    const trained = await savedModel(page)
    check('every further game is learned once', await gamesLearned(page) === 5)
    check('the saved model holds what was learned',
      trained.gamesLearned === 5 && Object.keys(trained.weights).length > 0,
      `${Object.keys(trained.weights).length} weights after ${trained.gamesLearned} games`)
    check('no weight names a card',
      Object.keys(trained.weights).every(name => !/Copper|Estate/.test(name)),
      Object.keys(trained.weights).slice(0, 5).join(', '))

    await page.reload()
    await page.waitForSelector('.settings-button')
    check('what was learned survives a reload', await gamesLearned(page) === 5)
    check('a finished game shown again after a reload is not learned twice',
      (await savedModel(page)).gamesLearned === 5)

    await startGame(page)
    await takeTurns(page, 3)
    await page.reload()
    await page.waitForSelector('.next-phase')
    await finishGame(page)
    check('a game interrupted by a reload teaches nothing', await gamesLearned(page) === 5)

    await startGame(page)
    await takeTurns(page, 3)
    await page.click('button.undo')
    await finishGame(page)
    check('a game with an undo teaches nothing', await gamesLearned(page) === 5)

    await playGame(page)
    check('the next whole game is learned again', await gamesLearned(page) === 6)

    await openSettings(page, 'Bots')
    await page.click('button:text-is("Reset learning")')
    await page.click('button:text-is("Cancel")')
    check('a cancelled reset keeps what was learned', (await savedModel(page)).gamesLearned === 6)
    await page.click('button:text-is("Reset learning")')
    await page.click('button:text-is("Forget it")')
    const forgotten = await savedModel(page)
    await closeSettings(page)
    check('a confirmed reset forgets everything',
      await gamesLearned(page) === 0 && forgotten.gamesLearned === 0 && Object.keys(forgotten.weights).length === 0)

    await playGame(page)
    check('the bot learns again after a reset', await gamesLearned(page) === 1)

    await chooseKingdom(page, actionKingdom)
    for (const _ of [2, 3, 4]) await playGame(page)
    const versed = await savedModel(page)
    check('games with action cards are learned too', versed.gamesLearned === 4)
    for (const decision of ['play', 'buy', 'endActions', 'move', 'choose']) {
      check(`the bot learned from its "${decision}" decisions`, weightsOf(versed, decision).length > 0,
        weightsOf(versed, decision).slice(0, 4).join(', '))
    }
    await openSettings(page, 'Bots')
    await page.screenshot({ path: 'runs/learning-bot-settings.png' })
    await closeSettings(page)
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
