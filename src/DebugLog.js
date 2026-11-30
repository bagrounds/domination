// Two ring buffers, persisted in localStorage so a report survives a reload
// or a discarded tab:
// - `debug_log`: everything written to the console, with the chatty
//   per-message lines shortened so they cannot push out the rest;
// - `sync_journal`: only what explains whether a device kept up with its
//   room (connection, mailbox, clock and page lifecycle), kept much longer.
// Each buffer is bounded by both its number of lines and their total length,
// so a burst of long lines cannot fill localStorage.
const consoleLog = { key: 'debug_log', max: 400, maxChars: 200000 }
const syncJournal = { key: 'sync_journal', max: 1500, maxChars: 400000 }
const channels = [consoleLog, syncJournal]
const channelOf = key => channels.find(channel => channel.key === key)
const maxEntryLength = 1000
const maxChattyLength = 160
const persistDelayMs = 1000

// Console lines that belong in the sync journal.
const syncPrefixes = [
  'Mailbox:',
  'Clock:',
  'Resync:',
  'Relay',
  'Sync:',
  'Storage:',
  'Initialize completed',
  'WebSocket FFI:  WebSocket',
  'WebSocket FFI:  reconnecting',
  'WebSocket FFI:  reopening',
  'WebSocket FFI:  restarting',
  'WebSocket FFI:  stopped',
  'WebSocket FFI:  flushing',
  'WebSocket FFI:  queue full',
  'WebSocket FFI:  could not reach',
  'Client joined',
  'Client left',
]

// Console lines that carry whole payloads or repeat every few seconds.
const chattyPrefixes = [
  'WebSocket FFI:  Received message',
  'WebSocket FFI:  sent message',
  'WebSocket FFI:  not connected, queued message',
  'Heartbeat from',
  'maybeBroadcaster',
  'username incoming',
]

const totalLength = lines => lines.reduce((sum, line) => sum + line.length, 0)

const bufferOf = lines => ({ lines, chars: totalLength(lines) })

const dropOldest = (buffer, count) => {
  const dropped = buffer.lines.splice(0, count)
  buffer.chars -= totalLength(dropped)
}

const trimToLimits = (channel, buffer) => {
  while (buffer.lines.length > channel.max ||
    (buffer.lines.length > 1 && buffer.chars > channel.maxChars)) {
    dropOldest(buffer, 1)
  }
  return buffer
}

const readPersisted = channel => {
  try {
    const parsed = JSON.parse(window.localStorage.getItem(channel.key))
    return Array.isArray(parsed)
      ? parsed.filter(entry => typeof entry === 'string')
      : []
  } catch (_) {
    return []
  }
}

const buffers = new Map()
let persistTimer = null
let installed = false
let mayWrite = () => true

const buffer = channel => {
  if (!buffers.has(channel)) buffers.set(channel, trimToLimits(channel, bufferOf(readPersisted(channel))))
  return buffers.get(channel)
}

const entries = channel => buffer(channel).lines

const save = channel => {
  try {
    window.localStorage.setItem(channel.key, JSON.stringify(entries(channel)))
    return true
  } catch (_) {
    return false
  }
}

// When localStorage is full, halve the buffer and try once more, so the log
// keeps its newest lines without retrying a failing write every second.
const shrinkAfterFailedSave = channel => {
  const log = buffer(channel)
  const before = log.lines.length
  dropOldest(log, Math.ceil(before / 2))
  const note = `${new Date().toISOString()} WARN ${channel.key}: localStorage is full, dropped the oldest ${before - log.lines.length} of ${before} lines`
  log.lines.push(note)
  log.chars += note.length
}

const persist = () => {
  clearTimeout(persistTimer)
  persistTimer = null
  if (!mayWrite()) return
  channels.forEach(channel => {
    if (!save(channel)) {
      shrinkAfterFailedSave(channel)
      // A full or unavailable localStorage must never break the game.
      save(channel)
    }
  })
}

const schedulePersist = () => {
  if (persistTimer === null) {
    persistTimer = setTimeout(persist, persistDelayMs)
  }
}

const describe = value => {
  if (typeof value === 'string') return value
  if (value instanceof Error) return `${value.name}: ${value.message}\n${value.stack || ''}`
  try {
    return JSON.stringify(value)
  } catch (_) {
    return String(value)
  }
}

const truncate = (text, max) => text.length > max
  ? `${text.slice(0, max)}… (${text.length} chars)`
  : text

const startsWithAny = prefixes => text => prefixes.some(prefix => text.startsWith(prefix))
const isSync = startsWithAny(syncPrefixes)
const isChatty = startsWithAny(chattyPrefixes)

const append = (channel, line) => {
  const log = buffer(channel)
  log.lines.push(line)
  log.chars += line.length
  trimToLimits(channel, log)
  schedulePersist()
}

const record = (level, values) => {
  const text = values.map(describe).join(' ')
  const stamp = new Date().toISOString()
  append(consoleLog, `${stamp} ${level} ${truncate(text, isChatty(text) ? maxChattyLength : maxEntryLength)}`)
  if (isSync(text) || level === 'ERROR' || level === 'UNCAUGHT') {
    append(syncJournal, `${stamp} ${level} ${truncate(text, maxEntryLength)}`)
  }
}

const lifecycle = what => record('LIFECYCLE', [what])

const captureConsole = level => {
  const original = console[level].bind(console)
  console[level] = (...values) => {
    record(level.toUpperCase(), values)
    original(...values)
  }
}

const visibility = () => document.visibilityState

// The page lifecycle as mobile browsers drive it: hidden, frozen, resumed,
// discarded and reloaded, or hidden by `pagehide`.
const watchLifecycle = () => {
  document.addEventListener('visibilitychange', () => {
    lifecycle(`visibility ${visibility()}`)
    if (visibility() === 'hidden') persist()
  })
  document.addEventListener('freeze', () => {
    lifecycle('frozen')
    persist()
  })
  document.addEventListener('resume', () => lifecycle(`resumed (visibility ${visibility()})`))
  window.addEventListener('pagehide', ({ persisted }) => {
    lifecycle(`pagehide (persisted: ${persisted})`)
    persist()
  })
  window.addEventListener('pageshow', ({ persisted }) => lifecycle(`pageshow (persisted: ${persisted})`))
  window.addEventListener('online', () => lifecycle('browser online'))
  window.addEventListener('offline', () => lifecycle('browser offline'))
}

// The address of Domination's own script, read while it first runs. Only
// errors thrown from it are Domination's; errors from browser extensions and
// other scripts are recorded but never shown to the player.
const bundleUrl = typeof document !== 'undefined' && document.currentScript
  ? document.currentScript.src
  : ''

const isOurs = source => bundleUrl !== '' && typeof source === 'string' && source.includes(bundleUrl)

export const problemEvent = 'domination:problem'

const announceProblem = detail =>
  window.dispatchEvent(new CustomEvent(problemEvent, { detail: truncate(detail, maxEntryLength) }))

// Another tab removed a log's key (or cleared all of localStorage): drop
// this tab's copy too, so its next save doesn't bring the old lines back.
const watchRemovals = () => {
  window.addEventListener('storage', ({ key, newValue }) => {
    const removed = key === null ? channels : channels.filter(channel => channel.key === key && newValue === null)
    removed.forEach(channel => buffers.set(channel, bufferOf([])))
  })
}

// `stillCurrent` tells whether this page may still write: it turns false
// once the Storage panel deleted data this page holds, until it reloads.
export const install = stillCurrent => () => {
  if (installed) return
  installed = true
  mayWrite = stillCurrent
  ;['log', 'info', 'warn', 'error'].forEach(captureConsole)
  window.addEventListener('error', ({ message, filename, lineno, colno, error }) => {
    record('UNCAUGHT', [message, `${filename}:${lineno}:${colno}`, error || ''])
    if (isOurs(filename)) announceProblem(`${message} (${filename}:${lineno}:${colno})`)
  })
  window.addEventListener('unhandledrejection', ({ reason }) => {
    record('UNHANDLED_REJECTION', [reason])
    if (isOurs(reason && reason.stack)) announceProblem(`Unhandled rejection: ${describe(reason)}`)
  })
  watchLifecycle()
  watchRemovals()
  lifecycle(`session started (visibility ${visibility()}, discarded before: ${Boolean(document.wasDiscarded)}, online: ${navigator.onLine})`)
}

export const snapshot = () => entries(consoleLog).slice()

export const journal = () => entries(syncJournal).slice()

export const consoleLogKey = consoleLog.key

export const syncJournalKey = syncJournal.key

// Empties the buffer stored at `key` without saving it, before the Storage
// panel removes the key; any other key is left alone.
export const forget = key => () => {
  const channel = channelOf(key)
  if (channel) buffers.set(channel, bufferOf([]))
}

export const clear = () => {
  buffers.set(consoleLog, bufferOf([]))
  buffers.set(syncJournal, bufferOf([]))
  persist()
}

export const userAgent = () => navigator.userAgent

export const nowIso = () => new Date().toISOString()

export const pageFacts = () => [
  { label: 'Page', value: `${location.pathname}${location.hash}` },
  { label: 'Visibility', value: visibility() },
  { label: 'Browser online', value: String(navigator.onLine) },
  { label: 'Discarded before this load', value: String(Boolean(document.wasDiscarded)) },
  { label: 'Standalone app', value: String(window.matchMedia('(display-mode: standalone)').matches) },
]
