import { readFile } from 'node:fs/promises'
import { runInNewContext } from 'node:vm'
import { test } from 'node:test'
import assert from 'node:assert/strict'

const source = await readFile(new URL('../assets/sw.js', import.meta.url), 'utf8')

const createWorker = ({ windows = [], scope = 'https://domination.example/' } = {}) => {
  const listeners = new Map()
  const shown = []
  const opened = []
  const cached = []
  const caches = {
    open: async () => ({ addAll: async urls => cached.push(...urls) }),
    match: async () => null,
    keys: async () => [],
    delete: async () => undefined,
  }
  const self = {
    location: new URL('https://domination.example/'),
    clients: {
      matchAll: async () => windows,
      openWindow: async url => {
        opened.push(url)
        return null
      },
    },
    registration: {
      scope,
      showNotification: async (title, options) => shown.push({ title, options }),
    },
    addEventListener: (type, listener) => listeners.set(type, listener),
  }
  runInNewContext(source, { self, caches, fetch: async () => new Response(null), location: self.location, URL, console })
  return { listeners, shown, opened, cached }
}

const dispatch = async (listener, event) => {
  let pending = Promise.resolve()
  listener({ ...event, waitUntil: promise => { pending = promise } })
  await pending
}

test('service worker pre-caches assets under its deployment scope', async () => {
  const worker = createWorker({ scope: 'https://domination.example/domination/' })
  await dispatch(worker.listeners.get('install'), {})

  assert.deepEqual(worker.cached.slice(0, 4), [
    'https://domination.example/domination/',
    'https://domination.example/domination/stylesheet.css',
    'https://domination.example/domination/app.js',
    'https://domination.example/domination/manifest.webmanifest',
  ])
})

test('a background room push shows only a generic replaceable notification', async () => {
  const worker = createWorker()
  await dispatch(worker.listeners.get('push'), {
    data: { json: () => ({ room: 'room123' }) },
  })

  assert.equal(worker.shown.length, 1)
  assert.equal(worker.shown[0].title, 'Domination')
  assert.match(worker.shown[0].options.body, /check whose turn/i)
  assert.equal(worker.shown[0].options.tag, 'domination-room123')
  assert.equal(worker.shown[0].options.data.room, 'room123')
})

test('a focused visible client still gets a visible notification', async () => {
  const worker = createWorker({
    windows: [{
      url: 'https://domination.example/#room=room123',
      focused: true,
      visibilityState: 'visible',
    }],
  })
  await dispatch(worker.listeners.get('push'), {
    data: { json: () => ({ room: 'room123' }) },
  })

  assert.equal(worker.shown.length, 1)
})

test('a hidden, unfocused, or different-room client also gets a visible notification', async () => {
  const windows = [
    { url: 'https://domination.example/#room=room123', focused: false, visibilityState: 'visible' },
    { url: 'https://domination.example/#room=other', focused: true, visibilityState: 'visible' },
    { url: 'https://domination.example/#room=room123', focused: true, visibilityState: 'hidden' },
  ]
  const worker = createWorker({ windows })
  await dispatch(worker.listeners.get('push'), {
    data: { json: () => ({ room: 'room123' }) },
  })

  assert.equal(worker.shown.length, 1)
})

test('malformed push payloads still show a generic fallback notification', async () => {
  const worker = createWorker()
  await dispatch(worker.listeners.get('push'), {
    data: { json: () => ({ room: '../private' }) },
  })
  await dispatch(worker.listeners.get('push'), {
    data: { json: () => { throw new Error('invalid JSON') } },
  })

  assert.equal(worker.shown.length, 2)
  assert.equal(worker.shown[0].options.tag, 'domination-update')
  assert.equal(worker.shown[0].options.data.room, null)
})

test('clicking a room notification navigates and focuses an open app window', async () => {
  const calls = []
  const worker = createWorker({
    windows: [{
      url: 'https://domination.example/#room=other',
      navigate: async url => {
        calls.push(['navigate', url])
        return { focus: async () => calls.push(['focus']) }
      },
    }],
  })
  let closed = false
  await dispatch(worker.listeners.get('notificationclick'), {
    notification: { data: { room: 'room123' }, close: () => { closed = true } },
  })

  assert.equal(closed, true)
  assert.deepEqual(calls, [
    ['navigate', 'https://domination.example/#room=room123'],
    ['focus'],
  ])
})

test('clicking a room notification opens a window when no app is open', async () => {
  const worker = createWorker()
  await dispatch(worker.listeners.get('notificationclick'), {
    notification: { data: { room: 'room123' }, close: () => undefined },
  })

  assert.deepEqual(worker.opened, ['https://domination.example/#room=room123'])
})

test('notification clicks keep the application deployment path', async () => {
  const worker = createWorker({ scope: 'https://domination.example/domination/' })
  await dispatch(worker.listeners.get('notificationclick'), {
    notification: { data: { room: 'room123' }, close: () => undefined },
  })

  assert.deepEqual(worker.opened, ['https://domination.example/domination/#room=room123'])
})
