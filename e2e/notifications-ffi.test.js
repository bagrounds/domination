import { readFile } from 'node:fs/promises'
import { test } from 'node:test'
import assert from 'node:assert/strict'

const source = await readFile(new URL('../src/FFI/Notifications.js', import.meta.url), 'utf8')
const { enableFFI, disableFFI, prepareFFI } = await import(
  `data:text/javascript;base64,${Buffer.from(source).toString('base64')}`)

const left = value => ({ tag: 'Left', value })
const right = value => ({ tag: 'Right', value })

const invoke = operation => new Promise(resolve => {
  operation(error => resolve(left(error)), value => resolve(value))
})

test('notification setup subscribes after user permission and room opt-out keeps the shared push subscription', async t => {
  const saved = ['window', 'navigator', 'Notification', 'fetch']
    .map(name => [name, Object.getOwnPropertyDescriptor(globalThis, name)])
  t.after(() => saved.forEach(([name, descriptor]) => {
    if (descriptor === undefined) delete globalThis[name]
    else Object.defineProperty(globalThis, name, descriptor)
  }))

  const events = []
  const subscription = {
    endpoint: 'https://fcm.googleapis.com/send/test',
    toJSON: () => ({
      endpoint: 'https://fcm.googleapis.com/send/test',
      expirationTime: null,
      keys: { p256dh: 'public', auth: 'auth' },
    }),
    unsubscribe: async () => events.push('unsubscribe'),
  }
  const registration = {
    pushManager: {
      getSubscription: async () => null,
      subscribe: async options => {
        events.push(['subscribe', options.userVisibleOnly, options.applicationServerKey.byteLength])
        return subscription
      },
    },
  }
  Object.defineProperties(globalThis, {
    window: {
      configurable: true,
      value: {
        isSecureContext: true,
        PushManager: function PushManager() {},
        Notification: function BrowserNotification() {},
      },
    },
    navigator: { configurable: true, value: { serviceWorker: { ready: Promise.resolve(registration) } } },
    Notification: {
      configurable: true,
      value: {
        permission: 'default',
        requestPermission: async () => {
          events.push('permission')
          return 'granted'
        },
      },
    },
    fetch: {
      configurable: true,
      value: async (url, options = {}) => {
        events.push([options.method ?? 'GET', url])
        return url.endsWith('/v1/push/public-key')
          ? { ok: true, text: async () => Buffer.alloc(65, 4).toString('base64url') }
          : { ok: true }
      },
    },
  })

  const base = 'https://mailbox.example/'
  const prepared = await invoke(prepareFFI(left)(right)(base))
  assert.equal(prepared.tag, 'Right')
  const enabled = await invoke(enableFFI(left)(right)(base)('room123'))
  assert.equal(enabled.tag, 'Right')
  assert.match(enabled.value, /Every subscribed device/)
  assert.ok(events.indexOf('permission') < events.findIndex(event =>
    Array.isArray(event) && event[0] === 'subscribe'))
  assert.ok(events.some(event =>
    Array.isArray(event)
      && event[0] === 'POST'
      && event[1] === 'https://mailbox.example/v1/rooms/room123/push-subscriptions'))

  registration.pushManager.getSubscription = async () => subscription
  const disabled = await invoke(disableFFI(left)(right)(base)('room123'))
  assert.equal(disabled.tag, 'Right')
  assert.match(disabled.value, /Other rooms can still use/)
  assert.ok(events.some(event =>
    Array.isArray(event)
      && event[0] === 'DELETE'
      && event[1] === 'https://mailbox.example/v1/rooms/room123/push-subscriptions'))
  assert.equal(events.includes('unsubscribe'), false)
})
