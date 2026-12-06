import { test } from 'node:test'
import assert from 'node:assert/strict'
import { webcrypto } from 'node:crypto'
import {
  MAX_PUSH_SUBSCRIPTIONS,
  normalizePushSubscription,
  normalizeVapid,
  pushMessageForRoom,
  removePushSubscription,
  sendRoomPush,
  upsertPushSubscription,
} from '../src/push.js'

const encode = bytes => Buffer.from(bytes).toString('base64url')
const publicPoint = Uint8Array.from({ length: 65 }, (_, i) => i === 0 ? 4 : i)
const authSecret = new Uint8Array(16).fill(7)
const subscription = endpoint => ({
  endpoint,
  expirationTime: null,
  keys: { p256dh: encode(publicPoint), auth: encode(authSecret) },
})

test('only well-formed HTTPS subscriptions from browser push services are accepted', () => {
  const valid = normalizePushSubscription(subscription('https://fcm.googleapis.com/send/test'))
  assert.equal(valid.endpoint, 'https://fcm.googleapis.com/send/test')
  assert.equal(normalizePushSubscription(subscription('http://fcm.googleapis.com/send/test')), null)
  assert.equal(normalizePushSubscription(subscription('https://localhost/send/test')), null)
  assert.equal(normalizePushSubscription(subscription('https://evil.example/send/test')), null)
  assert.equal(normalizePushSubscription({
    ...subscription('https://fcm.googleapis.com/send/test'),
    keys: { p256dh: 'bad', auth: 'bad' },
  }), null)
})

test('VAPID configuration requires valid P-256 keys and a contact subject', () => {
  const env = {
    VAPID_PUBLIC_KEY: encode(publicPoint),
    VAPID_PRIVATE_KEY: encode(new Uint8Array(32).fill(9)),
    VAPID_SUBJECT: 'mailto:admin@example.com',
  }
  assert.deepEqual(normalizeVapid(env), {
    publicKey: env.VAPID_PUBLIC_KEY,
    privateKey: env.VAPID_PRIVATE_KEY,
    subject: env.VAPID_SUBJECT,
  })
  assert.equal(normalizeVapid({ ...env, VAPID_SUBJECT: 'invalid' }), null)
  assert.equal(normalizeVapid({ ...env, VAPID_PUBLIC_KEY: 'bad' }), null)
})

test('room subscription upserts replace duplicates and enforce a bounded list', () => {
  const original = subscription('https://fcm.googleapis.com/send/one')
  const replacement = { ...original, keys: { ...original.keys, auth: encode(new Uint8Array(16).fill(8)) } }
  assert.deepEqual(upsertPushSubscription([original], replacement), [replacement])
  const full = Array.from({ length: MAX_PUSH_SUBSCRIPTIONS }, (_, index) =>
    subscription(`https://fcm.googleapis.com/send/${index}`))
  assert.equal(upsertPushSubscription(full, subscription('https://fcm.googleapis.com/send/new')), null)
  assert.equal(upsertPushSubscription(full, full[0]).length, MAX_PUSH_SUBSCRIPTIONS)
})

test('removing a subscription leaves other devices registered', () => {
  const first = subscription('https://fcm.googleapis.com/send/one')
  const second = subscription('https://fcm.googleapis.com/send/two')
  assert.deepEqual(removePushSubscription([first, second], first.endpoint), [second])
})

test('room push message contains only the room code and uses a short replaceable delivery', () => {
  assert.deepEqual(pushMessageForRoom('room123'), {
    data: { room: 'room123' },
    options: { ttl: 60, urgency: 'low', topic: 'room123' },
  })
})

test('room pushes use encrypted Web Push payloads and VAPID authorization', async () => {
  const vapidPair = await webcrypto.subtle.generateKey(
    { name: 'ECDSA', namedCurve: 'P-256' }, true, ['sign', 'verify'])
  const vapidPublic = new Uint8Array(await webcrypto.subtle.exportKey('raw', vapidPair.publicKey))
  const vapidPrivateJwk = await webcrypto.subtle.exportKey('jwk', vapidPair.privateKey)
  const clientPair = await webcrypto.subtle.generateKey(
    { name: 'ECDH', namedCurve: 'P-256' }, true, ['deriveBits'])
  const clientPublic = new Uint8Array(await webcrypto.subtle.exportKey('raw', clientPair.publicKey))
  const pushSubscription = {
    endpoint: 'https://fcm.googleapis.com/send/test',
    expirationTime: null,
    keys: { p256dh: encode(clientPublic), auth: encode(authSecret) },
  }
  let call

  const response = await sendRoomPush(pushSubscription, 'room123', {
    publicKey: encode(vapidPublic),
    privateKey: vapidPrivateJwk.d,
    subject: 'mailto:admin@example.com',
  }, async (url, options) => {
    call = { url, options }
    return new Response(null, { status: 201 })
  })

  assert.equal(response.status, 201)
  assert.equal(call.url, pushSubscription.endpoint)
  assert.match(call.options.headers.authorization, /^vapid t=/)
  assert.equal(call.options.headers['content-encoding'], 'aes128gcm')
  assert.equal(call.options.headers.ttl, '60')
  assert.equal(call.options.body.byteLength, 4096)
})
