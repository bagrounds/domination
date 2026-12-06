import { buildPushPayload } from '@block65/webcrypto-web-push'

export const MAX_PUSH_SUBSCRIPTIONS = 32
export const MAX_PUSH_SUBSCRIPTION_BYTES = 8192

const isAllowedPushHost = hostname =>
  hostname === 'fcm.googleapis.com'
    || hostname === 'push.services.mozilla.com'
    || hostname === 'updates.push.services.mozilla.com'
    || hostname.endsWith('.push.services.mozilla.com')
    || hostname.endsWith('.push.apple.com')
    || hostname.endsWith('.notify.windows.com')

const decodeBase64Url = value => {
  if (typeof value !== 'string' || !/^[A-Za-z0-9_-]+$/.test(value)) return null
  try {
    const base64 = value.replace(/-/g, '+').replace(/_/g, '/')
    const decoded = atob(base64.padEnd(Math.ceil(base64.length / 4) * 4, '='))
    return Uint8Array.from(decoded, character => character.charCodeAt(0))
  } catch {
    return null
  }
}

const isValidP256Point = async bytes => {
  try {
    await crypto.subtle.importKey('raw', bytes, { name: 'ECDH', namedCurve: 'P-256' }, false, [])
    return true
  } catch {
    return false
  }
}

const encodeBase64Url = bytes =>
  btoa(String.fromCharCode(...bytes))
    .replace(/\+/g, '-')
    .replace(/\//g, '_')
    .replace(/=+$/, '')

export const normalizePushSubscription = async value => {
  if (value === null || typeof value !== 'object') return null
  const { endpoint, expirationTime, keys } = value
  if (typeof endpoint !== 'string' || endpoint.length > 2048) return null

  let url
  try {
    url = new URL(endpoint)
  } catch {
    return null
  }

  if (url.protocol !== 'https:' || url.username !== '' || url.password !== ''
    || !isAllowedPushHost(url.hostname)) return null

  const p256dh = decodeBase64Url(keys?.p256dh)
  const auth = decodeBase64Url(keys?.auth)
  if (p256dh?.byteLength !== 65 || p256dh[0] !== 4 || auth?.byteLength !== 16) return null
  if (!await isValidP256Point(p256dh)) return null
  if (expirationTime !== null && expirationTime !== undefined
    && (typeof expirationTime !== 'number' || !Number.isFinite(expirationTime))) return null

  return {
    endpoint: url.href,
    expirationTime: expirationTime ?? null,
    keys: { p256dh: keys.p256dh, auth: keys.auth },
  }
}

export const normalizeVapid = async env => {
  const { VAPID_PUBLIC_KEY: publicKey, VAPID_PRIVATE_KEY: privateKey, VAPID_SUBJECT: subject } = env
  const publicKeyBytes = decodeBase64Url(publicKey)
  const privateKeyBytes = decodeBase64Url(privateKey)
  const validSubject = typeof subject === 'string'
    && (/^mailto:[^\s@]+@[^\s@]+$/.test(subject)
      || /^https:\/\/[^\s]+$/.test(subject))
  if (!(publicKeyBytes?.byteLength === 65
    && publicKeyBytes[0] === 4
    && privateKeyBytes?.byteLength === 32
    && validSubject)) return null

  try {
    const publicCryptoKey = await crypto.subtle.importKey(
      'raw', publicKeyBytes, { name: 'ECDSA', namedCurve: 'P-256' }, false, ['verify'])
    const privateCryptoKey = await crypto.subtle.importKey('jwk', {
      kty: 'EC',
      crv: 'P-256',
      x: encodeBase64Url(publicKeyBytes.slice(1, 33)),
      y: encodeBase64Url(publicKeyBytes.slice(33, 65)),
      d: privateKey,
      ext: true,
      key_ops: ['sign'],
    }, { name: 'ECDSA', namedCurve: 'P-256' }, false, ['sign'])
    const challenge = new TextEncoder().encode('domination-vapid-key-check')
    const signature = await crypto.subtle.sign(
      { name: 'ECDSA', hash: 'SHA-256' }, privateCryptoKey, challenge)
    const matches = await crypto.subtle.verify(
      { name: 'ECDSA', hash: 'SHA-256' }, publicCryptoKey, signature, challenge)
    return matches ? { publicKey, privateKey, subject } : null
  } catch {
    return null
  }
}

export const upsertPushSubscription = (subscriptions, subscription) => {
  const existing = subscriptions.findIndex(({ endpoint }) => endpoint === subscription.endpoint)
  if (existing >= 0) {
    return subscriptions.map((saved, index) => index === existing ? subscription : saved)
  }
  return subscriptions.length >= MAX_PUSH_SUBSCRIPTIONS
    ? null
    : [...subscriptions, subscription]
}

export const removePushSubscription = (subscriptions, endpoint) =>
  subscriptions.filter(subscription => subscription.endpoint !== endpoint)

export const pushMessageForRoom = room => ({
  data: { room },
  options: { ttl: 60, urgency: 'low', topic: room },
})

export const sendRoomPush = async (subscription, room, vapid, fetcher = fetch) => {
  const payload = await buildPushPayload(pushMessageForRoom(room), subscription, vapid)
  return fetcher(subscription.endpoint, payload)
}
