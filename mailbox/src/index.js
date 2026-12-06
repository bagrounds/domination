import { DurableObject } from 'cloudflare:workers'
import { corsHeaders, isJsonContentType, preflightHeaders } from './cors.js'
import { readLimitedBody } from './body.js'
import {
  EMPTY_MAILBOX,
  MAX_ENVELOPE_BYTES,
  decide,
  expire,
  printRevisionTag,
} from './decide.js'
import {
  MAX_PUSH_SUBSCRIPTION_BYTES,
  normalizePushSubscription,
  normalizeVapid,
  removePushSubscription,
  sendRoomPush,
  upsertPushSubscription,
} from './push.js'
import { roomFromPath, roomFromPushSubscriptionPath } from './room.js'

const EXPIRES_AFTER_MS = 90 * 24 * 60 * 60 * 1000

const LATEST = 'latest'
const PUSH_SUBSCRIPTIONS = 'push_subscriptions'
const PUSH_PUBLIC_KEY_PATH = '/v1/push/public-key'

const toResponse = (decision, origin) =>
  new Response(decision.body, {
    status: decision.status,
    headers: {
      ...corsHeaders(origin),
      // no-transform: compressing would weaken the ETag to W/"n" (RFC 9110).
      'Cache-Control': 'no-store, no-transform',
      ...(decision.revision === null ? {} : { ETag: printRevisionTag(decision.revision) }),
      ...(decision.body === null ? {} : { 'Content-Type': 'text/plain; charset=utf-8' }),
    },
  })

const plain = (status, origin) =>
  toResponse({ status, revision: null, body: null }, origin)

const declaredTooLarge = request =>
  Number(request.headers.get('Content-Length') ?? 0) > MAX_ENVELOPE_BYTES

const pushBodyTooLarge = request =>
  Number(request.headers.get('Content-Length') ?? 0) > MAX_PUSH_SUBSCRIPTION_BYTES

const readRequest = async request => ({
  method: request.method,
  ifMatch: request.headers.get('If-Match'),
  ifNoneMatch: request.headers.get('If-None-Match'),
  body: request.method === 'PUT' ? await request.text() : null,
})

const emptyResponse = (status, origin) =>
  new Response(null, {
    status,
    headers: {
      ...corsHeaders(origin),
      'Cache-Control': 'no-store',
    },
  })

export default {
  async fetch(request, env) {
    const origin = request.headers.get('Origin')
    const { pathname } = new URL(request.url)
    if (request.method === 'OPTIONS') {
      return new Response(null, { status: 204, headers: preflightHeaders(origin) })
    }

    if (pathname === PUSH_PUBLIC_KEY_PATH && request.method === 'GET') {
      const vapid = await normalizeVapid(env)
      return vapid === null
        ? plain(503, origin)
        : new Response(vapid.publicKey, {
          status: 200,
          headers: {
            ...corsHeaders(origin),
            'Cache-Control': 'no-store',
            'Content-Type': 'text/plain; charset=utf-8',
          },
        })
    }

    const room = roomFromPath(pathname)
    if (room !== null) {
      return declaredTooLarge(request)
        ? plain(413, origin)
        : toResponse(
          await env.MAILBOX.get(env.MAILBOX.idFromName(room))
            .handle(await readRequest(request), room),
          origin)
    }

    const pushRoom = roomFromPushSubscriptionPath(pathname)
    if (pushRoom === null) return plain(404, origin)

    const vapid = await normalizeVapid(env)
    if (vapid === null) return plain(503, origin)
    if (pushBodyTooLarge(request)) return plain(413, origin)
    if (request.method !== 'POST' && request.method !== 'DELETE') return plain(405, origin)
    if (!isJsonContentType(request)) return plain(415, origin)

    const status = (await env.MAILBOX.get(env.MAILBOX.idFromName(pushRoom))
      .handlePushSubscription(request.method,
        await readLimitedBody(request, MAX_PUSH_SUBSCRIPTION_BYTES))).status
    return emptyResponse(status, origin)
  },
}

// One object per room. A Durable Object runs one request at a time and holds
// other requests back while it waits on its own storage, so the get, decide
// and put below are an atomic compare-and-set.
export class Mailbox extends DurableObject {
  async handle(request, room) {
    const current = (await this.ctx.storage.get(LATEST)) ?? EMPTY_MAILBOX
    const decision = decide(request, current)
    if (decision.store !== null) {
      await this.ctx.storage.put(LATEST, decision.store)
      await this.ctx.storage.setAlarm(Date.now() + EXPIRES_AFTER_MS)
      const subscriptions = await this.ctx.storage.get(PUSH_SUBSCRIPTIONS) ?? []
      const vapid = subscriptions.length > 0 ? await normalizeVapid(this.env) : null
      if (vapid !== null) {
        this.ctx.waitUntil(this.notifyRoom(room, subscriptions, vapid))
      }
    }
    return { status: decision.status, revision: decision.revision, body: decision.body }
  }

  async handlePushSubscription(method, body) {
    if (body === null) return { status: 413, body: null }
    let value
    try {
      value = JSON.parse(body)
    } catch {
      return { status: 400, body: null }
    }

    const subscription = await normalizePushSubscription(value)
    if (subscription === null) return { status: 400, body: null }

    const subscriptions = await this.ctx.storage.get(PUSH_SUBSCRIPTIONS) ?? []
    const updated = method === 'POST'
      ? upsertPushSubscription(subscriptions, subscription)
      : removePushSubscription(subscriptions, subscription.endpoint)
    if (updated === null) return { status: 429, body: null }

    await this.ctx.storage.put(PUSH_SUBSCRIPTIONS, updated)
    await this.ctx.storage.setAlarm(Date.now() + EXPIRES_AFTER_MS)
    return { status: 204, body: null }
  }

  async notifyRoom(room, subscriptions, vapid) {
    const results = await Promise.all(subscriptions.map(async subscription => {
      if (await normalizePushSubscription(subscription) === null) return subscription.endpoint
      try {
        const response = await sendRoomPush(subscription, room, vapid)
        if (response.status === 404 || response.status === 410) return subscription.endpoint
        if (!response.ok) console.error('Web Push delivery rejected', response.status)
        return null
      } catch {
        console.error('Web Push delivery failed')
        return null
      }
    }))
    const staleEndpoints = new Set(results.filter(endpoint => endpoint !== null))
    if (staleEndpoints.size === 0) return

    const current = await this.ctx.storage.get(PUSH_SUBSCRIPTIONS) ?? []
    await this.ctx.storage.put(PUSH_SUBSCRIPTIONS,
      current.filter(({ endpoint }) => !staleEndpoints.has(endpoint)))
  }

  async alarm() {
    const current = await this.ctx.storage.get(LATEST)
    if (current !== undefined) await this.ctx.storage.put(LATEST, expire(current))
  }
}
