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
    return request.method === 'OPTIONS'
      ? new Response(null, { status: 204, headers: preflightHeaders(origin) })
      : pathname === PUSH_PUBLIC_KEY_PATH && request.method === 'GET'
        ? normalizeVapid(env) === null
          ? plain(503, origin)
          : new Response(normalizeVapid(env).publicKey, {
            status: 200,
            headers: {
              ...corsHeaders(origin),
              'Cache-Control': 'no-store',
              'Content-Type': 'text/plain; charset=utf-8',
            },
          })
        : roomFromPath(pathname) !== null
          ? declaredTooLarge(request)
            ? plain(413, origin)
            : toResponse(
              await env.MAILBOX.get(env.MAILBOX.idFromName(roomFromPath(pathname)))
                .handle(await readRequest(request), roomFromPath(pathname)),
              origin)
          : roomFromPushSubscriptionPath(pathname) === null
            ? plain(404, origin)
            : normalizeVapid(env) === null
              ? plain(503, origin)
              : pushBodyTooLarge(request)
                ? plain(413, origin)
                : request.method !== 'POST' && request.method !== 'DELETE'
                  ? plain(405, origin)
                  : !isJsonContentType(request)
                    ? plain(415, origin)
                  : emptyResponse(
                      (await env.MAILBOX.get(env.MAILBOX.idFromName(roomFromPushSubscriptionPath(pathname)))
                        .handlePushSubscription(request.method,
                          await readLimitedBody(request, MAX_PUSH_SUBSCRIPTION_BYTES))).status,
                      origin)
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
      if (subscriptions.length > 0 && normalizeVapid(this.env) !== null) {
        this.ctx.waitUntil(this.notifyRoom(room, subscriptions))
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

    const subscription = normalizePushSubscription(value)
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

  async notifyRoom(room, subscriptions) {
    const vapid = normalizeVapid(this.env)
    if (vapid === null) return

    const results = await Promise.all(subscriptions.map(async subscription => {
      if (normalizePushSubscription(subscription) === null) return subscription.endpoint
      try {
        const response = await sendRoomPush(subscription, room, vapid)
        return response.status === 404 || response.status === 410
          ? subscription.endpoint
          : null
      } catch (error) {
        console.error('Web Push delivery failed', error instanceof Error ? error.message : String(error))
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
