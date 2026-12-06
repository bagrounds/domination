'use strict'

const CACHE_NAME = 'v0.44.0'
const cacheAllowlist = [ CACHE_NAME ]
const appScope = new URL(self.registration.scope)
const urlsToCache = [
  appScope.href,
  new URL('stylesheet.css', appScope).href,
  new URL('app.js', appScope).href,
  new URL('manifest.webmanifest', appScope).href,
  'https://cdnjs.cloudflare.com/ajax/libs/lz-string/1.4.4/lz-string.min.js',
]

self.addEventListener('install', event =>
  event.waitUntil(
    caches.open(CACHE_NAME)
      .then(cache => {
        console.log('Opened cache')
        return cache.addAll(urlsToCache)
      })
  )
)

self.addEventListener('fetch', event =>
  event.respondWith(
    caches.match(event.request)
      .then(response => response
        || fetch(event.request)
          .then(response => {
            const badRespones = !response
              || response.status !== 200
              || response.type !== 'basic'
              || new URL(event.request.url).origin === location.origin

            if (badRespones) {
              return response
            }

            const responseToCache = response.clone()
            caches
              .open(CACHE_NAME)
              .then(cache => cache.put(event.request, responseToCache))

            return response
          })
          .catch(error =>
            console.error('failed to fetch request. Error: ', error)
          )
      )
    )
)

self.addEventListener('activate', event =>
  event.waitUntil(
    caches
      .keys()
      .then(cacheNames =>
        Promise.all(
          cacheNames.map(cacheName => {
            if (cacheAllowlist.indexOf(cacheName) === -1) {
              return caches.delete(cacheName)
            }
          })
        )
      )
  )
)

self.addEventListener('push', event => {
  let payload
  try {
    payload = event.data?.json()
  } catch {}
  const room = typeof payload?.room === 'string' && /^[a-z0-9]{1,32}$/.test(payload.room)
    ? payload.room
    : null

  event.waitUntil(self.registration.showNotification('Domination', {
    body: 'The game changed. Open Domination to check whose turn it is.',
    tag: room === null ? 'domination-update' : `domination-${room}`,
    data: { room },
  }))
})

self.addEventListener('notificationclick', event => {
  const room = event.notification.data?.room
  event.notification.close()
  if (typeof room !== 'string' || !/^[a-z0-9]{1,32}$/.test(room)) return

  event.waitUntil((async () => {
    const target = new URL(self.registration.scope)
    target.hash = `room=${room}`
    const windows = await self.clients.matchAll({ type: 'window', includeUncontrolled: true })
    const existing = windows.find(client =>
      new URL(client.url).origin === self.location.origin)
    if (existing) {
      const focused = existing.url === target.href
        ? existing
        : await existing.navigate(target.href)
      await (focused ?? existing).focus()
    } else {
      await self.clients.openWindow(target.href)
    }
  })())
})
