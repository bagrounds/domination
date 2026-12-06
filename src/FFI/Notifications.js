const preparedByMailbox = new Map()

const mailboxUrl = base =>
  `${base.replace(/\/+$/, '')}`

const publicKeyUrl = base =>
  `${mailboxUrl(base)}/v1/push/public-key`

const roomSubscriptionsUrl = (base, room) =>
  `${mailboxUrl(base)}/v1/rooms/${encodeURIComponent(room)}/push-subscriptions`

const publicKeyBytes = key => {
  const base64 = key.replace(/-/g, '+').replace(/_/g, '/')
  const decoded = atob(base64.padEnd(Math.ceil(base64.length / 4) * 4, '='))
  return Uint8Array.from(decoded, character => character.charCodeAt(0))
}

const request = async (url, options = {}) => {
  const controller = new AbortController()
  const timer = setTimeout(() => controller.abort(), 4000)
  try {
    return await fetch(url, { cache: 'no-store', signal: controller.signal, ...options })
  } finally {
    clearTimeout(timer)
  }
}

const withTimeout = (promise, milliseconds, message) =>
  new Promise((resolve, reject) => {
    const timer = setTimeout(() => reject(new Error(message)), milliseconds)
    Promise.resolve(promise).then(
      value => {
        clearTimeout(timer)
        resolve(value)
      },
      error => {
        clearTimeout(timer)
        reject(error)
      },
    )
  })

const readableError = error =>
  error instanceof Error ? error.message : String(error)

const supported = () =>
  window.isSecureContext
    && 'serviceWorker' in navigator
    && 'PushManager' in window
    && 'Notification' in window

export const prepareFFI = left => right => base => (onError, onSuccess) => {
  const key = mailboxUrl(base)
  const operation = async () => {
    if (!key) throw new Error('Set a room mailbox URL before enabling Web Push.')
    if (!supported()) throw new Error('Web Push is not available in this browser or page context.')
    const [registration, response] = await Promise.all([
      withTimeout(navigator.serviceWorker.ready, 4000, 'The service worker is not ready yet.'),
      request(publicKeyUrl(key)),
    ])
    if (!response.ok) {
      throw new Error(response.status === 503
        ? 'Web Push is not configured for this mailbox.'
        : `Could not load Web Push settings (HTTP ${response.status}).`)
    }
    const publicKey = (await response.text()).trim()
    if (!publicKey) throw new Error('The mailbox returned an empty Web Push key.')
    preparedByMailbox.set(key, { registration, publicKey })
    return publicKey
  }

  operation()
    .then(publicKey => onSuccess(right(publicKey)))
    .catch(error => onSuccess(left(readableError(error))))

  return (cancelError, onCancelerError, onCancelerSuccess) => onCancelerSuccess()
}

export const enableFFI = left => right => base => room => (onError, onSuccess) => {
  const key = mailboxUrl(base)
  const prepared = preparedByMailbox.get(key)
  const operation = async () => {
    if (!prepared) throw new Error('Notification setup is not ready. Reload and try again.')
    if (Notification.permission === 'denied') {
      throw new Error('Notifications are blocked in this browser’s site settings.')
    }
    const permission = Notification.permission === 'default'
      ? await Notification.requestPermission()
      : Notification.permission
    if (permission !== 'granted') throw new Error('Notification permission was not granted.')

    const existing = await prepared.registration.pushManager.getSubscription()
    const subscription = existing ?? await prepared.registration.pushManager.subscribe({
      userVisibleOnly: true,
      applicationServerKey: publicKeyBytes(prepared.publicKey),
    })
    const response = await request(roomSubscriptionsUrl(key, room), {
      method: 'POST',
      headers: { 'Content-Type': 'application/json' },
      body: JSON.stringify(subscription.toJSON()),
    })
    if (!response.ok) {
      throw new Error(`Could not enable room notifications (HTTP ${response.status}).`)
    }
    return 'Notifications enabled for this room on this device. Every subscribed device in the room receives a nudge.'
  }

  operation()
    .then(message => onSuccess(right(message)))
    .catch(error => onSuccess(left(readableError(error))))

  return (cancelError, onCancelerError, onCancelerSuccess) => onCancelerSuccess()
}

export const disableFFI = left => right => base => room => (onError, onSuccess) => {
  const key = mailboxUrl(base)
  const prepared = preparedByMailbox.get(key)
  const operation = async () => {
    if (!prepared) throw new Error('Notification setup is not ready. Reload and try again.')
    const subscription = await prepared.registration.pushManager.getSubscription()
    if (!subscription) return 'This browser has no Web Push subscription.'

    const response = await request(roomSubscriptionsUrl(key, room), {
      method: 'DELETE',
      headers: { 'Content-Type': 'application/json' },
      body: JSON.stringify(subscription.toJSON()),
    })
    if (!response.ok) {
      throw new Error(`Could not disable room notifications (HTTP ${response.status}).`)
    }
    return 'Notifications disabled for this room on this device. Other rooms can still use this browser subscription.'
  }

  operation()
    .then(message => onSuccess(right(message)))
    .catch(error => onSuccess(left(readableError(error))))

  return (cancelError, onCancelerError, onCancelerSuccess) => onCancelerSuccess()
}
