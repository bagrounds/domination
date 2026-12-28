// The game database: IndexedDB, behind three operations that each run in one
// transaction. A transaction reports success only when it completes, never
// when a single request does, and every failure is data, not an exception.
//
// Inside a transaction nothing waits on a promise or a timer: a transaction
// commits as soon as it has no request left, so all work happens in request
// callbacks.
const entriesStore = 'entries'
const generationsStore = 'generations'
const roomIndex = 'room'
const bothStores = [entriesStore, generationsStore]
const learningStore = 'learning'
const everyStore = [...bothStores, learningStore]

// One step per schema version: step n takes a database from version n to
// n + 1. Never edit a step that has shipped; append the next one.
const upgrades = [
  database => {
    database.createObjectStore(entriesStore, { keyPath: 'key' }).createIndex(roomIndex, roomIndex)
    database.createObjectStore(generationsStore, { keyPath: 'scope' })
  },
  database => {
    database.createObjectStore(learningStore, { keyPath: 'key' })
  },
]

const failure = (name, message) => ({ name, message })

const failureOf = e => failure(
  e && e.name ? String(e.name) : 'Error',
  e && e.message !== undefined ? String(e.message) : String(e))

const noCanceler = (cancelError, onCancelerError, onCancelerSuccess) => onCancelerSuccess()

const isText = value => typeof value === 'string'

// Stored values are checked before PureScript trusts their types.
const isRecord = record => record !== null && typeof record === 'object'
  && isText(record.key) && isText(record.room) && isText(record.value)

const isGeneration = entry => entry !== null && typeof entry === 'object'
  && isText(entry.scope) && Number.isInteger(entry.generation)

const recordOf = ({ key, room, value }) => ({ key, room, value })

const generationOf = ({ scope, generation }) => ({ scope, generation })

// Another page asked to upgrade or delete the database: let it, and stop
// using this connection for good.
const supersede = connection => () => {
  connection.superseded = true
  connection.database.close()
  connection.listeners.forEach(listener => listener())
}

const connectionOf = database => {
  const connection = { database, superseded: false, listeners: [] }
  database.onversionchange = supersede(connection)
  return connection
}

const page = { opening: null, connection: null, reopening: false }

// Gives up a connection that stopped working, so the page opens another.
export const discard = connection => () => {
  connection.database.onversionchange = null
  try {
    connection.database.close()
  } catch (_) {}
  if (page.connection === connection) {
    page.opening = null
    page.connection = null
    page.reopening = true
  }
}

// An origin can be shared: something else may have made a database by this
// name. It is left alone.
const hasStores = database => everyStore.every(store => database.objectStoreNames.contains(store))

// Settles once: with the database, or with why it didn't open. A database
// that opens after its request was given up on is closed again.
const openDatabase = (databaseName, timeoutMs) => new Promise((resolve, reject) => {
  if (typeof indexedDB === 'undefined' || indexedDB === null) {
    reject(failure('NotSupportedError', 'IndexedDB is not available in this browser'))
    return
  }
  const state = { settled: false, timer: null }
  const settle = finish => {
    if (state.settled) return
    state.settled = true
    clearTimeout(state.timer)
    finish()
  }
  const request = indexedDB.open(databaseName, upgrades.length)
  state.timer = setTimeout(
    () => settle(() => reject(failure('TimeoutError', `IndexedDB did not open within ${timeoutMs} ms`))),
    timeoutMs)
  request.onupgradeneeded = ({ oldVersion }) =>
    upgrades.slice(oldVersion).forEach(upgrade => upgrade(request.result))
  request.onblocked = () =>
    settle(() => reject(failure('BlockedError', 'another tab is using an older version of the database')))
  request.onerror = () => settle(() => reject(request.error))
  request.onsuccess = () => {
    const database = request.result
    if (state.settled) database.close()
    else if (hasStores(database)) settle(() => resolve(connectionOf(database)))
    else {
      database.close()
      settle(() => reject(failure('NotFoundError', `the database '${databaseName}' is not Domination's: it lacks its stores`)))
    }
  }
})

export const openImpl = databaseName => timeoutMs => left => right => (onError, onSuccess) => {
  Promise.resolve().then(() => openDatabase(databaseName, timeoutMs)).then(
    connection => onSuccess(right(connection)),
    e => onSuccess(left(failureOf(e))))
  return noCanceler
}

const remember = connection => {
  page.connection = connection
  return connection
}

// A page that never opened the database keeps that failure until it
// reloads; one that lost a working connection asks again each time.
const forgetWhenReopening = failure => {
  if (page.reopening) page.opening = null
  return failure
}

// One connection per page: every caller shares the first open, until the
// page reloads or the connection is discarded.
export const connectImpl = databaseName => timeoutMs => left => right => (onError, onSuccess) => {
  page.opening = page.opening || new Promise(resolve => openImpl(databaseName)(timeoutMs)(
    failure => left(forgetWhenReopening(failure)))(
    connection => right(remember(connection)))(onError, resolve))
  page.opening.then(onSuccess)
  return noCanceler
}

export const onSuperseded = connection => listener => () => {
  connection.listeners.push(listener)
}

// Runs `body` in one transaction over `stores` and settles when the
// transaction does. `body` returns a function giving the result once the
// transaction completed.
const transact = (connection, stores, mode, options, left, right, body) => (onError, onSuccess) => {
  const state = { settled: false, abandoned: false }
  const settle = result => {
    if (state.settled) return
    state.settled = true
    onSuccess(result)
  }
  try {
    const transaction = connection.database.transaction(stores, mode, options)
    const result = body(transaction, () => {
      state.abandoned = true
      transaction.abort()
    })
    transaction.oncomplete = () => settle(right(result(state.abandoned)))
    transaction.onabort = () => settle(state.abandoned
      ? right(result(state.abandoned))
      : left(failureOf(transaction.error || failure('AbortError', 'the transaction was aborted'))))
  } catch (e) {
    settle(left(failureOf(e)))
  }
  return noCanceler
}

// Calls `done` with the stored records at `keys`, once every read is back.
const getEach = (store, keys, done) => {
  const state = { waiting: keys.length, found: [] }
  if (keys.length === 0) done(state.found)
  keys.forEach(key => {
    const request = store.get(key)
    request.onsuccess = () => {
      if (isRecord(request.result)) state.found.push(recordOf(request.result))
      state.waiting -= 1
      if (state.waiting === 0) done(state.found)
    }
  })
}

const commitNow = transaction => {
  if (typeof transaction.commit === 'function') transaction.commit()
}

// Reads every generation and the records at `readKeys()`, asks `decide` what
// to write, and writes it, all in one read-write transaction: no other page
// can change these stores between the read and the write. `readKeys` and
// `decide` run inside the transaction, synchronously.
export const reviseImpl = connection => durability => readKeys => decide => outcomes => left => right =>
  transact(connection, bothStores, 'readwrite', { durability }, left, right, (transaction, abandon) => {
    const entries = transaction.objectStore(entriesStore)
    const generations = transaction.objectStore(generationsStore)
    const allGenerations = generations.getAll()
    allGenerations.onsuccess = () => getEach(entries, readKeys(), records => {
      const { commit, revision } = decide({
        records,
        generations: allGenerations.result.filter(isGeneration).map(generationOf),
      })()
      if (!commit) {
        abandon()
        return
      }
      const savedAt = Date.now()
      revision.puts.forEach(record => entries.put({ ...recordOf(record), savedAt }))
      revision.deletes.forEach(key => entries.delete(key))
      revision.generations.forEach(generation => generations.put(generationOf(generation)))
      // Without this the commit waits for every request's callback; a page
      // closed in between would lose the write.
      commitNow(transaction)
    })
    return abandoned => abandoned ? outcomes.abandoned : outcomes.committed
  })

// The records of the rooms in `scopes` and at `keys`, with every generation,
// all as of one moment.
export const readImpl = connection => ({ scopes, keys }) => left => right =>
  transact(connection, bothStores, 'readonly', {}, left, right, transaction => {
    const entries = transaction.objectStore(entriesStore)
    const found = { records: [], generations: [] }
    const collect = records => {
      found.records = found.records.concat(records.filter(isRecord).map(recordOf))
    }
    const allGenerations = transaction.objectStore(generationsStore).getAll()
    allGenerations.onsuccess = () => {
      found.generations = allGenerations.result.filter(isGeneration).map(generationOf)
    }
    scopes.forEach(scope => {
      const request = entries.index(roomIndex).getAll(IDBKeyRange.only(scope))
      request.onsuccess = () => collect(request.result)
    })
    getEach(entries, keys, collect)
    return () => found
  })

// Every record's key, room and size, one record at a time, so listing a
// large database never holds all of its values at once.
export const listImpl = connection => left => right =>
  transact(connection, bothStores, 'readonly', {}, left, right, transaction => {
    const listed = []
    const walk = transaction.objectStore(entriesStore).openCursor()
    walk.onsuccess = () => {
      const cursor = walk.result
      if (!cursor) return
      if (isRecord(cursor.value)) {
        const { key, room, value } = cursor.value
        listed.push({ key, room, size: key.length + value.length })
      }
      cursor.continue()
    }
    return () => listed
  })

// Every room the database holds anything of, each with its records at the
// keys `keysOf` names for it and when they were last written. Rooms are
// found by walking the room index's keys, so no other record is read.
export const roomsImpl = just => nothing => connection => keysOf => left => right =>
  transact(connection, bothStores, 'readonly', {}, left, right, transaction => {
    const entries = transaction.objectStore(entriesStore)
    const rooms = []
    const keptRecord = ({ key, value, savedAt }) =>
      ({ key, value, savedAt: Number.isFinite(savedAt) ? just(savedAt) : nothing })
    const walk = entries.index(roomIndex).openKeyCursor(null, 'nextunique')
    walk.onsuccess = () => {
      const cursor = walk.result
      if (!cursor) return
      const room = cursor.key
      if (isText(room)) {
        const records = []
        rooms.push({ room, records })
        keysOf(room).forEach(key => {
          const request = entries.get(key)
          request.onsuccess = () => {
            const record = request.result
            if (isRecord(record) && record.room === room) records.push(keptRecord(record))
          }
        })
      }
      cursor.continue()
    }
    return () => rooms
  })

// What the Learning Bot keeps: its model, the Learning tab's settings and
// one record per lesson, each a key and a JSON text.
const isKept = record => record !== null && typeof record === 'object'
  && isText(record.key) && isText(record.value)

const keptOf = ({ key, value }) => ({ key, value })

export const readLearningImpl = connection => left => right =>
  transact(connection, [learningStore], 'readonly', {}, left, right, transaction => {
    const found = { records: [] }
    const all = transaction.objectStore(learningStore).getAll()
    all.onsuccess = () => {
      found.records = all.result.filter(isKept).map(keptOf)
    }
    return () => found.records
  })

export const writeLearningImpl = connection => durability => ({ puts, deletes }) => written => left => right =>
  transact(connection, [learningStore], 'readwrite', { durability }, left, right, transaction => {
    const kept = transaction.objectStore(learningStore)
    puts.forEach(record => kept.put(keptOf(record)))
    deletes.forEach(key => kept.delete(key))
    commitNow(transaction)
    return () => written
  })

export const clearLearningImpl = connection => cleared => left => right =>
  transact(connection, [learningStore], 'readwrite', {}, left, right, transaction => {
    transaction.objectStore(learningStore).clear()
    commitNow(transaction)
    return () => cleared
  })

// Flushes run from a microtask: after the code that saved, before anything
// else the browser has queued.
export const defer = effect => () => {
  Promise.resolve().then(effect)
}
