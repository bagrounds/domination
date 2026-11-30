import { IDBFactory, IDBKeyRange, IDBDatabase } from 'fake-indexeddb'

// Each test starts in a browser that has no databases yet.
export const freshBrowser = () => {
  globalThis.indexedDB = new IDBFactory()
  globalThis.IDBKeyRange = IDBKeyRange
}

export const withoutIndexedDb = () => {
  globalThis.indexedDB = undefined
}

const noCanceler = (cancelError, onCancelerError, onCancelerSuccess) => onCancelerSuccess()

const settled = start => (onError, onSuccess) => {
  start().then(onSuccess, onError)
  return noCanceler
}

const requested = request => new Promise((resolve, reject) => {
  request.onsuccess = () => resolve(request.result)
  request.onerror = () => reject(request.error)
})

// A connection as a page that never heard of versionchange would hold it:
// read or written once, then closed.
const once = (name, mode, use) => requested(indexedDB.open(name)).then(database => {
  const transaction = database.transaction(['entries', 'generations'], mode)
  const result = use(transaction)
  return new Promise((resolve, reject) => {
    transaction.oncomplete = () => {
      database.close()
      resolve(result)
    }
    transaction.onabort = () => {
      database.close()
      reject(transaction.error)
    }
  }).then(() => result)
})

// Every stored entry exactly as the database holds it.
export const storedEntriesImpl = name => settled(() =>
  once(name, 'readonly', transaction => requested(transaction.objectStore('entries').getAll())))

export const putAnythingImpl = name => value => settled(() =>
  once(name, 'readwrite', transaction => { transaction.objectStore('entries').put(value) }).then(() => {}))

// What a later version of Domination would leave behind: the same database
// at a schema version this one doesn't know.
export const upgradeBeyondImpl = name => settled(() => new Promise((resolve, reject) => {
  const request = indexedDB.open(name, 99)
  request.onsuccess = () => {
    request.result.close()
    resolve()
  }
  request.onerror = () => reject(request.error)
}))

export const deleteDatabaseImpl = name => settled(() => requested(indexedDB.deleteDatabase(name)).then(() => {}))

export const schemaImpl = name => settled(() => requested(indexedDB.open(name)).then(database => {
  const transaction = database.transaction(['entries'], 'readonly')
  const entries = transaction.objectStore('entries')
  const schema = {
    version: database.version,
    stores: Array.from(database.objectStoreNames),
    entriesKeyPath: String(entries.keyPath),
    entriesIndexes: Array.from(entries.indexNames),
  }
  database.close()
  return schema
}))

// `open` hands out one request that settles only when told to.
export const scriptedBrowser = () => {
  const state = { closed: false }
  const database = {
    close: () => { state.closed = true },
    objectStoreNames: { contains: () => true },
  }
  const request = { result: database, error: null }
  globalThis.indexedDB = { open: () => request }
  return {
    succeed: () => request.onsuccess(),
    block: () => request.onblocked(),
    fail: name => () => {
      request.error = { name, message: 'refused' }
      request.onerror()
    },
    closed: () => state.closed,
  }
}

export const throwingBrowser = name => () => {
  globalThis.indexedDB = {
    open: () => { throw Object.assign(new Error('refused'), { name }) },
  }
}

// What a browser does to a page's connection when it runs out of disk or
// suspends the page: closes it, without telling anyone.
export const closeUnannounced = connection => () => {
  connection.database.close()
}

// A database by Domination's name that something else made.
export const foreignDatabaseImpl = name => settled(() => requested(indexedDB.open(name, 1)).then(database => {
  database.close()
}))

export const refuseWritesAsFull = () => {
  const transaction = IDBDatabase.prototype.transaction
  IDBDatabase.prototype.transaction = function (stores, mode, options) {
    if (mode === 'readwrite') throw Object.assign(new Error('full'), { name: 'QuotaExceededError' })
    return transaction.call(this, stores, mode, options)
  }
  return () => {
    IDBDatabase.prototype.transaction = transaction
  }
}
