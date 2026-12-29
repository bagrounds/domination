import { IDBDatabase } from 'fake-indexeddb'

const noCanceler = (cancelError, onCancelerError, onCancelerSuccess) => onCancelerSuccess()

const settled = start => (onError, onSuccess) => {
  start().then(onSuccess, onError)
  return noCanceler
}

export const withoutIndexedDb = () => {
  globalThis.indexedDB = undefined
}

// The database as the release before the learning store made it: version 1,
// with a room's records and generations and nothing else.
export const versionOneDatabaseImpl = name => records => settled(() => new Promise((resolve, reject) => {
  const request = indexedDB.open(name, 1)
  request.onupgradeneeded = () => {
    const database = request.result
    database.createObjectStore('entries', { keyPath: 'key' }).createIndex('room', 'room')
    database.createObjectStore('generations', { keyPath: 'scope' })
  }
  request.onerror = () => reject(request.error)
  request.onsuccess = () => {
    const database = request.result
    const transaction = database.transaction(['entries'], 'readwrite')
    records.forEach(record => transaction.objectStore('entries').put({ ...record, savedAt: 1 }))
    transaction.oncomplete = () => {
      database.close()
      resolve()
    }
    transaction.onabort = () => reject(transaction.error)
  }
}))

export const versionImpl = name => settled(() => new Promise((resolve, reject) => {
  const request = indexedDB.open(name)
  request.onerror = () => reject(request.error)
  request.onsuccess = () => {
    const version = request.result.version
    request.result.close()
    resolve(version)
  }
}))

// Makes every write fail as a full disk does, until the returned effect runs.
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

// What a browser does to a page's connection when it suspends the page.
export const closeUnannounced = connection => () => {
  connection.database.close()
}
