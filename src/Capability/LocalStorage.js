// Every step can throw: reading `window.localStorage` when storage is blocked,
// and `getItem` / `setItem` when it is unavailable or full.
const failureOf = e => ({
  name: e && e.name ? String(e.name) : 'Error',
  message: e && e.message !== undefined ? String(e.message) : String(e),
})

export const setItemFFI = left => right => key => value => () => {
  try {
    window.localStorage.setItem(key, value)
    return right
  } catch (e) {
    return left(failureOf(e))
  }
}

export const getItemFFI = left => right => just => nothing => key => () => {
  try {
    const item = window.localStorage.getItem(key)
    return right(item === null ? nothing : just(item))
  } catch (e) {
    return left(failureOf(e))
  }
}

// Every entry, or none when localStorage can't be read at all.
export const entries = () => {
  try {
    const storage = window.localStorage
    return Array.from({ length: storage.length }, (_, i) => storage.key(i))
      .filter(name => name !== null)
      .map(name => ({ name, value: storage.getItem(name) }))
      .filter(({ value }) => value !== null)
  } catch (_) {
    return []
  }
}

// Removes an entry only while it still holds `value`, so a value written
// since is never lost; tells whether it removed anything.
export const removeIfUnchanged = name => value => () => {
  try {
    const unchanged = window.localStorage.getItem(name) === value
    if (unchanged) window.localStorage.removeItem(name)
    return unchanged
  } catch (_) {
    return false
  }
}
