export const environment_variable = name => () => process.env[name] ?? ''

export const milliseconds_since_start = () => performance.now()

const withConsoleLog = (replacement, action) => {
  const original = console.log
  console.log = replacement
  try {
    return action()
  } finally {
    console.log = original
  }
}

const capturing = action => {
  const captured = []
  const original = console.log
  try {
    const value = withConsoleLog((...values) => { captured.push(values.join(' ')) }, action)
    return { value, captured }
  } catch (error) {
    captured.forEach(line => original(line))
    throw error
  }
}

export const capturing_console_log = action => () =>
  process.env.TEST_VERBOSE ? { value: action(), captured: [] } : capturing(action)
