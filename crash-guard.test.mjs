// The boot guard (crash-guard.js): a load after a page that did not end
// normally (iOS killed it and reloaded it) starts in safe mode, a page that
// closed normally or was killed in the background does not, recovery reloads
// are capped, and broken storage never breaks the boot.

import { test } from 'node:test'
import assert from 'node:assert/strict'
import {
  GUARD_KEY,
  MAX_RELOADS,
  RELOAD_WINDOW_MS,
  STALE_MS,
  STARTED_AFTER_MS,
  initCrashGuard,
  judgePrevious,
  planReload,
  readRecord,
} from './crash-guard.js'

function memoryStorage(initial = {}) {
  const data = { ...initial }
  return {
    data,
    getItem: (k) => (k in data ? data[k] : null),
    setItem: (k, v) => {
      data[k] = String(v)
    },
    removeItem: (k) => {
      delete data[k]
    },
  }
}

const throwingStorage = {
  getItem() {
    throw new Error('SecurityError')
  },
  setItem() {
    throw new Error('QuotaExceededError')
  },
}

/** A fake window/document/timer set, with a manual clock. */
function page({ storage = memoryStorage(), start = 1_000_000 } = {}) {
  let clock = start
  const listeners = {}
  const on = (target) => (type, fn) => {
    ;(listeners[`${target}:${type}`] ??= []).push(fn)
  }
  const timeouts = []
  const doc = { hidden: false, addEventListener: on('doc') }
  const win = { addEventListener: on('win') }
  const timers = { setTimeout: (fn, ms) => timeouts.push({ fn, at: clock + ms }) }
  const fire = (key, event = {}) => (listeners[key] ?? []).forEach((fn) => fn(event))
  const advance = (ms) => {
    clock += ms
    for (const t of timeouts.splice(0)) {
      if (t.at <= clock) t.fn()
      else timeouts.push(t)
    }
  }
  const logs = []
  const boot = (channel = null) =>
    initCrashGuard({ storage, now: () => clock, win, doc, timers, channel, waitMs: 0, log: (m) => logs.push(m) })
  return { storage, doc, fire, advance, boot, logs, now: () => clock }
}

test('a first visit starts normally and marks itself as starting', async () => {
  const p = page()
  const guard = await p.boot()
  assert.equal(guard.safeMode, false)
  assert.equal(readRecord(p.storage).phase, 'boot')
  p.advance(STARTED_AFTER_MS)
  assert.equal(readRecord(p.storage).phase, 'run')
})

test('a page killed while running (no pagehide) makes the next load safe', async () => {
  const p = page()
  await p.boot()
  p.advance(STARTED_AFTER_MS + 60_000)
  // iOS kills the content process: no event at all. Safari reloads.
  const next = await p.boot()
  assert.equal(next.safeMode, true)
  assert.equal(next.previous, 'run')
  assert.equal(next.crashes, 1)
  assert.equal(p.logs.length, 1)
})

test('a page killed while still starting makes the next load safe', async () => {
  const p = page()
  await p.boot()
  p.advance(1000)
  const next = await p.boot()
  assert.equal(next.safeMode, true)
  assert.equal(next.previous, 'boot')
})

test('safe mode is for one load: a normal exit of the safe load clears it', async () => {
  const p = page()
  await p.boot()
  assert.equal((await p.boot()).safeMode, true)
  p.fire('win:pagehide')
  const third = await p.boot()
  assert.equal(third.safeMode, false)
  assert.equal(third.crashes, 0)
})

test('crashes in a row are counted', async () => {
  const p = page()
  await p.boot()
  await p.boot()
  assert.equal((await p.boot()).crashes, 2)
})

test('a normal reload or close (pagehide) is not a crash', async () => {
  const p = page()
  await p.boot()
  p.advance(STARTED_AFTER_MS)
  p.fire('win:pagehide')
  assert.equal((await p.boot()).safeMode, false)
})

test('a page killed in the background is not a crash', async () => {
  const p = page()
  await p.boot()
  p.advance(STARTED_AFTER_MS)
  p.doc.hidden = true
  p.fire('doc:visibilitychange')
  assert.equal(readRecord(p.storage).phase, 'hidden')
  assert.equal((await p.boot()).safeMode, false)
})

test('coming back into view marks the page running again', async () => {
  const p = page()
  await p.boot()
  p.doc.hidden = true
  p.fire('doc:visibilitychange')
  p.doc.hidden = false
  p.fire('doc:visibilitychange')
  assert.equal(readRecord(p.storage).phase, 'run')
})

test('a page back from the back/forward cache runs again', async () => {
  const p = page()
  await p.boot()
  p.fire('win:pagehide')
  p.fire('win:pageshow', { persisted: true })
  assert.equal(readRecord(p.storage).phase, 'run')
})

test('a stale record says nothing', async () => {
  assert.equal(judgePrevious({ phase: 'run', at: 0 }, STALE_MS + 1).abnormal, false)
  assert.equal(judgePrevious({ phase: 'run', at: 10 }, 5).abnormal, false)
  assert.equal(judgePrevious({ phase: 'run', at: 0 }, 1000).abnormal, true)
  assert.equal(judgePrevious(null, 1000).abnormal, false)
  assert.equal(judgePrevious({ nonsense: true }, 1000).abnormal, false)
})

test('a garbled record is ignored', async () => {
  const storage = memoryStorage({ [GUARD_KEY]: '{not json' })
  const p = page({ storage })
  assert.equal((await p.boot()).safeMode, false)
  assert.equal(readRecord(storage).phase, 'boot')
})

test('storage that throws never breaks the boot nor asks for safe mode', async () => {
  const p = page({ storage: throwingStorage })
  const guard = await p.boot()
  assert.equal(guard.safeMode, false)
  // Without storage the reloads cannot be counted: none is allowed.
  assert.equal(guard.requestRecoveryReload(), false)
  assert.equal((await page({ storage: null }).boot()).safeMode, false)
})

test('a recovery reload is allowed twice in the window, then refused', async () => {
  const p = page()
  for (let i = 0; i < MAX_RELOADS; i += 1) {
    const guard = await p.boot()
    assert.equal(guard.requestRecoveryReload(), true, `reload ${i + 1}`)
    // The reload's own pagehide must not hide that it was a recovery.
    p.fire('win:pagehide')
    p.advance(10_000)
  }
  const looping = await p.boot()
  assert.equal(looping.safeMode, true, 'a load after a recovery reload is safe')
  assert.equal(looping.requestRecoveryReload(), false)
  p.advance(RELOAD_WINDOW_MS)
  assert.equal((await p.boot()).requestRecoveryReload(), true, 'allowed again once the window has passed')
})

test('planReload keeps only the reloads inside the window', async () => {
  const now = RELOAD_WINDOW_MS * 3
  const plan = planReload([0, now - RELOAD_WINDOW_MS, now - 1, 'x', now + 5], now)
  assert.deepEqual(plan.recent, [now - 1])
  assert.equal(plan.allowed, true)
  assert.equal(planReload([now - 2, now - 1], now).allowed, false)
  assert.equal(planReload(undefined, now, false).allowed, false)
})

/**
 * A stand-in for BroadcastChannel across tabs of one origin: messages reach
 * every other open channel asynchronously. `drop` makes a channel go silent,
 * as a killed page does.
 */
function tabHub() {
  const members = new Set()
  return {
    channel() {
      const listeners = []
      const endpoint = {
        addEventListener: (type, fn) => {
          if (type === 'message') listeners.push(fn)
        },
        postMessage: (data) => {
          for (const other of members) {
            if (other === endpoint) continue
            queueMicrotask(() => other.listeners.forEach((fn) => fn({ data })))
          }
        },
        close: () => members.delete(endpoint),
        listeners,
      }
      members.add(endpoint)
      return endpoint
    },
    drop(endpoint) {
      members.delete(endpoint)
    },
  }
}

test('a second tab opened while the first runs is not a crash', async () => {
  const hub = tabHub()
  const first = page()
  await first.boot(hub.channel())
  first.advance(STARTED_AFTER_MS + 1000)
  const second = page({ storage: first.storage, start: first.now() })
  const guard = await second.boot(hub.channel())
  assert.equal(guard.safeMode, false, 'the first tab is alive and answers')
  assert.equal(guard.crashes, 0)
  assert.equal(second.logs.length, 0)
})

test('a crashed tab reloaded while another tab is open is still safe', async () => {
  const hub = tabHub()
  const crashing = page()
  const crashingChannel = hub.channel()
  await crashing.boot(crashingChannel)
  crashing.advance(STARTED_AFTER_MS + 1000)
  // The record is now owned by the other tab, which stays alive.
  const other = page({ storage: crashing.storage, start: crashing.now() })
  await other.boot(hub.channel())
  // The first tab's content process is killed: it stops answering. Its
  // record was taken over by the live tab, so the crash is not visible.
  hub.drop(crashingChannel)
  const reloaded = page({ storage: crashing.storage, start: crashing.now() })
  assert.equal((await reloaded.boot(hub.channel())).safeMode, false)
})

test('a page killed with no other tab open is safe on reload, even with a channel', async () => {
  const hub = tabHub()
  const p = page()
  const crashingChannel = hub.channel()
  await p.boot(crashingChannel)
  p.advance(STARTED_AFTER_MS + 1000)
  hub.drop(crashingChannel)
  const reloaded = await p.boot(hub.channel())
  assert.equal(reloaded.safeMode, true)
  assert.equal(reloaded.previous, 'run')
})

test('a closing tab does not overwrite the record of a tab that booted after it', async () => {
  const hub = tabHub()
  const older = page()
  await older.boot(hub.channel())
  older.advance(STARTED_AFTER_MS + 1000)
  const newer = page({ storage: older.storage, start: older.now() })
  await newer.boot(hub.channel())
  const ownerBefore = readRecord(older.storage).tab
  older.fire('win:pagehide')
  const after = readRecord(older.storage)
  assert.equal(after.tab, ownerBefore, 'the newer tab still owns the record')
  assert.notEqual(after.phase, 'closed', 'the closing older tab must not mark the newer tab closed')
})

test('judgePrevious does not count a record whose owner tab is alive', () => {
  const record = { phase: 'run', at: 0, tab: 'a' }
  assert.equal(judgePrevious(record, 1000, new Set(['a'])).abnormal, false)
  assert.equal(judgePrevious(record, 1000, new Set(['b'])).abnormal, true)
})
