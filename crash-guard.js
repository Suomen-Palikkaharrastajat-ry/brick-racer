// A boot guard for the page being killed and reloaded by the browser. iOS
// Safari kills the web content process of a page that uses too much memory
// (WebGL buffers, audio) and then reloads it; a page that runs out of memory
// the same way on every load would then crash over and over.
//
// The page keeps a small record in localStorage of where it is: starting
// (`boot`), running (`run`), out of sight (`hidden`), closed normally
// (`closed`, on `pagehide`), or reloading on purpose after its graphics were
// lost (`recovering`, see webgl-recovery.js). A load that finds the record
// still at `boot`, `run` or `recovering` knows the previous page did not end
// normally, and starts in a safe mode for that one load: lighter graphics
// (see main.js). A page killed while hidden (`hidden`) is the browser
// tidying up the background, not a crash, and starts normally.
//
// The record is shared by every tab of the origin. A load first asks the other
// open tabs (BroadcastChannel) which of them are alive; a record owned by a tab
// that answers is another live tab's, not a crash. A killed page never answers,
// so a reload of a crashed page still starts in safe mode.
//
// localStorage (not sessionStorage) because a home-screen app killed by iOS
// comes back as a new session. Storage may be missing or throw (private mode,
// full quota): the guard then never asks for safe mode, and never fails.

export const GUARD_KEY = 'palikkakehys.racer.session'
export const GUARD_CHANNEL = 'palikkakehys.racer.guard'

/** A record older than this (ms) says nothing about this load. */
export const STALE_MS = 24 * 60 * 60 * 1000

/** Recovery reloads allowed within `RELOAD_WINDOW_MS` before giving up. */
export const MAX_RELOADS = 2

/** The window (ms) recovery reloads are counted in. */
export const RELOAD_WINDOW_MS = 5 * 60 * 1000

/** How long (ms) a load must run before it counts as started. */
export const STARTED_AFTER_MS = 5000

/** How long (ms) a load waits for other open tabs to answer its ping. */
export const LIVENESS_MS = 150

const ABNORMAL = new Set(['boot', 'run', 'recovering'])

function defaultStorage() {
  try {
    return globalThis.localStorage ?? null
  } catch {
    return null
  }
}

function defaultChannel() {
  try {
    return typeof BroadcastChannel === 'function' ? new BroadcastChannel(GUARD_CHANNEL) : null
  } catch {
    return null
  }
}

function newTabId() {
  try {
    if (globalThis.crypto?.randomUUID) return globalThis.crypto.randomUUID()
  } catch {
    // Fall through to the random id below.
  }
  return `${Date.now().toString(36)}-${Math.random().toString(36).slice(2)}`
}

/** The stored record, or null when there is none or it cannot be read. */
export function readRecord(storage = defaultStorage()) {
  try {
    const raw = storage?.getItem(GUARD_KEY)
    if (!raw) return null
    const parsed = JSON.parse(raw)
    return parsed && typeof parsed === 'object' ? parsed : null
  } catch {
    return null
  }
}

/** Store a record. Returns whether it was stored. */
export function writeRecord(record, storage = defaultStorage()) {
  try {
    if (!storage) return false
    storage.setItem(GUARD_KEY, JSON.stringify(record))
    return true
  } catch {
    return false
  }
}

/**
 * Judge the previous page from its record (pure). Returns
 * `{ abnormal, phase, crashes }`: whether it ended without a normal exit,
 * the phase it was in, and how many loads in a row have ended so. A record
 * whose owner tab is in `liveTabs` (a Set of tab ids that answered) belongs
 * to a tab still open, so it is not a crash.
 */
export function judgePrevious(record, now, liveTabs = new Set()) {
  if (!record || typeof record.phase !== 'string') return { abnormal: false, phase: null, crashes: 0 }
  const at = Number(record.at)
  const fresh = Number.isFinite(at) && now - at >= 0 && now - at < STALE_MS
  const alive = liveTabs.has(record.tab)
  const abnormal = fresh && ABNORMAL.has(record.phase) && !alive
  const before = Number.isInteger(record.crashes) && record.crashes > 0 ? record.crashes : 0
  return { abnormal, phase: record.phase, crashes: abnormal ? before + 1 : 0 }
}

/**
 * Recovery reload times (ms) still inside the window, and whether one more
 * reload is allowed (pure). Without working storage `allowed` is false: a
 * page that cannot count its reloads must not reload by itself at all.
 */
export function planReload(reloads, now, storageWorks = true) {
  const recent = (Array.isArray(reloads) ? reloads : []).filter(
    (t) => Number.isFinite(t) && now - t >= 0 && now - t < RELOAD_WINDOW_MS,
  )
  return { recent, allowed: storageWorks && recent.length < MAX_RELOADS }
}

/**
 * Start the guard for this load: ask the other open tabs which are alive,
 * judge the previous page, then mark this one as starting and follow it (`run`
 * once it has run `STARTED_AFTER_MS`, `hidden` / `run` with its visibility,
 * `closed` on `pagehide`). Resolves to
 * `{ safeMode, previous, crashes, requestRecoveryReload }`.
 *
 * `requestRecoveryReload()` marks the page as `recovering` (so the next load
 * starts in safe mode) and returns true when a reload is allowed (fewer than
 * `MAX_RELOADS` in `RELOAD_WINDOW_MS`); the caller then reloads.
 */
export async function initCrashGuard({
  storage = defaultStorage(),
  now = () => Date.now(),
  win = globalThis,
  doc = globalThis.document,
  timers = globalThis,
  log = console.warn,
  channel = defaultChannel(),
  waitMs = LIVENESS_MS,
} = {}) {
  const tab = newTabId()
  const previous = readRecord(storage)

  // Other tabs answer a ping with their own tab id; collect them for `waitMs`.
  const live = new Set()
  try {
    channel?.addEventListener?.('message', (event) => {
      const message = event?.data
      if (message?.type === 'ping') channel.postMessage({ type: 'here', tab })
      else if (message?.type === 'here' && typeof message.tab === 'string') live.add(message.tab)
    })
    channel?.postMessage?.({ type: 'ping' })
  } catch {
    // Without the channel every other record is judged as a crash, as before.
  }
  await new Promise((resolve) => globalThis.setTimeout(resolve, waitMs))

  const verdict = judgePrevious(previous, now(), live)
  let record = {
    phase: 'boot',
    at: now(),
    tab,
    crashes: verdict.crashes,
    reloads: planReload(previous?.reloads, now()).recent,
  }
  const storageWorks = writeRecord(record, storage)

  // The record is shared: a tab that booted after this one owns it now, and
  // this tab must not overwrite its phase.
  const owned = () => readRecord(storage)?.tab === tab

  const set = (phase) => {
    // A reload asked for after lost graphics stays `recovering`: the
    // `pagehide` of that reload must not make it look like a normal exit.
    if (record.phase === 'recovering') return
    if (!owned()) return
    record = { ...record, phase, at: now() }
    writeRecord(record, storage)
  }

  if (verdict.abnormal) {
    try {
      log(
        `[brick-racer] The previous page did not end normally (it was ${verdict.phase === 'boot' ? 'starting' : verdict.phase === 'recovering' ? 'reloading after lost graphics' : 'running'}): starting in safe mode.`,
      )
    } catch {
      // Logging must not break the boot.
    }
  }

  try {
    timers.setTimeout?.(() => {
      if (record.phase === 'boot') set(doc?.hidden ? 'hidden' : 'run')
    }, STARTED_AFTER_MS)
    doc?.addEventListener?.('visibilitychange', () => {
      if (record.phase === 'boot' && !doc.hidden) return
      set(doc.hidden ? 'hidden' : 'run')
    })
    win?.addEventListener?.('pagehide', () => set('closed'))
    win?.addEventListener?.('pageshow', (event) => {
      // Back from the back/forward cache: the same page runs on.
      if (event?.persisted) set(doc?.hidden ? 'hidden' : 'run')
    })
  } catch {
    // Without the hooks the guard may over-report; it only picks safe mode.
  }

  const requestRecoveryReload = () => {
    const plan = planReload(record.reloads, now(), storageWorks)
    if (!plan.allowed) return false
    record = { ...record, phase: 'recovering', at: now(), reloads: [...plan.recent, now()] }
    return writeRecord(record, storage)
  }

  return { safeMode: verdict.abnormal, previous: verdict.phase, crashes: verdict.crashes, requestRecoveryReload }
}
