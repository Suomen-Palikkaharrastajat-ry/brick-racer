// Unit tests for Brick Racer's pre-rendered .ogg/.m4a + Web Audio engine:
// - iOS 'interrupted' and 'suspended' AudioContext resume
// - Format selection (.ogg vs .m4a fallback) and asset existence in public/audio/
// - Gapless music looping, crossfade, buffer release, musicMuted, and lowMemory
// - Pre-rendered SFX buffer playback, procedural fallback, and VoicePool cleanup

import { test } from 'node:test'
import assert from 'node:assert/strict'
import { existsSync, statSync } from 'node:fs'
import {
  createAudioEngine,
  MUSIC_MUTED_KEY,
  MUSIC_TRACKS,
  SFX_FILES,
  SFX_LIMITS,
  readMusicMuted,
  resolveSfxEvent,
  selectAudioExt,
} from './audio.js'

class FakeParam {
  constructor(value = 0) {
    this.value = value
  }
  setValueAtTime(v) {
    this.value = v
  }
  linearRampToValueAtTime(v) {
    this.value = v
  }
  exponentialRampToValueAtTime(v) {
    if (!(v > 0)) throw new RangeError('non-positive exponential ramp')
    this.value = v
  }
  setTargetAtTime(v) {
    this.value = v
  }
  cancelScheduledValues() {}
}

class FakeNode {
  constructor(ctx) {
    this.ctx = ctx
    this.outputs = new Set()
    ctx.created += 1
  }
  connect(dest) {
    if (this.outputs.size === 0) this.ctx.live += 1
    this.outputs.add(dest)
    return dest
  }
  disconnect() {
    if (this.outputs.size > 0) this.ctx.live -= 1
    this.outputs.clear()
  }
}

class FakeSource extends FakeNode {
  constructor(ctx) {
    super(ctx)
    this.startAt = null
    this.stopAt = Infinity
    this.loop = false
    this.buffer = null
    this.onended = null
    this.playbackRate = new FakeParam(1)
    ctx.sources.push(this)
  }
  start(t = 0) {
    this.startAt = t
  }
  stop(t = 0) {
    this.stopAt = Math.max(t, this.ctx.currentTime)
  }
}

class FakeAudioContext {
  constructor() {
    this.currentTime = 0
    this.sampleRate = 4000
    this.state = 'running'
    this.resumed = 0
    this.created = 0
    this.live = 0
    this.sources = []
    this.destination = new FakeNode(this)
  }
  createGain() {
    const n = new FakeNode(this)
    n.gain = new FakeParam(1)
    return n
  }
  createBiquadFilter() {
    const n = new FakeNode(this)
    n.frequency = new FakeParam(350)
    n.Q = new FakeParam(1)
    n.type = 'lowpass'
    return n
  }
  createDynamicsCompressor() {
    const n = new FakeNode(this)
    for (const k of ['threshold', 'knee', 'ratio', 'attack', 'release']) n[k] = new FakeParam(0)
    return n
  }
  createOscillator() {
    const n = new FakeSource(this)
    n.frequency = new FakeParam(440)
    n.type = 'sine'
    return n
  }
  createBufferSource() {
    return new FakeSource(this)
  }
  createBuffer(_ch, len, sr) {
    const data = new Float32Array(len)
    return { duration: len / sr, getChannelData: () => data }
  }
  decodeAudioData(buf) {
    const tag = new TextDecoder().decode(buf)
    return Promise.resolve({ duration: tag.includes('music-') ? 50 : 0.4, tag })
  }
  resume() {
    this.resumed += 1
    this.state = 'running'
    return Promise.resolve()
  }
  suspend() {
    this.state = 'suspended'
    return Promise.resolve()
  }
  advance(dt) {
    this.currentTime += dt
    const due = []
    const keep = []
    for (const s of this.sources) {
      if (s.startAt !== null && s.stopAt <= this.currentTime) due.push(s)
      else keep.push(s)
    }
    this.sources = keep
    for (const s of due) s.onended?.()
  }
}

function withWindow(fn, AC = FakeAudioContext) {
  const before = globalThis.window
  globalThis.window = { AudioContext: AC }
  const restore = () => {
    if (before === undefined) delete globalThis.window
    else globalThis.window = before
  }
  try {
    const out = fn()
    if (out && typeof out.then === 'function') {
      return out.finally(restore)
    }
    restore()
    return out
  } catch (err) {
    restore()
    throw err
  }
}

function fakeContext(state) {
  const ctx = {
    state,
    resumed: 0,
    resume() {
      ctx.resumed += 1
      ctx.state = 'running'
      return Promise.resolve()
    },
  }
  return ctx
}

function mockFetch(urls = []) {
  return (url) => {
    urls.push(url)
    return Promise.resolve({
      ok: true,
      status: 200,
      arrayBuffer: () => Promise.resolve(new TextEncoder().encode(url).buffer),
    })
  }
}

const flush = () => new Promise((r) => setTimeout(r, 15))

test('an iOS-interrupted context is resumed on the next sound', () => {
  withWindow(() => {
    const engine = createAudioEngine(false)
    const ctx = fakeContext('interrupted')
    engine.ctx = ctx
    assert.equal(engine.ensureContext(), ctx)
    assert.equal(ctx.state, 'running')
    assert.equal(ctx.resumed, 1)
  })
})

test('a suspended context is still resumed, a running one is left alone', () => {
  withWindow(() => {
    const engine = createAudioEngine(false)
    const suspended = fakeContext('suspended')
    engine.ctx = suspended
    engine.ensureContext()
    assert.equal(suspended.resumed, 1)
    const running = fakeContext('running')
    engine.ctx = running
    engine.ensureContext()
    assert.equal(running.resumed, 0)
  })
})

test('a resume the browser refuses does not throw', () => {
  withWindow(() => {
    const engine = createAudioEngine(false)
    engine.ctx = { state: 'interrupted', resume: () => Promise.reject(new Error('not allowed')) }
    assert.doesNotThrow(() => engine.ensureContext())
  })
})

test('every declared music track and SFX ships both .ogg and .m4a in public/audio/', () => {
  const ids = [...MUSIC_TRACKS, ...Object.values(SFX_FILES)]
  for (const id of ids) {
    for (const ext of ['ogg', 'm4a']) {
      const path = new URL(`./public/audio/${id}.${ext}`, import.meta.url)
      assert.ok(existsSync(path), `missing public/audio/${id}.${ext}`)
      assert.ok(statSync(path).size > 500, `empty public/audio/${id}.${ext}`)
    }
  }
})

test('selectAudioExt picks ogg when Vorbis is supported and m4a otherwise', () => {
  assert.equal(selectAudioExt({ createElement: () => ({ canPlayType: () => 'probably' }) }), 'ogg')
  assert.equal(selectAudioExt({ createElement: () => ({ canPlayType: () => '' }) }), 'm4a')
  assert.equal(selectAudioExt(null), 'm4a')
})

test('resolveSfxEvent accepts all Brick Racer SFX kinds including fanfare and click', () => {
  for (const kind of ['countdown', 'go', 'checkpoint', 'finish', 'fanfare', 'landing', 'pop', 'smash', 'impact', 'click']) {
    const ev = resolveSfxEvent({ kind, intensity: 0.8 })
    assert.equal(ev.kind, kind)
    assert.equal(ev.file, `sfx-${kind}`)
  }
  assert.equal(resolveSfxEvent('click').kind, 'click')
  assert.equal(resolveSfxEvent({ kind: 'unknown' }), null)
})

test('race music loops gaplessly, crossfades between tracks, and drops old nodes after fade', async () => {
  await withWindow(async () => {
    const fetched = []
    const engine = createAudioEngine(false, { fetchImpl: mockFetch(fetched), ext: 'ogg', baseUrl: './audio/' })
    engine.unlock()
    await flush()
    const ctx = engine.ctx
    const baseline = ctx.live

    engine.updateContinuous({
      active: true,
      windGain: 0.25,
      windHz: 450,
      rumbleGain: 0.2,
      rumbleHz: 110,
      clatterGain: 0.1,
      scrapeGain: 0.05,
    })
    await flush()

    assert.equal(engine.currentMusicId, MUSIC_TRACKS[0])
    assert.ok(fetched.includes(`./audio/${MUSIC_TRACKS[0]}.ogg`))
    const looping = ctx.sources.filter((s) => s.loop && s.buffer?.tag?.includes('music-'))
    assert.equal(looping.length, 1)

    // Crossfade to second track
    engine.setMusicTrack(MUSIC_TRACKS[1])
    await flush()
    assert.equal(engine.currentMusicId, MUSIC_TRACKS[1])
    // Advance past fade-out so old track disconnects cleanly
    ctx.advance(1.2)
    assert.equal(ctx.sources.filter((s) => s.loop && s.buffer?.tag?.includes('music-')).length, 1)

    // Stop racing -> music fades out and returns to baseline live nodes
    engine.updateContinuous({ active: false })
    ctx.advance(1.2)
    assert.equal(engine.currentMusicId, null)
    assert.equal(ctx.live, baseline)
  })
})

test('lowMemory and musicMuted skip music while SFX buffers still play and free nodes', async () => {
  await withWindow(async () => {
    const fetched = []
    const engine = createAudioEngine(false, {
      lowMemory: true,
      fetchImpl: mockFetch(fetched),
      ext: 'm4a',
      baseUrl: './audio/',
    })
    engine.unlock()
    await flush()
    const ctx = engine.ctx
    const baseline = ctx.live

    engine.updateContinuous({ active: true, windGain: 0.3, windHz: 500, rumbleGain: 0.2, rumbleHz: 100, clatterGain: 0, scrapeGain: 0 })
    await flush()
    assert.equal(engine.currentMusicId, null)
    assert.ok(!fetched.some((u) => u.includes('music-')))

    // Pre-rendered SFX buffer plays through sfxPool and frees its nodes on end
    engine.playSfx({ kind: 'smash', intensity: 0.9 })
    assert.equal(engine.sfxPool.size, 1)
    await flush()
    assert.ok(fetched.includes('./audio/sfx-smash.m4a'))
    ctx.advance(1.0)
    assert.equal(engine.sfxPool.size, 0)
    assert.equal(ctx.live, baseline)

    // Rapid SFX spam stays bounded by SFX_LIMITS.maxVoices
    for (let i = 0; i < 30; i++) {
      engine.playSfx({ kind: i % 2 ? 'pop' : 'impact', intensity: 0.8 })
      ctx.advance(0.05)
      assert.ok(engine.sfxPool.size <= SFX_LIMITS.maxVoices)
    }
    ctx.advance(2.0)
    assert.equal(engine.sfxPool.size, 0)
    assert.equal(ctx.live, baseline)
  })
})

test('readMusicMuted defaults to muted (off) and respects saved toggle choice', () => {
  const store = new Map()
  const storage = { getItem: (k) => (store.has(k) ? store.get(k) : null) }
  const broken = {
    getItem() {
      throw new Error('storage blocked')
    },
  }

  assert.equal(readMusicMuted(storage), true)
  assert.equal(readMusicMuted(broken), true)

  store.set(MUSIC_MUTED_KEY, '0')
  assert.equal(readMusicMuted(storage), false)

  store.set(MUSIC_MUTED_KEY, '1')
  assert.equal(readMusicMuted(storage), true)
})

test('setMusicMuted(false) enables race music after starting muted by default', async () => {
  await withWindow(async () => {
    const fetched = []
    const engine = createAudioEngine(false, {
      musicMuted: true,
      fetchImpl: mockFetch(fetched),
      ext: 'm4a',
      baseUrl: './audio/',
    })
    engine.unlock()
    await flush()

    engine.updateContinuous({
      active: true,
      windGain: 0.3,
      windHz: 500,
      rumbleGain: 0.2,
      rumbleHz: 100,
      clatterGain: 0,
      scrapeGain: 0,
    })
    await flush()
    assert.equal(engine.currentMusicId, null)

    engine.setMusicMuted(false)
    engine.updateContinuous({
      active: true,
      windGain: 0.3,
      windHz: 500,
      rumbleGain: 0.2,
      rumbleHz: 100,
      clatterGain: 0,
      scrapeGain: 0,
    })
    await flush()
    assert.equal(engine.currentMusicId, MUSIC_TRACKS[0])

    engine.setMusicMuted(true)
    engine.ctx.advance(0.4)
    assert.equal(engine.currentMusicId, null)
  })
})
