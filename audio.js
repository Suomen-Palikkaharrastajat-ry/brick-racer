/**
 * Brick Racer Web Audio engine: pre-rendered seamless .ogg/.m4a music loops
 * and layered SFX buffers (Aarrekartta architecture) paired with smooth,
 * non-fatiguing continuous speed/surface telemetry modulation.
 *
 * Memory discipline:
 * - Only small SFX buffers stay cached in memory once decoded.
 * - At most one music track stays decoded while playing (two briefly during a
 *   crossfade); once faded out, its nodes and buffer reference are dropped.
 * - In crash-guard safe mode (`lowMemory: true`), music is skipped while SFX
 *   and continuous vehicle telemetry keep working.
 */

import {
  BaseAudioEngine,
  VoicePool,
  attachUiClickSfx,
  attachVisibilitySuspend,
  createNoiseLoop,
  isDocumentHidden,
} from './vendor/packages/brick-frame-game/runtime/audio-engine.js'

export const MUSIC_MUTED_KEY = 'palikkakehys.racer.musicMuted'

/**
 * Read the saved music-mute preference. Unlike effects, Brick Racer's music
 * starts muted (off) by default until the player explicitly switches it on
 * (`'0'` in storage). Blocked or missing storage keeps music off.
 */
export function readMusicMuted(
  storage = typeof window !== 'undefined' ? window.localStorage : undefined,
) {
  try {
    return storage?.getItem(MUSIC_MUTED_KEY) !== '0'
  } catch {
    return true
  }
}

export const MUSIC_TRACKS = ['music-racer-sprint', 'music-racer-alpine']

export const SFX_FILES = {
  countdown: 'sfx-countdown',
  go: 'sfx-go',
  checkpoint: 'sfx-checkpoint',
  finish: 'sfx-finish',
  fanfare: 'sfx-fanfare',
  landing: 'sfx-landing',
  pop: 'sfx-pop',
  smash: 'sfx-smash',
  impact: 'sfx-impact',
  click: 'sfx-click',
}

export const MUSIC_LEVEL = 0.34
export const SFX_LEVEL = 0.88
export const TELEMETRY_LEVEL = 0.72
export const MUSIC_FADE = 0.8
const MUSIC_ROTATE_AFTER = 6

export const SFX_LIMITS = {
  maxVoices: 12,
  perKind: {
    countdown: 1,
    go: 1,
    checkpoint: 2,
    finish: 1,
    fanfare: 1,
    landing: 2,
    pop: 3,
    smash: 3,
    impact: 3,
    click: 2,
  },
  minInterval: {
    landing: 0.08,
    pop: 0.04,
    smash: 0.06,
    impact: 0.06,
    click: 0.05,
  },
}

const PITCH_VARIATION = {
  landing: 0.06,
  pop: 0.08,
  smash: 0.07,
  impact: 0.07,
  click: 0.03,
}

const SFX_PRIORITY = {
  finish: 3,
  fanfare: 3,
  go: 3,
  countdown: 2,
  checkpoint: 2,
  smash: 2,
  impact: 2,
  landing: 1,
  pop: 1,
  click: 1,
}

export function selectAudioExt(doc = globalThis.document) {
  try {
    return doc?.createElement?.('audio')?.canPlayType?.('audio/ogg; codecs="vorbis"') ? 'ogg' : 'm4a'
  } catch {
    return 'm4a'
  }
}

export function defaultAudioBaseUrl() {
  const base = (typeof import.meta !== 'undefined' && import.meta.env?.BASE_URL) || './'
  return `${base.endsWith('/') ? base : `${base}/`}audio/`
}

export function resolveSfxEvent(event) {
  if (!event) return null
  const kind = typeof event === 'string' ? event : event.kind ?? event.type
  if (typeof kind !== 'string' || !(kind in SFX_FILES)) return null
  const raw = typeof event === 'object' && typeof event.intensity === 'number' ? event.intensity : 0.75
  const intensity = Math.max(0.1, Math.min(1.0, Number.isFinite(raw) ? raw : 0.75))
  return { kind, file: SFX_FILES[kind], intensity }
}

function createFilteredOscLoop(ctx, destination, { oscType, oscFreq, filterType, filterFreq, Q }) {
  const osc = ctx.createOscillator()
  osc.type = oscType
  osc.frequency.value = oscFreq
  const filter = ctx.createBiquadFilter()
  filter.type = filterType
  filter.frequency.value = filterFreq
  if (typeof Q === 'number') filter.Q.value = Q
  const level = ctx.createGain()
  level.gain.value = 0
  osc.connect(filter)
  filter.connect(level)
  level.connect(destination)
  osc.start()
  return { osc, filter, level }
}

function playFallbackTone(ctx, dest, kind, intensity) {
  const now = ctx.currentTime
  const nodes = []
  const sources = []
  const tone = (freq, dur, delay = 0, type = 'triangle', peak = 0.22) => {
    const t = now + delay
    const osc = ctx.createOscillator()
    const g = ctx.createGain()
    osc.type = type
    osc.frequency.setValueAtTime(freq, t)
    g.gain.setValueAtTime(0.0001, t)
    g.gain.exponentialRampToValueAtTime(Math.max(0.0002, peak), t + 0.01)
    g.gain.exponentialRampToValueAtTime(0.0001, t + dur)
    osc.connect(g)
    g.connect(dest)
    osc.start(t)
    osc.stop(t + dur + 0.02)
    nodes.push(osc, g)
    sources.push(osc)
  }

  switch (kind) {
    case 'countdown':
      tone(440, 0.16, 0, 'sine', 0.22)
      break
    case 'go':
      tone(880, 0.3, 0, 'triangle', 0.28)
      break
    case 'checkpoint':
      tone(587.33, 0.14, 0, 'triangle', 0.2)
      tone(880, 0.22, 0.1, 'triangle', 0.22)
      break
    case 'finish':
      tone(523.25, 0.16, 0, 'triangle', 0.22)
      tone(659.25, 0.16, 0.1, 'triangle', 0.22)
      tone(783.99, 0.18, 0.2, 'triangle', 0.24)
      tone(1046.5, 0.4, 0.3, 'triangle', 0.28)
      break
    case 'fanfare':
      tone(523.25, 0.18, 0.06, 'triangle', 0.2)
      tone(783.99, 0.2, 0.22, 'triangle', 0.22)
      tone(1046.5, 0.5, 0.4, 'triangle', 0.26)
      break
    case 'landing':
      tone(90 + intensity * 30, 0.15, 0, 'sine', 0.3 * intensity)
      break
    case 'pop':
      tone(950, 0.05, 0, 'square', 0.12)
      tone(620, 0.07, 0.03, 'triangle', 0.14)
      break
    case 'smash':
      tone(140, 0.12, 0, 'sawtooth', 0.18 * intensity)
      tone(1180, 0.04, 0, 'square', 0.1 * intensity)
      tone(860, 0.05, 0.05, 'triangle', 0.12 * intensity)
      break
    case 'impact':
      tone(110, 0.16, 0, 'sawtooth', 0.22 * intensity)
      tone(740, 0.06, 0.01, 'triangle', 0.16 * intensity)
      break
    case 'click':
      tone(1500, 0.03, 0, 'sine', 0.08)
      break
    default:
      break
  }
  return { nodes, sources }
}

export function createAudioEngine(initialMuted = false, options = {}) {
  const {
    lowMemory = false,
    musicMuted = false,
    baseUrl = defaultAudioBaseUrl(),
    fetchImpl = typeof globalThis.fetch === 'function' ? globalThis.fetch.bind(globalThis) : null,
    ext = selectAudioExt(),
  } = options

  const engine = new BaseAudioEngine(initialMuted)
  engine.lowMemory = Boolean(lowMemory)
  engine.musicMuted = Boolean(musicMuted)
  engine.audioExt = ext
  engine.audioBaseUrl = baseUrl

  const sfxPool = new VoicePool(SFX_LIMITS)
  engine.sfxPool = sfxPool

  let telemetryBus = null
  let musicBus = null
  let sfxBus = null

  let wind = null
  let rumble = null
  let clatter = null
  let scrape = null

  // Pre-rendered audio buffer state
  const sfxBuffers = new Map() // fileId -> AudioBuffer
  const sfxLoading = new Map() // fileId -> Promise<AudioBuffer>
  let wantedMusic = null
  let currentMusic = null // { id, source, gain }
  let musicLoad = null // { id, promise }
  let trackIndex = 0
  let musicStoppedAt = -Infinity
  let prefetched = false

  function fetchAudioBuffer(id) {
    if (!engine.ctx || !fetchImpl || typeof engine.ctx.decodeAudioData !== 'function') {
      return Promise.reject(new Error('Audio buffer loading unavailable'))
    }
    const url = `${baseUrl}${id}.${ext}`
    return Promise.resolve()
      .then(() => fetchImpl(url))
      .then((res) => {
        if (!res || !res.ok) throw new Error(`${id}: HTTP ${res?.status ?? 'err'}`)
        return res.arrayBuffer()
      })
      .then((data) => engine.ctx.decodeAudioData(data))
  }

  function loadSfxBuffer(fileId) {
    if (sfxBuffers.has(fileId)) return Promise.resolve(sfxBuffers.get(fileId))
    if (!sfxLoading.has(fileId)) {
      const p = fetchAudioBuffer(fileId)
        .then((buf) => {
          sfxBuffers.set(fileId, buf)
          sfxLoading.delete(fileId)
          return buf
        })
        .catch((err) => {
          sfxLoading.delete(fileId)
          throw err
        })
      sfxLoading.set(fileId, p)
    }
    return sfxLoading.get(fileId)
  }

  function prefetchCoreSfx() {
    if (prefetched || engine.lowMemory || !fetchImpl || !engine.ctx || typeof engine.ctx.decodeAudioData !== 'function') return
    prefetched = true
    for (const fileId of Object.values(SFX_FILES)) {
      loadSfxBuffer(fileId).catch(() => {
        // Fallback synthesis covers any unavailable asset silently.
      })
    }
  }

  function loadMusicBuffer(id) {
    if (!musicLoad || musicLoad.id !== id) {
      const promise = fetchAudioBuffer(id)
      musicLoad = { id, promise }
      promise.catch(() => {
        if (musicLoad && musicLoad.promise === promise) musicLoad = null
      })
    }
    return musicLoad.promise
  }

  function stopCurrentMusic(fadeSec = MUSIC_FADE) {
    if (!currentMusic || !engine.ctx) {
      currentMusic = null
      engine.currentMusicId = null
      return
    }
    const old = currentMusic
    currentMusic = null
    engine.currentMusicId = null
    const now = engine.ctx.currentTime
    try {
      old.gain.gain.cancelScheduledValues?.(now)
      old.gain.gain.setValueAtTime(old.gain.gain.value, now)
      old.gain.gain.linearRampToValueAtTime(0, now + fadeSec)
    } catch {
      // Fake or closed context.
    }
    const cleanup = () => {
      try {
        old.source.disconnect()
      } catch {}
      try {
        old.gain.disconnect()
      } catch {}
    }
    old.source.onended = cleanup
    try {
      old.source.stop(now + fadeSec + 0.05)
    } catch {
      cleanup()
    }
  }

  function startMusic(id) {
    wantedMusic = id
    if (!id || engine.muted || engine.musicMuted || engine.lowMemory || !engine.ctx || !musicBus) {
      return
    }
    if (currentMusic && currentMusic.id === id) return
    loadMusicBuffer(id)
      .then((buffer) => {
        if (wantedMusic !== id || engine.muted || engine.musicMuted || engine.lowMemory || !engine.ctx || !musicBus) {
          if (musicLoad && musicLoad.id === id) musicLoad = null
          return
        }
        if (currentMusic && currentMusic.id === id) {
          if (currentMusic.source.buffer !== buffer && musicLoad && musicLoad.id === id) musicLoad = null
          return
        }
        stopCurrentMusic(MUSIC_FADE)
        const now = engine.ctx.currentTime
        const source = engine.ctx.createBufferSource()
        source.buffer = buffer
        source.loop = true
        const gain = engine.ctx.createGain()
        gain.gain.setValueAtTime(0, now)
        gain.gain.linearRampToValueAtTime(1, now + MUSIC_FADE)
        source.connect(gain)
        gain.connect(musicBus)
        source.start(now)
        currentMusic = { id, source, gain }
        engine.currentMusicId = id
      })
      .catch(() => {
        // Offline or missing audio asset: game stays playable without music.
      })
  }

  function stopMusic(fadeSec = MUSIC_FADE) {
    if (wantedMusic !== null && engine.ctx) {
      musicStoppedAt = engine.ctx.currentTime
    }
    wantedMusic = null
    musicLoad = null
    stopCurrentMusic(fadeSec)
  }

  engine.currentMusicId = null
  engine.setMusicTrack = function (id) {
    if (!id) {
      stopMusic(MUSIC_FADE)
      return
    }
    startMusic(id)
  }

  engine.initContinuousLoops = function (ctx, noiseBuffer, masterGain) {
    const comp = ctx.createDynamicsCompressor ? ctx.createDynamicsCompressor() : null
    if (comp) {
      comp.threshold.value = -16
      comp.knee.value = 10
      comp.ratio.value = 3.5
      comp.attack.value = 0.005
      comp.release.value = 0.18
      comp.connect(masterGain)
    }
    const busOut = comp || masterGain

    sfxBus = ctx.createGain()
    sfxBus.gain.value = SFX_LEVEL
    sfxBus.connect(busOut)

    musicBus = ctx.createGain()
    musicBus.gain.value = MUSIC_LEVEL
    musicBus.connect(masterGain)

    telemetryBus = ctx.createGain()
    telemetryBus.gain.value = TELEMETRY_LEVEL
    telemetryBus.connect(busOut)

    // 1. Warm wind bandpass loop
    wind = createNoiseLoop(ctx, noiseBuffer, telemetryBus, { type: 'bandpass', frequency: 300, Q: 0.7 })

    // 2. Tire-on-ground lowpass rumble loop
    rumble = createNoiseLoop(ctx, noiseBuffer, telemetryBus, { type: 'lowpass', frequency: 120 })

    // 3. Softened lowpass-filtered wheel/axle vibration (non-fatiguing)
    clatter = createFilteredOscLoop(ctx, telemetryBus, {
      oscType: 'triangle',
      oscFreq: 42,
      filterType: 'lowpass',
      filterFreq: 210,
      Q: 0.8,
    })

    // 4. Bandpass-shaped chassis scrape rasp (gritty, never harsh)
    scrape = createFilteredOscLoop(ctx, telemetryBus, {
      oscType: 'sawtooth',
      oscFreq: 92,
      filterType: 'bandpass',
      filterFreq: 620,
      Q: 1.4,
    })
  }

  const baseUnlock = engine.unlock.bind(engine)
  engine.unlock = function () {
    const ctx = baseUnlock()
    prefetchCoreSfx()
    if (wantedMusic && !engine.muted && !engine.musicMuted && !engine.lowMemory) {
      startMusic(wantedMusic)
    }
    return ctx
  }

  engine.updateContinuous = function (state) {
    if (!engine.unlocked || !engine.ctx || !state) return
    if (isDocumentHidden()) return
    const now = engine.ctx.currentTime
    const active = Boolean(state.active) && !engine.muted

    const targetWind = active ? Math.max(0, Math.min(0.36, (state.windGain || 0) * 0.82)) : 0
    const targetRumble = active ? Math.max(0, Math.min(0.38, (state.rumbleGain || 0) * 0.9)) : 0
    const targetClatter = active ? Math.max(0, Math.min(0.13, (state.clatterGain || 0) * 0.55)) : 0
    const targetScrape = active ? Math.max(0, Math.min(0.11, (state.scrapeGain || 0) * 0.62)) : 0

    wind?.level.gain.setTargetAtTime(targetWind, now, 0.06)
    wind?.filter.frequency.setTargetAtTime(Math.max(120, Math.min(2200, state.windHz || 300)), now, 0.07)

    rumble?.level.gain.setTargetAtTime(targetRumble, now, 0.05)
    rumble?.filter.frequency.setTargetAtTime(Math.max(55, Math.min(480, state.rumbleHz || 120)), now, 0.06)

    clatter?.level.gain.setTargetAtTime(targetClatter, now, 0.05)
    clatter?.osc.frequency.setTargetAtTime(Math.max(18, Math.min(140, (state.rumbleHz || 80) * 0.42)), now, 0.06)

    scrape?.level.gain.setTargetAtTime(targetScrape, now, 0.04)

    // Pre-rendered gapless race music while driving
    if (!active || engine.musicMuted || engine.lowMemory) {
      if (wantedMusic !== null || currentMusic !== null) {
        stopMusic(0.55)
      }
    } else if (wantedMusic === null) {
      if (now - musicStoppedAt > MUSIC_ROTATE_AFTER && musicStoppedAt > -Infinity) {
        trackIndex = (trackIndex + 1) % MUSIC_TRACKS.length
      }
      startMusic(MUSIC_TRACKS[trackIndex])
    }
  }

  function startSfxVoice(kind, durationSec, build) {
    const ctx = engine.ensureContext()
    if (!ctx || !sfxBus) return false
    const now = ctx.currentTime
    let nodes = []
    let sources = []
    let done = false
    let gain = null

    const disconnectAll = () => {
      if (done) return
      done = true
      for (const n of nodes) {
        try {
          n.disconnect()
        } catch {}
      }
      nodes = []
      sources = []
    }

    const id = sfxPool.request(kind, now, {
      endsAt: now + durationSec,
      priority: SFX_PRIORITY[kind] ?? 1,
      onEvict: (stolen) => {
        if (!stolen || done) return disconnectAll()
        const t = ctx.currentTime
        try {
          gain?.gain.cancelScheduledValues?.(t)
          gain?.gain.setValueAtTime(gain.gain.value, t)
          gain?.gain.linearRampToValueAtTime(0, t + 0.03)
        } catch {}
        for (const s of sources) {
          try {
            s.stop(t + 0.04)
          } catch {}
        }
        setTimeout(disconnectAll, 150)
      },
    })
    if (id === null) return false

    gain = ctx.createGain()
    gain.connect(sfxBus)
    nodes.push(gain)

    const built = build(ctx, gain)
    nodes.push(...built.nodes)
    sources.push(...built.sources)

    let remaining = sources.length
    const onEnd = () => {
      remaining -= 1
      if (remaining <= 0) {
        disconnectAll()
        sfxPool.release(id)
      }
    }
    if (remaining === 0) onEnd()
    for (const s of sources) s.onended = onEnd
    return true
  }

  engine.playSfx = function (event) {
    if (engine.muted || !engine.unlocked || isDocumentHidden()) return
    const resolved = resolveSfxEvent(event)
    if (!resolved) return
    const ctx = engine.ensureContext()
    if (!ctx || !sfxBus) return

    const { kind, file, intensity } = resolved
    const cached = sfxBuffers.get(file)
    if (cached) {
      const rateSpread = PITCH_VARIATION[kind] || 0
      const rate = rateSpread ? 1 + (Math.random() * 2 - 1) * rateSpread : 1
      const dur = (cached.duration || 0.5) / rate
      const level = kind === 'click' ? 0.55 : 0.45 + 0.55 * intensity
      startSfxVoice(kind, dur + 0.05, (c, out) => {
        out.gain.value = level
        const src = c.createBufferSource()
        src.buffer = cached
        if (src.playbackRate) src.playbackRate.value = rate
        src.connect(out)
        src.start(c.currentTime)
        if (typeof src.stop === 'function' && cached.duration > 0) {
          src.stop(c.currentTime + dur + 0.02)
        }
        return { nodes: [src], sources: [src] }
      })
      return
    }

    // Kick off async buffer load for subsequent hits while playing an instant fallback now.
    if (fetchImpl && typeof ctx.decodeAudioData === 'function') {
      loadSfxBuffer(file).catch(() => {})
    }
    startSfxVoice(kind, 0.7, (c, out) => {
      out.gain.value = 1
      return playFallbackTone(c, out, kind, intensity)
    })
  }

  const baseSetMuted = engine.setMuted.bind(engine)
  engine.setMuted = function (nextMuted) {
    baseSetMuted(nextMuted)
    if (engine.muted) {
      sfxPool.clear()
      stopMusic(0.08)
    }
  }

  engine.setMusicMuted = function (nextMuted) {
    engine.musicMuted = Boolean(nextMuted)
    if (engine.musicMuted) {
      stopMusic(0.15)
    }
  }

  engine.setLowMemory = function (nextLowMemory) {
    engine.lowMemory = Boolean(nextLowMemory)
    if (engine.lowMemory) {
      stopMusic(0.15)
    }
  }

  attachVisibilitySuspend(engine, {
    onHidden: () => {
      stopMusic(0.1)
    },
  })
  attachUiClickSfx(engine)

  return engine
}
