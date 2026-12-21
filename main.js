import './main.css'
import { bootGame } from './vendor/packages/brick-frame-game/runtime/game-boot.js'
import { readLanguage } from './vendor/packages/brick-frame-game/runtime/language.js'
import { initGameThumbnails } from './vendor/packages/brick-frame-game/runtime/thumbnails.js'
import { initCrashGuard } from './vendor/packages/brick-frame-game/runtime/crash-guard.js'
import { createNotice } from './vendor/packages/brick-frame-game/runtime/notice.js'
import { setupBuilderShare } from './vendor/packages/brick-frame-game/runtime/builder-share.js'
import { initFocusTrap } from './vendor/packages/brick-frame-game/runtime/focus-trap.js'
import { initWebglRelease } from './vendor/packages/brick-frame-viewport/runtime/webgl-release.js'
import { installBufferCache } from './vendor/packages/brick-frame-viewport/runtime/webgl-buffer-cache.js'
import { initWebglRecovery } from './vendor/packages/brick-frame-viewport/runtime/webgl-recovery.js'
import {
  bufferCacheOptionsFor,
  clearLegacyQualityTier,
  detectInitialQuality,
  initQualityMonitor,
  readQualityMode,
} from './vendor/packages/brick-frame-game/runtime/quality-monitor.js'
import { createAudioEngine, MUSIC_MUTED_KEY, readMusicMuted } from './audio.js'
import { Elm } from './src/Main.elm'
import { tiltSteerOptions } from './steer-mode.js'

// The boot guard (crash-guard.js): when the previous page did not end
// normally (iOS killed it, most likely for memory, and reloaded it), this
// load starts in safe mode: the race canvas at a lower resolution
// (`Ports.safeModeChanged`) and undrawn meshes freed sooner. One load only;
// the next normal start is back to full detail. (The game has no music to
// leave out.)
const crashGuard = await initCrashGuard({
  storageKey: 'palikkakehys.racer.session',
  channelName: 'palikkakehys.racer.guard',
  logPrefix: '[brick-racer]',
})
const safeMode = crashGuard.safeMode
const QUALITY_MODE_STORAGE_KEY = 'palikkakehys.racer.qualityMode'
clearLegacyQualityTier({ storageKey: 'palikkakehys.racer.qualityTier' })
const initialQualityMode = readQualityMode({ storageKey: QUALITY_MODE_STORAGE_KEY })
const initialQuality = detectInitialQuality({ modeStorageKey: QUALITY_MODE_STORAGE_KEY, safeMode })
const notice = createNotice()
const english = () => readLanguage().startsWith('en')

// Phones play in landscape. On the first touch, ask for fullscreen and lock the
// screen to landscape where the browser allows it (fullscreen and a user gesture
// are needed on some browsers; iOS has no lock). Where the lock is not possible,
// the rotate hint in index.html and main.css covers the portrait phone.
if (window.matchMedia?.('(pointer: coarse)').matches) {
  window.addEventListener(
    'pointerdown',
    async () => {
      try {
        if (document.fullscreenEnabled && !document.fullscreenElement) {
          await document.documentElement.requestFullscreen()
        }
      } catch {
        // Fullscreen refused: the orientation lock may still work.
      }
      try {
        await screen.orientation?.lock?.('landscape')
      } catch {
        // Not supported or refused: the rotate hint takes over.
      }
    },
    { once: true, capture: true, passive: true },
  )
}

// elm-explorations/webgl never frees the GPU buffers of a mesh it has drawn,
// and the game keeps its meshes for the whole session. The build swaps in a
// cache that frees the buffers of meshes left undrawn (webgl-buffer-cache.js,
// webgl-kernel-patch.mjs); it has to be in place before the first canvas.
installBufferCache(globalThis, bufferCacheOptionsFor(initialQuality))

const savedMusicMuted = readMusicMuted()
let audioEngine = null

// Tilt steering is the shared calibrated `tilt-steer.js`: on by default on
// phones, the player's saved choice wins (see `steer-mode.js`).
const { ports, qrScanner } = bootGame({
  elm: Elm.Main,
  env: import.meta.env,
  storagePrefix: 'racer',
  createAudioEngine: (muted) => {
    audioEngine = createAudioEngine(muted, {
      lowMemory: safeMode || initialQuality === 'low',
      musicMuted: savedMusicMuted,
    })
    return audioEngine
  },
  playerPrefix: 'Racer ',
  tiltSteer: tiltSteerOptions,
  // Resilient rooms (docs/multiplayer-resilience.md in brick-frame-game): a
  // dropped or reloaded player gets its seat back, and a lost host hands the
  // room to the next player (`multiplayerConnectionChanged`, the banner).
  multiplayer: { resilient: true },
})

initQualityMonitor(ports, {
  modeStorageKey: QUALITY_MODE_STORAGE_KEY,
  safeMode,
  initialMode: initialQualityMode,
  initialTier: initialQuality,
  onLowMemory: (low) => audioEngine?.setLowMemory?.(low),
})

// Free the WebGL context of a garage or race canvas Elm has dropped
// (webgl-release.js), so contexts do not pile up race after race.
initWebglRelease()

// A lost WebGL context (phones drop it under memory pressure or in the
// background) on the garage or the car editor is recovered by a reload once
// the page is shown again, at most twice in five minutes (webgl-recovery.js).
// The race view restores itself (`Game.GraphicsLoss`: the race waits, then
// gets a fresh canvas) and is left alone. These only log it, for crash
// reports. The events do not bubble, hence the capture phase.
initWebglRecovery({ guard: crashGuard, notice, language: readLanguage })
window.addEventListener('webglcontextlost', () => console.warn('[brick-racer] WebGL context lost'), true)
window.addEventListener('webglcontextrestored', () => console.warn('[brick-racer] WebGL context restored'), true)

// Separate music mute (default off): wired like brick-sails (`Ports.setMusicMuted`
// / `Ports.musicMutedLoaded`) and saved under `palikkakehys.racer.musicMuted`.
ports?.setMusicMuted?.subscribe((muted) => {
  try {
    const next = Boolean(muted)
    audioEngine?.setMusicMuted?.(next)
    try {
      window.localStorage.setItem(MUSIC_MUTED_KEY, next ? '1' : '0')
    } catch {
      // Blocked storage: keep the toggle working in memory.
    }
  } catch (err) {
    console.warn('[brick-racer] setMusicMuted failed', err)
  }
})
setTimeout(() => ports?.musicMutedLoaded?.send(savedMusicMuted), 0)

// Keys held when the window loses focus send their key-up elsewhere: the race
// lets go of its held controls on the blur (`Ports.windowBlurred`).
window.addEventListener('blur', () => ports?.windowBlurred?.send(null))

// Part pictures for the car editor's dock (`Pages.Build`) and pictures of
// whole bases and saved builds, from the same catalog the game loads its parts
// from. The base pictures do not wait behind the dock's part pictures
// (see thumbnails.js).
initGameThumbnails(ports, import.meta.env.VITE_LDRAW_BASE || 'https://catalog.palikkaharrastajat.fi/raw')

// The car editor's build history (`Game.BuildHistory`): saved on every change,
// handed back to Elm at start-up. Storage may be blocked (private mode, full
// quota); the game then simply has no saved builds.
const BUILD_HISTORY_KEY = 'palikkakehys.racer.buildHistory'
ports?.saveBuildHistory?.subscribe((json) => {
  try {
    window.localStorage.setItem(BUILD_HISTORY_KEY, String(json ?? ''))
  } catch {
    // Not saved; the build stays in memory.
  }
})
let savedBuildHistory = ''
try {
  savedBuildHistory = window.localStorage.getItem(BUILD_HISTORY_KEY) || ''
} catch {
  savedBuildHistory = ''
}
// After the app's first subscriptions are in place.
setTimeout(() => ports?.buildHistoryLoaded?.send(savedBuildHistory), 0)

setupBuilderShare(ports, { defaultIoFilename: 'car.io', qrScanner })
initFocusTrap()

if (safeMode) {
  setTimeout(() => ports?.safeModeChanged?.send(true), 0)
  notice.show(
    english()
      ? 'The game restarted after a crash: lighter graphics for now.'
      : 'Peli käynnistyi uudelleen kaatumisen jälkeen: kevyempi grafiikka tällä kertaa.',
  )
}
