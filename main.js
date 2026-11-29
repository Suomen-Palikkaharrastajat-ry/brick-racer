import './main.css'
import { zipSync, strToU8 } from 'fflate'
import { bootGame } from './vendor/packages/brick-frame-game/runtime/game-boot.js'
import { readLanguage } from './vendor/packages/brick-frame-game/runtime/language.js'
import { initGameThumbnails } from './thumbnails.js'
import { createAudioEngine } from './audio.js'
import { initWebglRelease } from './webgl-release.js'
import { installBufferCache } from './webgl-buffer-cache.js'
import { initCrashGuard } from './crash-guard.js'
import { initWebglRecovery } from './webgl-recovery.js'
import { createNotice } from './notice.js'
import { Elm } from './src/Main.elm'
import { tiltSteerOptions } from './steer-mode.js'

// The boot guard (crash-guard.js): when the previous page did not end
// normally (iOS killed it, most likely for memory, and reloaded it), this
// load starts in safe mode: the race canvas at a lower resolution
// (`Ports.safeModeChanged`) and undrawn meshes freed sooner. One load only;
// the next normal start is back to full detail. (The game has no music to
// leave out.)
const crashGuard = await initCrashGuard()
const safeMode = crashGuard.safeMode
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
installBufferCache(globalThis, safeMode ? { idleSweeps: 2 } : {})

// Tilt steering is the shared calibrated `tilt-steer.js`: on by default on
// phones, the player's saved choice wins (see `steer-mode.js`).
const { ports, qrScanner } = bootGame({
  elm: Elm.Main,
  env: import.meta.env,
  storagePrefix: 'racer',
  createAudioEngine,
  playerPrefix: 'Racer ',
  tiltSteer: tiltSteerOptions,
})

// Free the WebGL context of a garage or race canvas Elm has dropped
// (webgl-release.js), so contexts do not pile up race after race.
initWebglRelease()

// A lost WebGL context (phones drop it under memory pressure or in the
// background) on the garage or the car editor is recovered by a reload once
// the page is shown again, at most twice in five minutes (webgl-recovery.js).
// The race view restores itself (`Racer.GraphicsLoss`: the race waits, then
// gets a fresh canvas) and is left alone. These only log it, for crash
// reports. The events do not bubble, hence the capture phase.
initWebglRecovery({ guard: crashGuard, notice, language: readLanguage })
window.addEventListener('webglcontextlost', () => console.warn('[brick-racer] WebGL context lost'), true)
window.addEventListener('webglcontextrestored', () => console.warn('[brick-racer] WebGL context restored'), true)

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

// The car editor's paste button: read a shared build (a link or LDraw text)
// from the clipboard. The browser may refuse (no permission, no API, an
// insecure page); the editor then says so and the text field still works.
ports?.readClipboard?.subscribe(async () => {
  if (!navigator.clipboard?.readText) {
    ports?.clipboardReadFailed?.send('unsupported')
    return
  }
  try {
    const text = await navigator.clipboard.readText()
    ports?.clipboardRead?.send(String(text ?? ''))
  } catch (err) {
    ports?.clipboardReadFailed?.send(err?.name === 'NotAllowedError' ? 'denied' : 'failed')
  }
})

// The share dialog's BrickLink Studio download: a .io archive holding the
// build as model.ldr (the same archive Brick Play downloads).
ports?.downloadStudioIo?.subscribe(({ filename, ldrText }) => {
  const zipData = zipSync({ 'model.ldr': strToU8(String(ldrText ?? '')) })
  const blob = new Blob([zipData], { type: 'application/octet-stream' })
  const url = URL.createObjectURL(blob)
  const link = document.createElement('a')
  link.href = url
  link.download = filename || 'car.io'
  document.body.appendChild(link)
  link.click()
  link.remove()
  setTimeout(() => URL.revokeObjectURL(url), 0)
})

// Escape closes the camera's QR scanner (the shared runtime's overlay has its
// own close button and backdrop, but no key). It is caught before the
// editor's own Escape, which would otherwise also act under the scanner.
window.addEventListener(
  'keydown',
  (event) => {
    if (event.key !== 'Escape') return
    const scanner = document.getElementById('brick-qr-scanner-modal')
    if (scanner && scanner.style.display !== 'none') {
      event.stopImmediatePropagation()
      event.preventDefault()
      qrScanner?.close()
    }
  },
  true,
)

if (safeMode) {
  setTimeout(() => ports?.safeModeChanged?.send(true), 0)
  notice.show(
    english()
      ? 'The game restarted after a crash: lighter graphics for now.'
      : 'Peli käynnistyi uudelleen kaatumisen jälkeen: kevyempi grafiikka tällä kertaa.',
  )
}
