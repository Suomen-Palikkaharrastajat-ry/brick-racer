// The racer's synth (audio.js) resumes an iOS-interrupted audio context: iOS
// Safari leaves the context 'interrupted' after a call, Siri, another app's
// audio or the page coming back from the background, and the shared base
// engine only resumes a 'suspended' one.

import { test } from 'node:test'
import assert from 'node:assert/strict'
import { createAudioEngine } from './audio.js'

function withWindow(fn) {
  const before = globalThis.window
  globalThis.window = { AudioContext: class {} }
  try {
    fn()
  } finally {
    if (before === undefined) delete globalThis.window
    else globalThis.window = before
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
