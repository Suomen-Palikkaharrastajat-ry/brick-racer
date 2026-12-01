// Every starter base of the car editor has a bundled placeholder picture for
// the moment before its live picture arrives from the shared thumbnail pipeline.

import { test } from 'node:test'
import assert from 'node:assert/strict'
import { existsSync, readdirSync } from 'node:fs'
import path from 'node:path'
import { fileURLToPath } from 'node:url'

const here = path.dirname(fileURLToPath(import.meta.url))

test('every starter base has a bundled placeholder picture', () => {
  const bases = readdirSync(path.join(here, 'starters/racer')).filter((f) => f.endsWith('.mpd'))
  assert.ok(bases.length > 0)
  for (const file of bases) {
    const png = path.join(here, 'public/base-previews', file.replace(/\.mpd$/, '.png'))
    assert.ok(existsSync(png), `missing ${path.relative(here, png)}`)
  }
})
