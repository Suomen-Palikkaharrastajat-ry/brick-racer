// An SVG icon never gets its class through `Html.Attributes.class`.
//
// `Html.Attributes.class` sets the `className` property, which is read-only
// on an SVG element: the browser throws "Cannot set property className of
// #<SVGElement> which has only a getter" when Elm renders the icon, the patch
// is abandoned and the view freezes (in Brick Sails the in-game help once
// never opened because its modal gave its feather icons `Attr.class`).
// `FeatherIcons.toHtml` takes SVG attributes, so a class goes through
// `Svg.Attributes.class` instead. elm-test's Html queries do not
// tell the two apart, hence this source check.

import { test } from 'node:test'
import assert from 'node:assert/strict'
import fs from 'node:fs'
import path from 'node:path'

const SRC = path.join(import.meta.dirname, 'src')

function elmFiles(dir) {
  return fs.readdirSync(dir, { withFileTypes: true }).flatMap((entry) => {
    const full = path.join(dir, entry.name)
    if (entry.isDirectory()) return elmFiles(full)
    return entry.name.endsWith('.elm') ? [full] : []
  })
}

// The alias each file imports `Html.Attributes` under (`Html.Attributes`
// itself when it is not aliased).
function htmlAttributeAliases(source) {
  const aliases = []
  for (const m of source.matchAll(/^import\s+Html\.Attributes(?:\s+as\s+(\w+))?/gm)) {
    aliases.push('Html.Attributes', ...(m[1] ? [m[1]] : []))
  }
  return aliases
}

// The attribute list given to each `FeatherIcons.toHtml [ ... ]`.
function toHtmlAttributeLists(source) {
  const lists = []
  const re = /FeatherIcons\.toHtml\s*\[/g
  let m
  while ((m = re.exec(source)) !== null) {
    let depth = 1
    let i = re.lastIndex
    while (i < source.length && depth > 0) {
      if (source[i] === '[') depth++
      else if (source[i] === ']') depth--
      i++
    }
    const line = source.slice(0, m.index).split('\n').length
    lists.push({ line, text: source.slice(re.lastIndex, i - 1) })
  }
  return lists
}

export function htmlClassOnIcons(source) {
  const aliases = htmlAttributeAliases(source)
  return toHtmlAttributeLists(source).filter(({ text }) =>
    aliases.some((alias) => new RegExp(`(^|[^\\w.])${alias.replace('.', '\\.')}\\.(class|classList)\\b`).test(text)),
  )
}

test('the check catches Html.Attributes.class on a feather icon', () => {
  const bad = 'import Html.Attributes as Attr\nx = FeatherIcons.flag |> FeatherIcons.toHtml [ Attr.class "text-amber-300" ]\n'
  assert.deepEqual(htmlClassOnIcons(bad).map((f) => f.line), [2])
  const good = 'import Html.Attributes as Attr\nimport Svg.Attributes as SA\nx = FeatherIcons.flag |> FeatherIcons.toHtml [ SA.class "text-amber-300", Attr.attribute "aria-hidden" "true" ]\n'
  assert.deepEqual(htmlClassOnIcons(good), [])
})

test('no feather icon in src/ is given Html.Attributes.class', () => {
  const found = elmFiles(SRC).flatMap((file) =>
    htmlClassOnIcons(fs.readFileSync(file, 'utf8')).map(({ line }) => `${path.relative(SRC, file)}:${line}`),
  )
  assert.deepEqual(found, [], `use Svg.Attributes.class on these icons: ${found.join(', ')}`)
})
