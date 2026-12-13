// "Stemmer fra oppgavene" on the Front page: titles that quote an informant
// ("«Jeg ble sett» - elevers opplevelser ..."). A title counts when it has a
// quotation in «…», “…”, „…“ or "…" with at least three words inside.
// Pure functions, tested in voices.test.js.

export const MIN_QUOTE_WORDS = 3

// one alternative per kind of quotation marks; the quote is in the first group that matched
const QUOTE = /«([^«»]+)»|“([^“”]+)”|„([^„“”]+)[“”]|"([^"]+)"/g

const wordCount = (s) => (s.match(/[\p{L}\p{N}]+/gu) ?? []).length

/** The quotation of a title and what is around it:
 *  { quote, before, after } or null when there is none with enough words. */
export function findQuote(title) {
  const text = String(title ?? '')
  for (const m of text.matchAll(QUOTE)) {
    const quote = (m[1] ?? m[2] ?? m[3] ?? m[4]).trim()
    if (wordCount(quote) < MIN_QUOTE_WORDS) continue
    return { quote, before: text.slice(0, m.index).trim(), after: text.slice(m.index + m[0].length).trim() }
  }
  return null
}

/** The rest of the title once the quote is taken out, for the small line:
 *  "«Jeg ble sett»: elevers opplevelse" -> "elevers opplevelse". */
export function restOfTitle({ before, after }) {
  const clean = (s) => s.replace(/^[\s:;,.–—-]+|[\s:;,.–—-]+$/g, '')
  return [clean(before), clean(after)].filter(Boolean).join(' … ')
}

/** All voices: [{ thesis, quote, rest }] for the theses whose title quotes someone. */
export function voices(theses) {
  const out = []
  for (const thesis of theses) {
    const q = findQuote(thesis.title)
    if (q) out.push({ thesis, quote: q.quote, rest: restOfTitle(q) })
  }
  return out
}
