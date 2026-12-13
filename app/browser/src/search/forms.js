// Word forms: for each query term, the word forms in the theses that it
// matches, in two groups. The word-forms panel (lib/WordForms.svelte) shows
// them with their counts; all are ticked until the user unticks one.
//
//   lesing      inflections: the forms with the same stem (lesinga,
//               lesingen, lesingar; see stem() in text.js and the "-er"
//               rule below). Compounds: the forms that contain
//               "lesing", or its stem when that has 5 letters or more
//               (høytlesing, lesingsforståelse), other than the inflections.
//   digital*    inflections: the forms that begin with "digital". Compounds:
//               the forms that contain it further in.
//   "ikt"       only the exact form.
//   a phrase    no forms to tick; rank.js counts the theses with the phrase.
//
// Compounds only for terms of 5 letters or more, and a stem only when it has
// 5 letters or more: shorter strings are inside too many unrelated words
// ("elev" is in "relevant", "ki" in "kirke").

import { stem } from './text.js'
import { formsContaining, formsWithPrefix } from './index.js'

export const MIN_COMPOUND = 5

// The forms of a term depend only on the index and the term, so they are
// kept: typing "lesing matematikk" looks up "lesing" once, not per keystroke.
const cache = new WeakMap() // index -> Map(term key -> groups)

/**
 * The forms a term matches: { inflections, compounds }, arrays of form
 * numbers, each sorted by the number of theses (most first), then
 * alphabetically. Phrases have no forms (both arrays empty).
 */
export function termForms(index, term) {
  let known = cache.get(index)
  if (!known) cache.set(index, (known = new Map()))
  const hit = known.get(term.key)
  if (hit) return hit

  let inflections = []
  let compounds = []
  const w = term.words[0]
  if (term.kind === 'exact') {
    const id = index.formId.get(w)
    if (id !== undefined) inflections = [id]
  } else if (term.kind === 'prefix') {
    inflections = formsWithPrefix(index, w)
    if (w.length >= MIN_COMPOUND) compounds = formsContaining(index, w)
  } else if (term.kind === 'word') {
    const s = stem(w)
    inflections = [...(index.stemForms.get(s) ?? [])]
    // The stemmer cuts "-er" from "lærer" (-> "lær") but stems "lærere" and
    // "læreren" to "lærer", and "lærerne" to "lærern". So the forms whose
    // stem is the word itself are inflections too, and for a word in -er
    // also the word + "ne"/"nes" (lærerne, lærernes).
    if (s !== w) inflections.push(...(index.stemForms.get(w) ?? []))
    if (w.endsWith('er')) {
      for (const end of ['ne', 'nes']) {
        const id = index.formId.get(w + end)
        if (id !== undefined) inflections.push(id)
      }
    }
    inflections = [...new Set(inflections)]
    if (w.length >= MIN_COMPOUND) {
      compounds = formsContaining(index, w)
      if (s !== w && s.length >= MIN_COMPOUND) compounds = [...new Set([...compounds, ...formsContaining(index, s)])]
    }
  }
  const inGroup1 = new Set(inflections)
  compounds = compounds.filter((f) => !inGroup1.has(f))
  const result = { inflections: byCount(index, inflections), compounds: byCount(index, compounds) }
  known.set(term.key, result)
  return result
}

/** Form numbers sorted by how many theses have them, most first; ties
 *  alphabetically, so the order is stable. */
function byCount(index, ids) {
  const { docCount, forms } = index
  return [...ids].sort((a, b) => docCount[b] - docCount[a] || (forms[a] < forms[b] ? -1 : forms[a] > forms[b] ? 1 : 0))
}
