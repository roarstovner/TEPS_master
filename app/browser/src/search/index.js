// The search index: every word form in the theses, and where it occurs.
// The search worker (worker.js) builds it twice: from the titles and
// keywords at once, and again with the abstracts when they have loaded.
//
// The index is over word FORMS (the words as written, lower-cased), not
// stems: the word-forms panel lists real words, and unticking one must drop
// exactly that word. Stems only group the forms (see forms.js).
//
// What it holds (n theses, 5 fields, a "slot" is one field of one thesis:
// slot = thesis * 5 + field):
//   forms[f]        the word form numbered f ("lesingen"); formId: form -> f
//   docCount[f]     how many theses contain form f, in any field
//   postings        where each form occurs: (slot, count), sorted by thesis.
//                   One long list; form f's rows are postStart[f] up to
//                   postStart[f + 1] in postSlot and postCount.
//   words           every field as its list of form numbers, in order, all
//                   in one long list (slot s is wordStart[s] up to
//                   wordStart[s + 1]); -1 between two keywords. Used to check
//                   phrases: "tilpasset opplæring" is two forms side by side.
//   fieldLength[s]  words in slot s; avgLength[field] the mean over theses
//                   that have the field (both for BM25 in rank.js)
//   stemForms       Map stem -> the form numbers with that stem
//   sorted, joined  the forms in alphabetical order, and all of them in one
//                   string ("\nform\nform\n"), to find the forms that begin
//                   with or contain some letters without looking at each one
// On the real data (6 986 theses, 2.8 million words, 74 000 forms) it takes
// about 0.8 seconds to build and some 40 MB; see realdata.test.js.

import { eachWord, normalize, stem } from './text.js'

export const FIELDS = ['title', 'title_alt', 'keywords', 'abstract', 'abstract_alt']
/** Field weights in the ranking: a hit in the title counts three times. */
export const WEIGHTS = [3, 2, 2, 1, 1]
export const NF = FIELDS.length
const KEYWORDS = FIELDS.indexOf('keywords')

/**
 * Build the index. `docs[i]` is one thesis: { year, title, title_alt,
 * keywords (array), abstract, abstract_alt }; missing fields are empty (the
 * first build has no abstracts). The thesis numbers in the index are the
 * positions in `docs`.
 */
export function buildIndex(docs) {
  const t0 = performance.now()
  const n = docs.length
  const forms = []
  const formId = new Map()
  const words = [] // grows to millions: a plain array, made compact at the end
  const wordStart = new Int32Array(n * NF + 1)
  const fieldLength = new Uint32Array(n * NF)
  const years = new Int32Array(n)

  // 1. Read every field, numbering the forms as they first appear.
  let length = 0
  const add = (w) => {
    let id = formId.get(w)
    if (id === undefined) {
      id = forms.length
      forms.push(w)
      formId.set(w, id)
    }
    words.push(id)
    length++
  }
  for (let d = 0; d < n; d++) {
    const doc = docs[d]
    years[d] = Number(doc.year) || 0
    for (let f = 0; f < NF; f++) {
      const slot = d * NF + f
      wordStart[slot] = words.length
      length = 0
      if (f === KEYWORDS) {
        ;(doc.keywords ?? []).forEach((k, i) => {
          if (i > 0) words.push(-1) // a phrase must not run from one keyword into the next
          eachWord(normalize(k), add)
        })
      } else if (doc[FIELDS[f]]) {
        eachWord(normalize(doc[FIELDS[f]]), add)
      }
      fieldLength[slot] = length
    }
  }
  wordStart[n * NF] = words.length
  const nForms = forms.length

  // 2. Count each form in each slot, and in how many theses it occurs.
  const count = new Int32Array(nForms)
  const lastDoc = new Int32Array(nForms).fill(-1)
  const docCount = new Int32Array(nForms)
  const rowForm = []
  const rowSlot = []
  const rowCount = []
  const touched = []
  for (let slot = 0; slot < n * NF; slot++) {
    const d = (slot / NF) | 0
    for (let i = wordStart[slot]; i < wordStart[slot + 1]; i++) {
      const id = words[i]
      if (id >= 0 && count[id]++ === 0) touched.push(id)
    }
    for (const id of touched) {
      rowForm.push(id)
      rowSlot.push(slot)
      rowCount.push(count[id])
      count[id] = 0
      if (lastDoc[id] !== d) {
        lastDoc[id] = d
        docCount[id]++
      }
    }
    touched.length = 0
  }

  // 3. Sort the rows by form (a counting sort keeps them in thesis order).
  const postStart = new Int32Array(nForms + 1)
  for (const id of rowForm) postStart[id + 1]++
  for (let f = 0; f < nForms; f++) postStart[f + 1] += postStart[f]
  const next = postStart.slice(0, nForms)
  const postSlot = new Int32Array(rowForm.length)
  const postCount = new Uint16Array(rowForm.length)
  for (let r = 0; r < rowForm.length; r++) {
    const p = next[rowForm[r]]++
    postSlot[p] = rowSlot[r]
    postCount[p] = Math.min(rowCount[r], 65535)
  }

  // 4. Mean field lengths, over the theses that have the field.
  const avgLength = new Float64Array(NF)
  for (let f = 0; f < NF; f++) {
    let sum = 0
    let have = 0
    for (let d = 0; d < n; d++) {
      const len = fieldLength[d * NF + f]
      if (len) {
        sum += len
        have++
      }
    }
    avgLength[f] = have ? sum / have : 1
  }

  // 5. Group the forms by stem, and sort them for prefix and substring search.
  const stemForms = new Map()
  for (let f = 0; f < nForms; f++) {
    const s = stem(forms[f])
    const list = stemForms.get(s)
    if (list) list.push(f)
    else stemForms.set(s, [f])
  }
  const sorted = Int32Array.from(forms.keys()).sort((a, b) => (forms[a] < forms[b] ? -1 : forms[a] > forms[b] ? 1 : 0))
  const sortedForms = Array.from(sorted, (f) => forms[f])
  const joined = `\n${sortedForms.join('\n')}\n`
  const joinedStart = new Int32Array(nForms)
  for (let i = 0, pos = 1; i < nForms; i++) {
    joinedStart[i] = pos
    pos += sortedForms[i].length + 1
  }

  const index = {
    n,
    years,
    forms,
    formId,
    docCount,
    postStart,
    postSlot,
    postCount,
    words: Int32Array.from(words),
    wordStart,
    fieldLength,
    avgLength,
    stemForms,
    sorted,
    sortedForms,
    joined,
    joinedStart,
    hasAbstracts: docs.some((d) => d.abstract || d.abstract_alt),
  }
  index.stats = {
    theses: n,
    forms: nForms,
    words: index.words.length,
    postings: postSlot.length,
    mb: Math.round(approxBytes(index) / 1e6),
    ms: Math.round(performance.now() - t0),
  }
  return index
}

/** A rough size of the index in bytes (typed arrays exactly, strings and
 *  maps estimated), to report in the tests and the console. */
function approxBytes(ix) {
  let b = 0
  for (const v of Object.values(ix)) if (ArrayBuffer.isView(v)) b += v.byteLength
  const chars = ix.joined.length
  b += chars * 2 * 2 + ix.forms.length * 32 // the form strings twice, and their array slots
  b += ix.forms.length * 40 * 2 // formId and stemForms entries
  return b
}

/** The form numbers of the forms that begin with `prefix`. Why a binary
 *  search: the forms are sorted, so they sit together. */
export function formsWithPrefix(index, prefix) {
  const list = index.sortedForms
  let lo = 0
  let hi = list.length
  while (lo < hi) {
    const mid = (lo + hi) >>> 1
    if (list[mid] < prefix) lo = mid + 1
    else hi = mid
  }
  const out = []
  for (let i = lo; i < list.length && list[i].startsWith(prefix); i++) out.push(index.sorted[i])
  return out
}

/** The form numbers of the forms that contain `part` anywhere. Why one long
 *  string: indexOf over it is far faster than testing 80 000 forms. */
export function formsContaining(index, part) {
  const { joined, joinedStart, sorted } = index
  const out = []
  let from = 0
  for (;;) {
    const at = joined.indexOf(part, from)
    if (at < 0) break
    // the form this hit is in: the last one that starts at or before it
    let lo = 0
    let hi = joinedStart.length - 1
    while (lo < hi) {
      const mid = (lo + hi + 1) >>> 1
      if (joinedStart[mid] <= at) lo = mid
      else hi = mid - 1
    }
    out.push(sorted[lo])
    from = lo + 1 < joinedStart.length ? joinedStart[lo + 1] : joined.length // next form
  }
  return out
}
