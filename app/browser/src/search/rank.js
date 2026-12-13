// Running a query: which theses match, and in what order. Pure functions;
// the search worker (worker.js) calls runQuery, the tests call it directly.
//
// Matching: a thesis matches a term if it contains any ticked form of it
// (forms.js), or, for a phrase, the words side by side in one field. It
// matches the query if every AND-part has a matching term and no excluded
// term matches. A query with no positive terms (empty, or only -words)
// matches all theses that are not excluded.
//
// Ranking: BM25 (k1 = 1.2, b = 0.75) in each field, added up with the field
// weights (title 3, title_alt 2, keywords 2, abstract 1, abstract_alt 1),
// and summed over the terms. A term's count in a field is the count of its
// ticked inflections plus 0.7 times the count of its ticked compounds (a
// compound is weaker evidence: "matematikkangst" is about something more
// specific than "matematikk"). A term's rarity (idf) uses the number of
// theses it matches. Equal scores: newest year first. An empty query lists
// all theses, newest first.

import { NF, WEIGHTS } from './index.js'
import { termForms } from './forms.js'

export const K1 = 1.2
export const B = 0.75
export const COMPOUND_WEIGHT = 0.7

/**
 * Run a parsed query (query.js) on the index. `off` is { term key: [unticked
 * forms] } (the URL's off=term:form). Returns
 *   hits     Int32Array: thesis numbers (positions in the indexed list), best first
 *   scores   Float32Array, the score of each hit (0 for an empty query)
 *   terms    per query term, for the word-forms panel and highlighting:
 *            { key, text, kind, words, negated, n (theses matching it),
 *              groups: [{ kind: 'inflections' | 'compounds' | 'phrase',
 *                         forms: [{ form, n, on }] }] }
 *   ms       time taken
 */
export function runQuery(index, parsed, off = {}) {
  const t0 = performance.now()
  const N = index.n
  const terms = parsed.terms.map((term) => matchTerm(index, term, off[term.key] ?? []))

  // Which theses: count the AND-parts each one satisfies.
  const satisfied = new Uint8Array(N)
  for (const clause of parsed.clauses) {
    const inClause = new Uint8Array(N)
    for (const k of clause) for (const d of terms[k].docs) inClause[d] = 1
    for (let d = 0; d < N; d++) satisfied[d] += inClause[d]
  }
  const out = new Uint8Array(N)
  for (const k of parsed.exclude) for (const d of terms[k].docs) out[d] = 1
  const hits = []
  for (let d = 0; d < N; d++) if (satisfied[d] === parsed.clauses.length && !out[d]) hits.push(d)

  // Scores: BM25 per field and term, weighted and added up.
  const score = new Float64Array(N)
  for (const clause of parsed.clauses) {
    for (const k of clause) {
      const t = terms[k]
      const idf = Math.log(1 + (N - t.docs.length + 0.5) / (t.docs.length + 0.5))
      for (const d of t.docs) {
        for (let f = 0; f < NF; f++) {
          const slot = d * NF + f
          const tf = t.tf[slot]
          if (!tf) continue
          const norm = K1 * (1 - B + (B * index.fieldLength[slot]) / index.avgLength[f])
          score[d] += WEIGHTS[f] * idf * ((tf * (K1 + 1)) / (tf + norm))
        }
      }
    }
  }
  const { years } = index
  hits.sort((a, b) => score[b] - score[a] || years[b] - years[a] || a - b)

  return {
    hits: Int32Array.from(hits),
    scores: Float32Array.from(hits, (d) => score[d]),
    terms: terms.map((t) => t.panel),
    ms: performance.now() - t0,
  }
}

/** One term against the index: the theses it matches (`docs`), its weighted
 *  count per slot (`tf`, for BM25), and its description for the panel. */
function matchTerm(index, term, offList) {
  const tf = new Float32Array(index.n * NF)
  const docs = []
  const seen = new Uint8Array(index.n)
  const note = (slot, count) => {
    tf[slot] += count
    const d = (slot / NF) | 0
    if (!seen[d]) {
      seen[d] = 1
      docs.push(d)
    }
  }
  let groups
  if (term.kind === 'phrase') {
    countPhrase(index, term.words, note)
    groups = [{ kind: 'phrase', forms: [{ form: term.words.join(' '), n: docs.length, on: true }] }]
  } else {
    const off = new Set(offList)
    const found = termForms(index, term)
    groups = [
      { kind: 'inflections', ids: found.inflections, weight: 1 },
      { kind: 'compounds', ids: found.compounds, weight: COMPOUND_WEIGHT },
    ].map(({ kind, ids, weight }) => ({
      kind,
      forms: ids.map((id) => {
        const form = index.forms[id]
        const on = !off.has(form)
        if (on) for (let p = index.postStart[id]; p < index.postStart[id + 1]; p++) note(index.postSlot[p], weight * index.postCount[p])
        return { form, n: index.docCount[id], on }
      }),
    }))
  }
  docs.sort((a, b) => a - b)
  const panel = { key: term.key, text: term.text, kind: term.kind, words: term.words, negated: term.negated, n: docs.length, groups }
  return { tf, docs, panel }
}

/** Find a phrase: the slots where its words stand side by side, calling
 *  note(slot, times). Why it starts from the rarest word: only the fields
 *  that contain that word need to be read. */
function countPhrase(index, phraseWords, note) {
  const ids = phraseWords.map((w) => index.formId.get(w))
  if (ids.some((id) => id === undefined)) return // a word that never occurs
  let rare = 0
  for (let j = 1; j < ids.length; j++) if (index.docCount[ids[j]] < index.docCount[ids[rare]]) rare = j
  const { words, wordStart, postStart, postSlot } = index
  for (let p = postStart[ids[rare]]; p < postStart[ids[rare] + 1]; p++) {
    const slot = postSlot[p]
    const end = wordStart[slot + 1] - ids.length
    let times = 0
    for (let i = wordStart[slot]; i <= end; i++) {
      let j = 0
      while (j < ids.length && words[i + j] === ids[j]) j++
      if (j === ids.length) times++
    }
    if (times) note(slot, times)
  }
}
