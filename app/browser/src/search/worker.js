// The search worker: holds the index and answers queries in the background,
// so that building the index and searching never block typing. The main
// thread talks to it through search/client.svelte.js.
//
// Messages in:
//   { type: 'theses', docs }   one object per thesis, in the order of
//                              data.theses: { year, title, title_alt, keywords }.
//                              Builds the first index (titles and keywords).
//   { type: 'texts', texts }   the abstracts, in the same order:
//                              { abstract, abstract_alt } or null. Builds the
//                              full index (about a second).
//   { type: 'query', id, q, off }   a search; only the latest one waiting
//                              is answered (older ones are dropped).
//   { type: 'find', id, q, off }    a search that is always answered (the
//                              second group of the Compare lens): { type:
//                              'found', id, hits (Int32Array of positions) }
//   { type: 'compare', id, a, b }   the typical words of two groups of
//                              theses (positions, Int32Array): { type:
//                              'compared', id, phase, nA, nB, a, b, words, ms }
//   { type: 'findmany', id, qs }    many searches at once (a term list): { type:
//                              'foundmany', id, hits (one Int32Array of positions per query) }
// Messages out:
//   { type: 'ready', phase: 'titles' | 'full', stats }   an index is built
//   { type: 'result', id, phase, hits, scores, terms, warnings, ms }
//                              (rank.js says what hits, scores and terms are)
//   { type: 'error', id, message }

import { buildIndex } from './index.js'
import { parseQuery } from './query.js'
import { runQuery } from './rank.js'
import { compareGroups } from './compare.js'

let docs = null // the thesis fields, kept until the full index is built
let texts = null // abstracts that came before the theses (should not happen)
let index = null
let phase = 'none'
let waiting = null // the latest query not yet answered
let scheduled = false

/** Build an index from what has arrived, and say so. Why the texts are
 *  dropped afterwards: the main thread has them; the worker needs only the index. */
function build() {
  if (!docs) return
  if (texts) {
    texts.forEach((t, i) => t && Object.assign(docs[i], t))
    texts = null
    phase = 'full'
  } else {
    phase = 'titles'
  }
  index = buildIndex(docs)
  if (phase === 'full') docs = null
  postMessage({ type: 'ready', phase, stats: index.stats })
}

/** Answer the latest waiting query. Why not every query: while the index
 *  was being built, several keystrokes may have queued up; only the last
 *  one matters. */
function answer() {
  scheduled = false
  if (!index) return // answered after the first build instead (the client asks again)
  const m = waiting
  waiting = null
  if (!m) return
  try {
    const t0 = performance.now()
    const parsed = parseQuery(m.q)
    const r = runQuery(index, parsed, m.off ?? {})
    const msg = { type: 'result', id: m.id, phase, ...r, warnings: parsed.warnings, ms: performance.now() - t0 }
    postMessage(msg, [msg.hits.buffer, msg.scores.buffer])
  } catch (e) {
    postMessage({ type: 'error', id: m.id, message: String(e?.message ?? e) })
  }
}

/** Answer a 'find' or 'compare' message at once (not dropped for a newer one;
 *  the index may still be missing, then the answer is an empty one). */
function answerOnce(m) {
  try {
    const t0 = performance.now()
    if (!index) {
      postMessage({ type: m.type === 'find' ? 'found' : m.type === 'findmany' ? 'foundmany' : 'compared', id: m.id, phase, hits: m.type === 'findmany' ? m.qs.map(() => new Int32Array(0)) : new Int32Array(0), nA: 0, nB: 0, a: [], b: [], words: 0, ms: 0 })
    } else if (m.type === 'findmany') {
      // an unusable query (empty) gives no hits; each is run as a single search
      const hits = m.qs.map((q) => (q.trim() ? runQuery(index, parseQuery(q), {}).hits : new Int32Array(0)))
      postMessage({ type: 'foundmany', id: m.id, phase, hits, ms: performance.now() - t0 }, hits.map((h) => h.buffer))
    } else if (m.type === 'find') {
      const r = runQuery(index, parseQuery(m.q), m.off ?? {})
      postMessage({ type: 'found', id: m.id, phase, hits: r.hits }, [r.hits.buffer])
    } else {
      const r = compareGroups(index, m.a, m.b)
      postMessage({ type: 'compared', id: m.id, phase, ...r, ms: performance.now() - t0 })
    }
  } catch (e) {
    postMessage({ type: 'error', id: m.id, message: String(e?.message ?? e) })
  }
}

onmessage = (e) => {
  const m = e.data
  if (m.type === 'theses') {
    docs = m.docs
    build()
  } else if (m.type === 'texts') {
    texts = m.texts
    if (docs) build()
  } else if (m.type === 'find' || m.type === 'findmany' || m.type === 'compare') {
    answerOnce(m)
  } else if (m.type === 'query') {
    waiting = m
    if (!scheduled) {
      scheduled = true
      setTimeout(answer, 0)
    }
  }
}
