// The main thread's side of the search. Starts the search worker
// (worker.js), gives it the theses and, when they have loaded, the
// abstracts, and sends it the queries. data/state.svelte.js wires this to
// the selection; the lenses read the answer from `view` there.
//
//   engine.phase   'none' (no index yet) -> 'titles' (titles and keywords
//                  searchable; the interface says "Bygger søkeindeks …")
//                  -> 'full' (abstracts too)
//   searchTheses(q, off)  a Promise of the worker's answer (see rank.js and
//                  worker.js for its fields), or of null when a newer query
//                  was sent before it came back: only the latest answer is used.

class Engine {
  phase = $state('none')
  stats = $state.raw(null) // size and build time of the last index
  error = $state.raw(null)
}
export const engine = new Engine()

let worker = null
let lastId = 0
const pending = new Map() // query id -> its Promise's resolve
const onceReplies = new Map() // id of a find / compare -> its Promise's resolve
let sentTheses = null
let sentTexts = null

/** Start the worker; call once (from state.svelte.js). Returns a stop function. */
export function startEngine() {
  if (worker) return stopEngine
  try {
    worker = new Worker(new URL('./worker.js', import.meta.url), { type: 'module' })
  } catch (e) {
    engine.error = String(e?.message ?? e)
    return () => {}
  }
  worker.onmessage = (e) => {
    const m = e.data
    if (m.type === 'ready') {
      engine.stats = m.stats
      engine.phase = m.phase
      console.debug(`search index (${m.phase}):`, m.stats)
      return
    }
    const once = onceReplies.get(m.id) // a 'find' or 'compare' (always answered)
    if (once) {
      onceReplies.delete(m.id)
      once(m.type === 'error' ? null : m)
      return
    }
    const resolve = pending.get(m.id)
    pending.delete(m.id)
    if (m.type === 'error') {
      engine.error = m.message
      console.error('search:', m.message)
    } else {
      engine.error = null
    }
    resolve?.(m.type === 'result' ? m : null)
  }
  worker.onerror = (e) => {
    engine.error = String(e?.message ?? 'search worker failed')
  }
  return stopEngine
}

function stopEngine() {
  worker?.terminate()
  worker = null
  sentTheses = sentTexts = null
  engine.phase = 'none'
  dropPending()
  for (const resolve of onceReplies.values()) resolve(null)
  onceReplies.clear()
}

/** Answer every waiting query with null (it will never be applied). */
function dropPending() {
  for (const resolve of pending.values()) resolve(null)
  pending.clear()
}

/** Give the worker the theses (first index: titles and keywords). Only the
 *  fields the index reads are sent; positions are the thesis numbers. */
export function indexTheses(theses) {
  if (!worker || theses === sentTheses) return
  sentTheses = theses
  sentTexts = null
  worker.postMessage({
    type: 'theses',
    docs: theses.map((t) => ({ year: t.year, title: t.title, title_alt: t.title_alt, keywords: t.keywords })),
  })
}

/** Give the worker the abstracts (data.texts, a Map id -> { abstract,
 *  abstract_alt }), in the order of the theses it already has. */
export function indexTexts(theses, texts) {
  if (!worker || !texts || texts === sentTexts || theses !== sentTheses) return
  sentTexts = texts
  worker.postMessage({ type: 'texts', texts: theses.map((t) => texts.get(t.id) ?? null) })
}

/** Search: q is the query text, off the unticked forms ({ term: [forms] }).
 *  Resolves to the answer, or to null if a newer search overtook it. */
export function searchTheses(q, off = {}) {
  if (!worker) return Promise.resolve(null)
  dropPending()
  const id = ++lastId
  return new Promise((resolve) => {
    pending.set(id, resolve)
    worker.postMessage({ type: 'query', id, q, off })
  })
}

/** Send a message that is always answered (not replaced by a newer one). */
function askOnce(message) {
  if (!worker) return Promise.resolve(null)
  const id = ++lastId
  return new Promise((resolve) => {
    onceReplies.set(id, resolve)
    worker.postMessage({ ...message, id })
  })
}

/** The positions (in data.theses) of the theses that match a query, best
 *  first: the second group of the Compare lens. Null if the worker is gone. */
export async function findTheses(q, off = {}) {
  const r = await askOnce({ type: 'find', q, off })
  return r ? r.hits : null
}

/** Many queries at once (a term list): { hits: Int32Array[] (positions in
 *  data.theses, one per query; an empty query has none), ms, phase }, or null
 *  if the worker is gone. */
export function findMany(qs) {
  return askOnce({ type: 'findmany', qs })
}

/** The typical words of two groups of theses given as lists of positions in
 *  data.theses (see search/compare.js): { nA, nB, a, b, words, ms, phase }. */
export function compareWords(rowsA, rowsB) {
  return askOnce({ type: 'compare', a: Int32Array.from(rowsA), b: Int32Array.from(rowsB) })
}
