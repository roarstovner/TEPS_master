// The main thread's side of meaning search (chainlink #53): starts the
// model worker (worker.js) when the visitor asks, loads the thesis vectors
// (vectors.bin), and turns a text into a similarity score per thesis.
//
//   meaning.phase     'idle'    nothing started (the visitor has not agreed yet,
//                               or has not opened meaning search)
//                     'loading' downloading / starting the model, loading the vectors
//                     'ready'   a text can be searched
//                     'error'   see meaning.error
//   meaning.cached    the model was downloaded on this browser before, so it
//                     starts without asking (a flag in localStorage)
//   meaning.loaded / meaning.total   bytes of the model files so far
//   meaning.scores    Float32Array, the cosine of the searched text with each
//                     thesis (in the order of data.theses); null before the first search
//   meaning.text      the text those scores are for
//   meaning.ms        { load, embed, rank } timings of the last steps
//
// The pieces are kept apart: model download (worker), vectors (a plain
// fetch), scoring (rank.js, on this thread: 7 000 x 384 numbers take a few ms).
import { loadVectors } from '../data/load.js'
import { scoreAll } from './rank.js'

export const MODEL_MB = 135 // model (118 MB) + tokenizer (17 MB), see README
const FLAG = 'teps-meaning-model-cached'

const hasFlag = () => {
  try {
    return localStorage.getItem(FLAG) === '1'
  } catch {
    return false
  }
}

class Meaning {
  phase = $state('idle')
  cached = $state(hasFlag())
  loaded = $state(0)
  total = $state(0)
  error = $state.raw(null)
  scores = $state.raw(null)
  text = $state('')
  ms = $state.raw({ load: 0, embed: 0, rank: 0 })
  busy = $state(false) // a text is being embedded
}
export const meaning = new Meaning()

let worker = null
let vectors = null // { dims, scale, vecs }
let lastId = 0
const pending = new Map() // embed id -> resolve
const files = new Map() // file -> { loaded, total }

/** Start the model and the vectors (once). `version` is the data version,
 *  `n` the number of theses. Does nothing if already started. */
export function startMeaning(version, n) {
  if (meaning.phase === 'loading' || meaning.phase === 'ready') return
  meaning.phase = 'loading'
  meaning.error = null
  files.clear()
  Promise.all([loadVectors(version, n), startWorker()])
    .then(([v, ms]) => {
      vectors = v
      console.debug(`meaning search ready: model ${Math.round(ms)} ms`)
      meaning.ms = { ...meaning.ms, load: ms }
      meaning.phase = 'ready'
      meaning.cached = true
      try {
        localStorage.setItem(FLAG, '1')
      } catch {
        // without storage the visitor is asked again next time: harmless
      }
    })
    .catch((e) => fail(e.message ?? String(e)))
}

function fail(message) {
  meaning.error = message
  meaning.phase = 'error'
  worker?.terminate()
  worker = null
  for (const r of pending.values()) r(null)
  pending.clear()
  console.error('meaning search:', message)
}

/** Start the worker and ask it to load the model; resolves with the load time (ms). */
function startWorker() {
  return new Promise((resolve, reject) => {
    worker = new Worker(new URL('./worker.js', import.meta.url), { type: 'module' })
    worker.onmessage = (e) => {
      const m = e.data
      if (m.type === 'progress') {
        files.set(m.file, { loaded: m.loaded, total: m.total })
        let l = 0, t = 0
        for (const f of files.values()) { l += f.loaded; t += f.total }
        meaning.loaded = l
        meaning.total = t
      } else if (m.type === 'ready') {
        resolve(m.ms)
      } else if (m.type === 'vector') {
        pending.get(m.id)?.(m)
        pending.delete(m.id)
      } else if (m.type === 'error') {
        if (m.id) { pending.get(m.id)?.(null); pending.delete(m.id) }
        else reject(new Error(m.message))
      }
    }
    worker.onerror = (e) => reject(new Error(e.message || 'the model worker failed'))
    worker.postMessage({ type: 'load' })
  })
}

/** Search for a text: embeds it and scores every thesis. Resolves to true
 *  when `meaning.scores` was set, false if a newer search overtook it. */
export async function searchMeaning(text) {
  if (meaning.phase !== 'ready' || !worker) return false
  const id = ++lastId
  meaning.busy = true
  const t0 = performance.now()
  const answer = await new Promise((resolve) => {
    pending.set(id, resolve)
    worker.postMessage({ type: 'embed', id, text })
  })
  if (id !== lastId) return false // a newer text was sent meanwhile
  meaning.busy = false
  if (!answer) return false
  const t1 = performance.now()
  const scores = scoreAll(answer.vector, vectors.vecs, vectors.scale, vectors.dims)
  const t2 = performance.now()
  meaning.ms = { ...meaning.ms, embed: answer.ms, rank: t2 - t1, total: t2 - t0 }
  console.debug(`meaning search: embed ${Math.round(answer.ms)} ms, rank ${(t2 - t1).toFixed(1)} ms`)
  meaning.text = text
  meaning.scores = scores
  return true
}

/** Forget the scores (the text was emptied). */
export function clearMeaning() {
  lastId++
  meaning.busy = false
  meaning.scores = null
  meaning.text = ''
}
