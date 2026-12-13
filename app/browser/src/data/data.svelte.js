// The loaded data and how far loading has come, for the interface.
// `data.status` is 'meta' -> 'theses' -> 'texts' -> 'done' (or 'error').
// `data.theses` is an array of thesis objects; `data.texts` is a Map from id
// to abstracts, or null until the background load is finished (search and
// the thesis page must cope with null).
import { loadMeta, loadTheses, loadTexts, loadCoverage, loadMap, loadNeighbours } from './load.js'

// A class with $state.raw fields: reassigning a field updates the page, but
// the 7 000 thesis objects are not wrapped in proxies (that would be slow).
class Data {
  status = $state.raw('meta')
  meta = $state.raw(null)
  theses = $state.raw([])
  texts = $state.raw(null)
  coverage = $state.raw(null) // rows per institution x year; null until ensureCoverage() is done
  map = $state.raw(null) // { x, y, cluster, clusters } per thesis row; null until ensureMap() is done
  neighbours = $state.raw(null) // { k, indices, scores } of neighbours.bin; null until ensureNeighbours() is done
  error = $state.raw(null)
  coverageError = $state.raw(null)
  mapError = $state.raw(null)
}
export const data = new Data()

const set = (patch) => Object.assign(data, patch)

/** Load everything in order; call once from App (again to retry). */
export async function startLoading() {
  try {
    set({ status: 'meta', error: null })
    const meta = await loadMeta()
    set({ meta, status: 'theses' })
    const theses = await loadTheses(meta.version)
    set({ theses, status: 'texts' })
    const texts = await loadTexts(meta.version)
    set({ texts, status: 'done' })
  } catch (e) {
    set({ status: 'error', error: e.message })
  }
}

let coverageLoading = false

/** Load the coverage table when a lens needs it (About, Trends); safe to
 *  call again and again. Needs `data.meta` (its version keys the cache). */
export async function ensureCoverage() {
  if (data.coverage || coverageLoading || !data.meta) return
  coverageLoading = true
  try {
    data.coverage = await loadCoverage(data.meta.version)
  } catch (e) {
    data.coverageError = e.message
  } finally {
    coverageLoading = false
  }
}

let mapLoading = false

/** Load the map when a lens needs it (Map, or a cluster / lasso filter in the
 *  URL); safe to call again and again. Needs the theses. It gives every
 *  thesis object the fields `x`, `y`, `cluster` and `row` (its place in
 *  `data.theses`; the cluster and lasso filters read them), and sets
 *  `data.map = { x, y, cluster, clusters }` with the same numbers as typed
 *  arrays in the order of `data.theses`, for fast drawing. Setting `data.map`
 *  is also what tells the selection to be computed again. */
export async function ensureMap() {
  if (data.map || mapLoading || !data.meta || !data.theses.length) return
  mapLoading = true
  try {
    const { points, clusters } = await loadMap(data.meta.version)
    const n = data.theses.length
    const x = new Float32Array(n), y = new Float32Array(n), cluster = new Int16Array(n)
    data.theses.forEach((th, i) => {
      const p = points.get(th.id)
      th.row = i
      th.x = x[i] = p ? p.x : NaN
      th.y = y[i] = p ? p.y : NaN
      th.cluster = cluster[i] = p ? p.cluster : -1
    })
    data.map = { x, y, cluster, clusters }
  } catch (e) {
    data.mapError = e.message
  } finally {
    mapLoading = false
  }
}

let neighboursLoading = false

/** Load the "similar theses" table when the thesis page needs it (200 kB);
 *  safe to call again and again. Needs the theses. */
export async function ensureNeighbours() {
  if (data.neighbours || neighboursLoading || !data.meta || !data.theses.length) return
  neighboursLoading = true
  try {
    data.neighbours = await loadNeighbours(data.meta.version, data.theses.length)
  } catch (e) {
    console.error('neighbours:', e.message)
  } finally {
    neighboursLoading = false
  }
}
