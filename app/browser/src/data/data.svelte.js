// The loaded data and how far loading has come, for the interface.
// `data.status` is 'meta' -> 'theses' -> 'texts' -> 'done' (or 'error').
// `data.theses` is an array of thesis objects; `data.texts` is a Map from id
// to abstracts, or null until the background load is finished (search and
// the thesis page must cope with null).
import { loadMeta, loadTheses, loadTexts, loadCoverage } from './load.js'

// A class with $state.raw fields: reassigning a field updates the page, but
// the 7 000 thesis objects are not wrapped in proxies (that would be slow).
class Data {
  status = $state.raw('meta')
  meta = $state.raw(null)
  theses = $state.raw([])
  texts = $state.raw(null)
  coverage = $state.raw(null) // rows per institution x year; null until ensureCoverage() is done
  error = $state.raw(null)
  coverageError = $state.raw(null)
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
