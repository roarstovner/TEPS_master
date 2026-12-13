// The loaded data and how far loading has come, for the interface.
// `data.status` is 'meta' -> 'theses' -> 'texts' -> 'done' (or 'error').
// `data.theses` is an array of thesis objects; `data.texts` is a Map from id
// to abstracts, or null until the background load is finished (search and
// the thesis page must cope with null).
import { loadMeta, loadTheses, loadTexts } from './load.js'

// A class with $state.raw fields: reassigning a field updates the page, but
// the 7 000 thesis objects are not wrapped in proxies (that would be slow).
class Data {
  status = $state.raw('meta')
  meta = $state.raw(null)
  theses = $state.raw([])
  texts = $state.raw(null)
  error = $state.raw(null)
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
