// The app state, in one place: which lens is shown, which thesis is open,
// and the selection (search + filters). Everything here is in the URL
// (data/url.js does the conversion); nothing else may keep view state that
// should survive a reload. Lenses read `app` and call the functions below.
//
//   app.lens                'front' | 'list' | 'trends' | ...
//   app.id                  the open thesis (NVA id) or null
//   app.selection.q         the search text
//   app.selection.filters   { key: [values] }, any keys (see url.js)
//   app.selection.off       { term: [unticked word forms] }
//   app.selection.sort      'relevance' | 'year' | 'title'
//   view.hits               the theses matching the selection
import { data } from './data.svelte.js'
import { decodeState, encodeState, emptyState } from './url.js'
import { searchTheses } from '../search/naive.js'

export const app = $state(decodeState(typeof location === 'undefined' ? '' : location.search))

/** Replace the whole state (used for back/forward). */
function applyState(s) {
  app.lens = s.lens
  app.id = s.id
  app.selection = s.selection
}

/** Show another lens; the selection is kept. Opening a lens closes the thesis. */
export function setLens(lens) {
  app.lens = lens
  app.id = null
}

export function openThesis(id) {
  app.id = id
}

export function closeThesis() {
  app.id = null
}

export function resetSelection() {
  app.selection = emptyState().selection
}

/** Derived values shared by the lenses. */
class View {
  hits = $derived(searchTheses(data.theses, app.selection))
}
export const view = new View()

/** The URL for a state, for links ("?lens=list&q=lesing"). */
export const hrefFor = (s) => '?' + encodeState(s)

// --- URL sync -------------------------------------------------------------
// The URL follows the state. Changing lens or opening a thesis adds a history
// entry (so Back works); typing and filtering only replace the current one.
// Back/forward (popstate) reads the state from the URL again.

/** Start following the state; call once from App. Returns a stop function. */
export function startUrlSync() {
  let last = { lens: app.lens, id: app.id }
  const stop = $effect.root(() => {
    $effect(() => {
      const s = $state.snapshot(app)
      const qs = encodeState(s)
      if (qs === location.search.replace(/^\?/, '')) return // the URL already says this
      const url = qs ? '?' + qs : location.pathname
      const moved = s.lens !== last.lens || s.id !== last.id
      last = { lens: s.lens, id: s.id }
      history[moved ? 'pushState' : 'replaceState'](null, '', url)
    })
  })
  const onPop = () => {
    const s = decodeState(location.search)
    last = { lens: s.lens, id: s.id }
    applyState(s)
  }
  addEventListener('popstate', onPop)
  return () => {
    stop()
    removeEventListener('popstate', onPop)
  }
}
