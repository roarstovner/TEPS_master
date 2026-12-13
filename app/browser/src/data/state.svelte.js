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
//   view.result             the latest answer of the search (search/rank.js)
//   view.hits               the theses matching the selection, in order
//   view.marker             what to mark in titles and snippets (search/snippet.js)
import { data } from './data.svelte.js'
import { decodeState, encodeState, emptyState } from './url.js'
import { engine, startEngine, indexTheses, indexTexts, searchTheses } from '../search/client.svelte.js'
import { makeMarker } from '../search/snippet.js'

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

/** Tick or untick a word form of a search term (the word-forms panel).
 *  Unticked forms of terms that are no longer in the query are dropped at
 *  the same time, so that the URL does not collect them; while typing they
 *  are kept (a term typed again gets its unticked forms back). */
export function setFormTicked(term, form, on) {
  const keys = new Set(view.result?.terms.map((x) => x.key) ?? [])
  const off = {}
  for (const [k, forms] of Object.entries(app.selection.off)) if (keys.has(k)) off[k] = forms.filter((f) => f !== form || k !== term)
  if (!on) (off[term] ??= []).push(form)
  for (const k of Object.keys(off)) if (!off[k].length) delete off[k]
  app.selection.off = off
}

const collator = new Intl.Collator('nb')

/** The hits as thesis objects, in the order the user chose: relevance (the
 *  search's order; newest first for an empty query), year (newest first,
 *  then relevance) or title. Filters (#45) belong here too, applied to the
 *  full ranked list after the search, so that the order is kept. */
function orderHits(result, theses, sort) {
  if (!result) return []
  const list = []
  for (const i of result.hits) if (theses[i]) list.push(theses[i])
  if (sort === 'year') list.sort((a, b) => b.year - a.year) // a stable sort: relevance within a year
  else if (sort === 'title') list.sort((a, b) => collator.compare(a.title, b.title) || b.year - a.year)
  return list
}

/** Derived values shared by the lenses. */
class View {
  result = $state.raw(null) // null until the first answer
  hits = $derived(orderHits(this.result, data.theses, app.selection.sort))
  marker = $derived(makeMarker(this.result?.terms))
}
export const view = new View()

/** Start the search: the worker gets the theses and the abstracts as they
 *  load, and the search runs again whenever the query, the unticked forms
 *  or the index change. Call once from App; returns a stop function. */
export function startSearch() {
  const stopEngine = startEngine()
  const stop = $effect.root(() => {
    $effect(() => {
      if (data.theses.length) indexTheses(data.theses)
    })
    $effect(() => {
      if (data.texts) indexTexts(data.theses, data.texts)
    })
    $effect(() => {
      const q = app.selection.q
      const off = $state.snapshot(app.selection.off)
      if (engine.phase === 'none') return
      searchTheses(q, off).then((r) => {
        if (r) view.result = r
      })
    })
  })
  return () => {
    stop()
    stopEngine()
  }
}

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
