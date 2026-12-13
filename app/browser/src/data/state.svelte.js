// The app state, in one place: which lens is shown, which thesis is open,
// and the selection (search + filters). Everything here is in the URL
// (data/url.js does the conversion); nothing else may keep view state that
// should survive a reload. Lenses read `app` and call the functions below.
//
//   app.lens                'front' | 'list' | 'trends' | ...
//   app.id                  the open thesis (NVA id) or null
//   app.split, app.measure  Trends: 'all'|'prog'|'inst', 'share'|'count'
//   app.colour              Map: 'cluster'|'prog'|'year'|'inst'
//   app.selection.q         the search text
//   app.selection.filters   { key: [values] }, any keys (see url.js)
//   app.selection.off       { term: [unticked word forms] }
//   app.selection.sort      'relevance' | 'year' | 'title'
//   view.result             the latest answer of the search (search/rank.js)
//   view.ranked             the search hits, best first, filters not applied
//   view.hits               the theses matching the selection (search AND
//                           filters), in the chosen order: "the current hits"
//   view.universe           all theses under the filters, without the search
//                           (the denominator for trends: hits / universe)
//   view.facets             counts per filter value (data/filters.js)
//   view.counts             the "N av M oppgaver" sentence
//   view.marker             what to mark in titles and snippets (search/snippet.js)
import { data } from './data.svelte.js'
import { decodeState, encodeState, emptyState } from './url.js'
import { engine, startEngine, indexTheses, indexTexts, searchTheses } from '../search/client.svelte.js'
import { makeMarker } from '../search/snippet.js'
import { t, num } from './i18n.js'
import { filterTheses, facetCounts, toggleValue, activeKeys } from './filters.js'

export const app = $state(decodeState(typeof location === 'undefined' ? '' : location.search))

/** The list's view state that is not in the URL: how many cards are shown
 *  ("Vis flere") and for which selection, so that going to a thesis and back
 *  keeps it, and a new selection starts again at the first page. */
export const PAGE = 50
export const ui = $state({ shown: PAGE, key: '', scroll: 0 })

/** Replace the whole state (used for back/forward). */
function applyState(s) {
  app.lens = s.lens
  app.id = s.id
  app.split = s.split
  app.measure = s.measure
  app.colour = s.colour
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

/** Close the thesis page. A thesis opened by a direct link has no list
 *  behind it (the lens is the Front), so the List is shown then. */
export function closeThesis() {
  if (app.lens === 'front') app.lens = 'list'
  app.id = null
}

/** Set the list of values of one filter (an empty list removes the filter). */
export function setFilter(key, values) {
  const f = { ...app.selection.filters }
  if (values.length) f[key] = values
  else delete f[key]
  app.selection.filters = f
}

/** Add or remove one value of a filter (a checkbox, a chip, a supervisor name). */
export function toggleFilter(key, value) {
  app.selection.filters = toggleValue($state.snapshot(app.selection.filters), key, value)
}

/** Remove all filters; the search and sort stay. */
export function clearFilters() {
  app.selection.filters = {}
}

/** How many filters are in use (a year range counts as one). */
export const filterCount = () => activeKeys(app.selection.filters).length

/** Show the List with a new search text (a keyword was clicked), keeping
 *  the filters; unticked word forms belong to the old query and go. */
export function searchFor(q) {
  app.selection.q = q
  app.selection.off = {}
  app.id = null
  app.lens = 'list'
}

/** Show the List filtered on one supervisor (a name was clicked). */
export function filterSupervisor(name) {
  app.selection.filters = { ...app.selection.filters, sup: [name] }
  app.id = null
  app.lens = 'list'
}

/** The state that shows the List with `patch` added to the filters (a Trends
 *  point, a coverage cell). `keep`: keep the search and the other filters;
 *  otherwise start from an empty selection. Used for links and clicks. */
export function listState(patch, keep) {
  const sel = keep ? $state.snapshot(app.selection) : emptyState().selection
  return { ...emptyState(), lens: 'list', selection: { ...sel, filters: { ...sel.filters, ...patch } } }
}

/** Show the List as `listState` says. */
export function showList(patch, keep) {
  applyState(listState(patch, keep))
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

/** The search hits as thesis objects, in the search's order (relevance;
 *  newest first for an empty query), before any filter. */
function rankedHits(result, theses) {
  if (!result) return []
  const list = []
  for (const i of result.hits) if (theses[i]) list.push(theses[i])
  return list
}

/** Put the (already filtered) hits in the order the user chose: relevance
 *  (as they come), year (newest first, then relevance) or title. */
function sortHits(list, sort) {
  if (sort === 'year') return [...list].sort((a, b) => b.year - a.year) // a stable sort: relevance within a year
  if (sort === 'title') return [...list].sort((a, b) => collator.compare(a.title, b.title) || b.year - a.year)
  return list
}

/** Derived values shared by the lenses. Filters are applied to the full
 *  ranked list after the search, so the ranking is kept. */
class View {
  result = $state.raw(null) // null until the first answer
  ranked = $derived(rankedHits(this.result, data.theses))
  // `data.map` is read so that the cluster and lasso filters (which need the
  // map's fields on the theses) are applied again when the map has loaded.
  hits = $derived.by(() => {
    void data.map
    return sortHits(filterTheses(this.ranked, app.selection.filters), app.selection.sort)
  })
  universe = $derived.by(() => {
    void data.map
    return filterTheses(data.theses, app.selection.filters)
  })
  facets = $derived.by(() => {
    void data.map
    return facetCounts(this.ranked, app.selection.filters)
  })
  marker = $derived(makeMarker(this.result?.terms))
  /** "N av M oppgaver", and with a search and filters also how many the
   *  search found before the filters. */
  counts = $derived.by(() => {
    const base = { n: num(this.hits.length), total: num(data.theses.length) }
    const searching = app.selection.q.trim() !== ''
    return filterCount() && searching ? t('list.counts.search', { ...base, m: num(this.ranked.length) }) : t('list.counts', base)
  })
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
