// The selection, lens and open thesis <-> the URL query string. Pure
// functions, no browser calls, so they are easy to test.
//
// Keys (only values that differ from the defaults are written):
//   lens=list|trends|map|compare|screening|about   (none = Front)
//   id=<nva id>      opens one thesis (the thesis page, any lens behind it)
//   q=<text>         the search
//   sort=year|title  (default: relevance)
//   off=<term>:<form>  an unticked word form, repeated
//   split=prog|inst  Trends: one line per programme or institution (default: one line)
//   measure=count    Trends: counts instead of shares (default: share)
//   colour=prog|year|inst  Map: colour the dots by programme, year or institution (default: cluster)
//   <anything else>=<value>, repeated   a filter: `inst=ntnu&inst=hvl`; the map's
//     `cluster=3&cluster=7` and `lasso=<text>` are filters like any other
// A filter is any key not named above; its value is a list of strings. So
// filters (#45) need no change here: add a key to `state.filters` and it
// travels in the URL. Values are strings; a filter that wants numbers
// (a year range) converts them where it uses them.

export const LENSES = ['front', 'list', 'trends', 'map', 'compare', 'screening', 'about']
export const SORTS = ['relevance', 'year', 'title']
export const SPLITS = ['all', 'prog', 'inst']
export const MEASURES = ['share', 'count']
export const COLOURS = ['cluster', 'prog', 'year', 'inst']
const RESERVED = ['lens', 'id', 'q', 'sort', 'off', 'split', 'measure', 'colour']

/** The state of a bare URL: Front, empty selection. */
export const emptyState = () => ({
  lens: 'front',
  id: null,
  split: 'all', // Trends: one line, or one per programme / institution
  measure: 'share', // Trends: share of the theses, or counts
  colour: 'cluster', // Map: what the dots are coloured by
  selection: { q: '', filters: {}, off: {}, sort: 'relevance' },
})

/** State -> query string (without "?"). */
export function encodeState(s) {
  const p = new URLSearchParams()
  if (s.lens !== 'front') p.set('lens', s.lens)
  if (s.id) p.set('id', s.id)
  if (s.lens === 'trends') {
    if (s.split !== 'all') p.set('split', s.split)
    if (s.measure !== 'share') p.set('measure', s.measure)
  }
  if (s.lens === 'map' && s.colour !== 'cluster') p.set('colour', s.colour)
  const { q, filters, off, sort } = s.selection
  if (q) p.set('q', q)
  if (sort !== 'relevance') p.set('sort', sort)
  for (const [term, forms] of Object.entries(off)) for (const f of forms) p.append('off', `${term}:${f}`)
  for (const [key, values] of Object.entries(filters)) for (const v of values) p.append(key, v)
  return p.toString()
}

/** Query string (with or without "?") -> state. Unknown lens or sort fall
 *  back to the defaults, so a damaged URL still opens something sensible. */
export function decodeState(search) {
  const p = new URLSearchParams(search)
  const s = emptyState()
  const lens = p.get('lens')
  if (LENSES.includes(lens)) s.lens = lens
  s.id = p.get('id') || null
  if (SPLITS.includes(p.get('split'))) s.split = p.get('split')
  if (MEASURES.includes(p.get('measure'))) s.measure = p.get('measure')
  if (COLOURS.includes(p.get('colour'))) s.colour = p.get('colour')
  s.selection.q = p.get('q') ?? ''
  const sort = p.get('sort')
  if (SORTS.includes(sort)) s.selection.sort = sort
  for (const v of p.getAll('off')) {
    const i = v.indexOf(':') // the term is before the first colon
    if (i < 1) continue
    const term = v.slice(0, i)
    ;(s.selection.off[term] ??= []).push(v.slice(i + 1))
  }
  for (const key of new Set(p.keys())) {
    if (RESERVED.includes(key)) continue
    s.selection.filters[key] = p.getAll(key)
  }
  return s
}
