// The selection, lens and open thesis <-> the URL query string. Pure
// functions, no browser calls, so they are easy to test.
//
// Keys (only values that differ from the defaults are written):
//   lens=list|trends|map|compare|screening|about   (none = Front)
//   id=<nva id>      opens one thesis (the thesis page, any lens behind it)
//   q=<text>         the search. In meaning mode it can be a pasted idea or
//                    abstract of up to 2 000 characters; as a URL that is
//                    2 000 to 6 000 characters (Norwegian letters take 6 each when
//                    encoded), which browsers and GitHub Pages accept, but a
//                    link in an e-mail or chat may be cut. Not an issue to fix
//                    now; if it is, send the text in the URL hash instead.
//   sort=year|title  (default: relevance)
//   mode=meaning    meaning search (default: words, not written)
//   n=50|200        meaning search: how many of the most similar theses (default 100)
//   off=<term>:<form>  an unticked word form, repeated
//   split=prog|inst  Trends: one line per programme or institution (default: one line)
//   measure=count    Trends: counts instead of shares (default: share)
//   terms=lk20|eks|own  Trends: show a term list (a bundled one, or "own" = the one
//                   the visitor loaded, kept in localStorage; default: the line chart)
//   termsby=inst    Trends, term list: columns are institutions (default: years)
//   colour=prog|year|inst  Map: colour the dots by programme, year or institution (default: cluster)
//   seed=<text>     Screening: the seed of the random sample (a new one is made when missing)
//   sample=20|50|100  Screening: the size of the sample (default 50)
//   b=own|all       Compare: the second group B is "et eget utvalg" or all theses
//                   (default: the rest, not written); only written on the Compare lens
//   b_q=<text>, b_<filter>=<value>   Compare: B's own search and filters, the same
//                   keys as A's with the prefix b_ (b_inst=ntnu, b_y=2025-2025);
//                   written when B is "own"
//   <anything else>=<value>, repeated   a filter: `inst=ntnu&inst=hvl`; the map's
//     `cluster=3&cluster=7` and `lasso=<text>` are filters like any other
// A filter is any key not named above; its value is a list of strings. So
// filters (#45) need no change here: add a key to `state.filters` and it
// travels in the URL. Values are strings; a filter that wants numbers
// (a year range) converts them where it uses them.

import { SIZES, DEFAULT_SIZE, MAX_QUERY } from '../meaning/rank.js'
import { SAMPLE_SIZES, DEFAULT_SAMPLE, cleanSeed } from './screening.js'
export { SIZES, DEFAULT_SIZE, MAX_QUERY }

export const LENSES = ['front', 'list', 'trends', 'map', 'compare', 'screening', 'about', 'help']
export const SORTS = ['relevance', 'year', 'title']
export const SPLITS = ['all', 'prog', 'inst']
export const MEASURES = ['share', 'count']
export const TERM_LISTS = ['lk20', 'eks', 'own']
export const COLOURS = ['cluster', 'prog', 'year', 'inst']
export const MODES = ['words', 'meaning']
export const B_MODES = ['rest', 'all', 'own']
export const B_PREFIX = 'b_'
const RESERVED = ['lens', 'id', 'q', 'sort', 'off', 'split', 'measure', 'terms', 'termsby', 'colour', 'mode', 'n', 'seed', 'sample', 'b']

/** The state of a bare URL: Front, empty selection. */
export const emptyState = () => ({
  lens: 'front',
  id: null,
  split: 'all', // Trends: one line, or one per programme / institution
  measure: 'share', // Trends: share of the theses, or counts
  terms: '', // Trends: the term list shown ('' = the line chart)
  termsBy: 'year', // Trends, term list: columns are years or institutions ('inst')
  colour: 'cluster', // Map: what the dots are coloured by
  seed: '', // Screening: the seed of the sample ('' = make one)
  sample: DEFAULT_SAMPLE, // Screening: the size of the sample
  compare: { b: 'rest', q: '', filters: {} }, // Compare: the second group B ('rest' | 'all' | 'own' with its own q and filters)
  selection: { q: '', filters: {}, off: {}, sort: 'relevance', mode: 'words', n: DEFAULT_SIZE },
})

/** State -> query string (without "?"). */
export function encodeState(s) {
  const p = new URLSearchParams()
  if (s.lens !== 'front') p.set('lens', s.lens)
  if (s.id) p.set('id', s.id)
  if (s.lens === 'trends') {
    if (s.split !== 'all') p.set('split', s.split)
    if (s.measure !== 'share') p.set('measure', s.measure)
    if (s.terms) {
      p.set('terms', s.terms)
      if (s.termsBy === 'inst') p.set('termsby', 'inst')
    }
  }
  if (s.lens === 'map' && s.colour !== 'cluster') p.set('colour', s.colour)
  if (s.lens === 'screening') {
    if (s.seed) p.set('seed', s.seed)
    if (s.sample !== DEFAULT_SAMPLE) p.set('sample', String(s.sample))
  }
  if (s.lens === 'compare') {
    if (s.compare.b !== 'rest') p.set('b', s.compare.b)
    if (s.compare.b === 'own') {
      if (s.compare.q) p.set(`${B_PREFIX}q`, s.compare.q)
      for (const [key, values] of Object.entries(s.compare.filters)) for (const v of values) p.append(B_PREFIX + key, v)
    }
  }
  const { q, filters, off, sort, mode, n } = s.selection
  if (mode === 'meaning') {
    p.set('mode', 'meaning')
    if (n !== DEFAULT_SIZE) p.set('n', String(n))
  }
  if (q) p.set('q', mode === 'meaning' ? q.slice(0, MAX_QUERY) : q)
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
  if (TERM_LISTS.includes(p.get('terms'))) s.terms = p.get('terms')
  if (p.get('termsby') === 'inst') s.termsBy = 'inst'
  if (COLOURS.includes(p.get('colour'))) s.colour = p.get('colour')
  s.seed = cleanSeed(p.get('seed'))
  if (SAMPLE_SIZES.includes(Number(p.get('sample')))) s.sample = Number(p.get('sample'))
  s.selection.q = p.get('q') ?? ''
  if (p.get('mode') === 'meaning') {
    s.selection.mode = 'meaning'
    s.selection.q = s.selection.q.slice(0, MAX_QUERY)
    const n = Number(p.get('n'))
    if (SIZES.includes(n)) s.selection.n = n
  }
  const sort = p.get('sort')
  if (SORTS.includes(sort)) s.selection.sort = sort
  for (const v of p.getAll('off')) {
    const i = v.indexOf(':') // the term is before the first colon
    if (i < 1) continue
    const term = v.slice(0, i)
    ;(s.selection.off[term] ??= []).push(v.slice(i + 1))
  }
  const b = p.get('b')
  if (B_MODES.includes(b)) s.compare.b = b
  for (const key of new Set(p.keys())) {
    if (RESERVED.includes(key)) continue
    if (key.startsWith(B_PREFIX)) {
      // B's own selection: the same keys as A's, with the prefix
      if (key === `${B_PREFIX}q`) s.compare.q = p.get(key) ?? ''
      else s.compare.filters[key.slice(B_PREFIX.length)] = p.getAll(key)
      continue
    }
    s.selection.filters[key] = p.getAll(key)
  }
  return s
}
