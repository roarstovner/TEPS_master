// The filters on the selection (chainlink #45): which theses pass, and the
// "facet" counts shown next to every filter value. Pure functions, no
// browser calls, tested in filters.test.js.
//
// A filter is a key in `selection.filters` with a list of strings (see
// url.js), so it travels in the URL without any extra code:
//   y=2022-2025   year range ("2023-" and "-2024" leave one end open)
//   inst=ntnu     institution code, repeated for several (any of them)
//   prog=MGLU 5-10  programme, repeated; "unknown" = Ukjent program
//   lang=nob      language (nob, nno, eng, other), repeated
//   authors2=1    only theses with two or more authors
//   abstract=1    only theses that have an abstract
//   signal=exam   signal that found the thesis, repeated (any of them)
//   sup=<name>    supervisor, repeated (any of them)
//   cluster=<n>   map cluster number, repeated (any of them); -1 = no abstract
//   lasso=<text>  an area drawn on the map (map/geometry.js: encodeLasso)
// The last two need the map data (th.cluster, th.x, th.y, set by
// ensureMap in data.svelte.js); until it is loaded they match nothing.
// Within one filter the values are OR (NTNU or HVL); different filters are
// AND. The counts next to a value are the standard faceted ones: how many
// of the search hits would remain if this value were chosen, given all the
// OTHER filters but not the filter's own (so that one can see what adding
// a second institution would give).

import { decodeLasso, pointInPolygon } from '../map/geometry.js'
import { topN } from '../meaning/rank.js'

export const LANGUAGES = ['nob', 'nno', 'eng', 'other']
export const LANGUAGE_LABEL = { nob: 'Bokmål', nno: 'Nynorsk', eng: 'Engelsk', other: 'Annet' }

/** "2022-2025" -> [2022, 2025]; "2023-" -> [2023, null]; null when empty
 *  or damaged. The first value of the list is used. */
export function parseYears(values) {
  const m = /^\s*(\d{4})?\s*-\s*(\d{4})?\s*$/.exec(values?.[0] ?? '')
  if (!m || (!m[1] && !m[2])) return null
  return [m[1] ? Number(m[1]) : null, m[2] ? Number(m[2]) : null]
}

/** [2022, 2025] -> ["2022-2025"]; [null, null] -> [] (no filter). */
export function yearsValue(from, to) {
  if (!from && !to) return []
  return [`${from ?? ''}-${to ?? ''}`]
}

/** The signals of a thesis as single codes: "course+exam" -> course, exam. */
export const signalsOf = (th) => th.signals.flatMap((s) => s.split('+')).filter(Boolean)

// One test per filter: does the thesis pass, given the filter's values?
// (Only called for filters that have values.)
const TESTS = {
  y: (th, v) => {
    const r = parseYears(v)
    return !r || ((r[0] == null || th.year >= r[0]) && (r[1] == null || th.year <= r[1]))
  },
  inst: (th, v) => v.includes(th.institution),
  prog: (th, v) => v.includes(th.programme),
  lang: (th, v) => v.includes(th.language),
  authors2: (th) => th.n_authors >= 2,
  abstract: (th) => th.has_abstract,
  signal: (th, v) => signalsOf(th).some((s) => v.includes(s)),
  sup: (th, v) => th.supervisors.some((s) => v.includes(s)),
  cluster: (th, v) => v.includes(String(th.cluster)),
  lasso: (th, v) => {
    const poly = lassoPolygon(v[0])
    return !poly || pointInPolygon(th.x, th.y, poly)
  },
}

// The decoded polygon of the last lasso text (decoding once, not per thesis).
let lastLasso = { text: null, poly: null }
function lassoPolygon(text) {
  if (lastLasso.text !== text) lastLasso = { text, poly: decodeLasso(text) }
  return lastLasso.poly
}
export const FILTER_KEYS = Object.keys(TESTS)

/** The keys of the filters that are in use (have a value). */
export const activeKeys = (filters) =>
  FILTER_KEYS.filter((k) => filters[k]?.length && (k !== 'y' || parseYears(filters[k])) && (k !== 'lasso' || lassoPolygon(filters[k][0])))

/** The filters that the thesis fails (a list of keys; empty = passes all). */
function failures(th, filters, active) {
  const out = []
  for (const k of active) if (!TESTS[k](th, filters[k])) out.push(k)
  return out
}

/** The theses that pass every filter, in the order given. This is also
 *  "all theses under the filters but without the search", the denominator
 *  that trends need: filterTheses(data.theses, selection.filters). */
export function filterTheses(theses, filters) {
  const active = activeKeys(filters)
  if (!active.length) return theses
  return theses.filter((th) => !failures(th, filters, active).length)
}

/** Facet counts for the theses in `hits` (the search hits, no filters
 *  applied yet): { inst: Map(code -> n), prog, lang, signal, sup, y: Map(year
 *  -> n), authors2: n, abstract: n }. Each count leaves out its own filter:
 *  a thesis that fails exactly one filter still counts for that one's
 *  values, and one that fails none counts for all of them. One pass. */
export function facetCounts(hits, filters) {
  const active = activeKeys(filters)
  const out = { y: new Map(), inst: new Map(), prog: new Map(), lang: new Map(), signal: new Map(), sup: new Map(), authors2: 0, abstract: 0 }
  const add = (map, k) => map.set(k, (map.get(k) ?? 0) + 1)
  for (const th of hits) {
    const fails = failures(th, filters, active)
    if (fails.length > 1) continue
    const ok = (key) => fails.length === 0 || fails[0] === key // passes all filters but its own
    if (ok('y')) add(out.y, th.year)
    if (ok('inst')) add(out.inst, th.institution)
    if (ok('prog')) add(out.prog, th.programme)
    if (ok('lang')) add(out.lang, th.language)
    if (ok('signal')) for (const s of new Set(signalsOf(th))) add(out.signal, s)
    if (ok('sup')) for (const s of th.supervisors) add(out.sup, s)
    if (ok('authors2') && th.n_authors >= 2) out.authors2++
    if (ok('abstract') && th.has_abstract) out.abstract++
  }
  return out
}

/** The filters without the one called `key` (a copy). */
export function without(filters, key) {
  const { [key]: _own, ...rest } = filters
  return rest
}

/** Meaning search: the `n` theses most similar to the text AMONG those that
 *  pass the filters (filter first, then take the top n), best first. `scores`
 *  is the cosine per thesis row (meaning/rank.js). */
export function meaningTop(theses, scores, n, filters) {
  return topN(filterTheses(theses, filters), scores, n)
}

/** Facet counts in meaning search. Same rule as `facetCounts` ("counts under
 *  all other filters, not its own"), but the hits are the top n, so for each
 *  dimension the top n is taken under all filters except that dimension's
 *  own, and its values are counted there. Similarities are computed once per
 *  query, so this is only a sort of the passing theses per dimension (a
 *  dimension without a filter shares the top n of all filters). */
export function meaningFacets(theses, scores, n, filters) {
  const full = meaningTop(theses, scores, n, filters)
  const out = facetCounts(full, filters) // right for every dimension that has no filter of its own
  for (const key of activeKeys(filters)) {
    if (!(key in out)) continue // cluster and lasso have no facet
    const rest = without(filters, key)
    const own = facetCounts(meaningTop(theses, scores, n, rest), rest)
    out[key] = own[key]
  }
  return out
}

/** Supervisors whose name contains `text` (ignoring case and accents), for
 *  the type-ahead: from all names in the data (`all`, name -> theses), with
 *  the count among the current hits (`counts`, the facet Map; 0 when the
 *  name is not among them), the most hits first, at most `max`. */
export function suggestSupervisors(all, counts, text, max = 8) {
  const fold = (s) => s.normalize('NFD').replace(/[\u0300-\u036f]/g, '').toLowerCase()
  const q = fold(text.trim())
  if (!q) return []
  return [...all]
    .filter(([name]) => fold(name).includes(q))
    .map(([name, total]) => ({ name, n: counts.get(name) ?? 0, total }))
    .sort((a, b) => b.n - a.n || b.total - a.total || a.name.localeCompare(b.name, 'nb'))
    .slice(0, max)
}

/** All supervisor names in the data (for the type-ahead when no search hit
 *  has them yet): Map name -> number of theses. */
export function allSupervisors(theses) {
  const m = new Map()
  for (const th of theses) for (const s of th.supervisors) m.set(s, (m.get(s) ?? 0) + 1)
  return m
}

/** A new filters object with `value` toggled in the list of `key`. */
export function toggleValue(filters, key, value) {
  const cur = filters[key] ?? []
  const next = cur.includes(value) ? cur.filter((v) => v !== value) : [...cur, value]
  const out = { ...filters, [key]: next }
  if (!next.length) delete out[key]
  return out
}
