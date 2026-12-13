// The logic of the Compare lens (chainlink #54), apart from the typical
// words (search/compare.js, which runs in the worker). Pure functions, no
// browser calls, tested in compare.test.js.
//
// A is the current selection (view.hits). B is one of
//   rest  theses under the same filters that are not in A (view.universe
//         minus A)
//   all   all theses
//   own   its own search and filters, kept in the URL with the prefix b_
//         (data/url.js); the filters are the same kind as A's, so
//         data/filters.js does the work.

import { filterTheses, yearsValue } from './filters.js'

/** The theses of `universe` that are not in `hits`, in the order of `universe`. */
export function restOf(universe, hits) {
  const inA = new Set(hits)
  return universe.filter((th) => !inA.has(th))
}

/** B's own selection: the theses at `positions` (the answer of the search,
 *  best first), or all theses when there is no search text (`positions`
 *  null), then the filters. */
export function ownTheses(all, positions, filters) {
  const base = positions ? Array.from(positions, (i) => all[i]).filter(Boolean) : all
  return filterTheses(base, filters)
}

/** The theses of group B for a mode: 'rest', 'all' or 'own' (`own` is the
 *  list from `ownTheses`). */
export function groupB(mode, { hits, universe, all, own }) {
  if (mode === 'all') return all
  if (mode === 'own') return own
  return restOf(universe, hits)
}

/** The distribution of a group over keys: [{ key, n, share }], with `share`
 *  = n / the size of the group (null for an empty group), in the order of
 *  `keys`. `keyOf(thesis)` gives a thesis's key. */
export function distribution(theses, keys, keyOf) {
  const count = new Map(keys.map((k) => [k, 0]))
  for (const th of theses) {
    const k = keyOf(th)
    if (count.has(k)) count.set(k, count.get(k) + 1)
  }
  return keys.map((key) => ({ key, n: count.get(key), share: theses.length ? count.get(key) / theses.length : null }))
}

/** The clusters whose share differs most between A and B: [{ id, a, b,
 *  shareA, shareB, diff }] (diff = shareA - shareB), the `top` largest
 *  |diff|, biggest first. Theses without an abstract (cluster -1) are not
 *  clusters, but they stay in the denominators. `clusterOf(th)` gives the
 *  cluster number. */
export function clusterDifferences(A, B, clusterOf, top = 8) {
  const count = (list) => {
    const m = new Map()
    for (const th of list) {
      const c = clusterOf(th)
      if (c >= 0) m.set(c, (m.get(c) ?? 0) + 1)
    }
    return m
  }
  const ca = count(A)
  const cb = count(B)
  const out = []
  for (const id of new Set([...ca.keys(), ...cb.keys()])) {
    const a = ca.get(id) ?? 0
    const b = cb.get(id) ?? 0
    const shareA = A.length ? a / A.length : 0
    const shareB = B.length ? b / B.length : 0
    out.push({ id, a, b, shareA, shareB, diff: shareA - shareB })
  }
  return out.sort((x, y) => Math.abs(y.diff) - Math.abs(x.diff) || x.id - y.id).slice(0, top)
}

/** The last year with all its theses: the last year of the data, or the one
 *  before it when the last is incomplete (meta.last_year_incomplete). */
export const lastFullYear = (meta) => (meta.last_year_incomplete ? meta.years[1] - 1 : meta.years[1])

/** A search text with a word added: "lesing" + "ordforråd" -> "lesing ordforråd". */
export const withWord = (q, word) => `${String(q ?? '').trim()} ${word}`.trim()

/** Preset "MGLU 1-7 mot MGLU 5-10": the same search and filters on both
 *  sides, except the programme. Gives { selection, compare } to put in
 *  `app` (selection = A's search and filters). */
export function presetProgrammes(selection, from = 'MGLU 1-7', to = 'MGLU 5-10') {
  const { prog, ...rest } = selection.filters
  return {
    selection: { ...selection, filters: { ...rest, prog: [from] } },
    compare: { b: 'own', q: selection.q, filters: { ...rest, prog: [to] } },
  }
}

/** Preset "Første mot siste hele år": the same search and filters, A in the
 *  first year of the data, B in the last full year (2022 against 2025 when
 *  2026 is incomplete). */
export function presetYears(selection, meta) {
  const { y, ...rest } = selection.filters
  const first = meta.years[0]
  const last = lastFullYear(meta)
  return {
    selection: { ...selection, filters: { ...rest, y: yearsValue(first, first) } },
    compare: { b: 'own', q: selection.q, filters: { ...rest, y: yearsValue(last, last) } },
  }
}

/** "Bytt A og B" when B is its own selection: the two searches and filter
 *  sets change places. Null for 'rest' and 'all' (they are defined from A). */
export function swapped(selection, compare) {
  if (compare.b !== 'own') return null
  return {
    selection: { ...selection, q: compare.q, off: {}, filters: compare.filters },
    compare: { b: 'own', q: selection.q, filters: selection.filters },
  }
}

/** Which preset the state is, for marking its button: 'prog', 'years' or null. */
export function activePreset(selection, compare, meta) {
  if (compare.b !== 'own') return null
  const canon = (o) => JSON.stringify(o, (k, v) => (v && typeof v === 'object' && !Array.isArray(v) ? Object.fromEntries(Object.entries(v).sort()) : v))
  const same = (a, b) => canon(a) === canon(b)
  for (const [id, p] of [['prog', presetProgrammes(selection)], ['years', presetYears(selection, meta)]]) {
    if (same(p.selection.filters, selection.filters) && same(p.compare, compare)) return id
  }
  return null
}
