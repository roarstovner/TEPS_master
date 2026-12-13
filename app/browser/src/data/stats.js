// Numbers for the Trends and About lenses (chainlink #47, #48). Pure
// functions, no browser calls, tested in stats.test.js.
//
// The idea of Trends: for each year, the SHARE of the theses that match the
// search: hits in that year / theses of that year under the same filters
// (`view.universe`, the denominator). Every point keeps both numbers so the
// interface can always say "12 av 1 266 oppgaver i 2023".

/** A denominator below this is too small to read a share from: the point is
 *  drawn hollow and the tooltip says so. */
export const SMALL_N = 30

/** At most this many lines when the chart is split. */
export const MAX_LINES = 8

/** [2022, 2026] -> [2022, 2023, 2024, 2025, 2026]. */
export function yearList([from, to]) {
  return Array.from({ length: to - from + 1 }, (_, i) => from + i)
}

/** Count theses per key (a function of the thesis) and year:
 *  Map key -> Map year -> n. */
function countBy(theses, keyOf) {
  const out = new Map()
  for (const th of theses) {
    const k = keyOf(th)
    let years = out.get(k)
    if (!years) out.set(k, (years = new Map()))
    years.set(th.year, (years.get(th.year) ?? 0) + 1)
  }
  return out
}

/** The points of one line: per year the hits `n`, the denominator `d`
 *  (theses of that year), `share` (null when d is 0) and `small` (d below
 *  SMALL_N). `nHits` and `nAll` are Maps year -> count. */
function points(years, nHits, nAll) {
  return years.map((year) => {
    const n = nHits?.get(year) ?? 0
    const d = nAll?.get(year) ?? 0
    return { year, n, d, share: d ? n / d : null, small: d < SMALL_N }
  })
}

/** Which institutions get a line: the ones in the institution filter if
 *  there is one, else the largest in the universe; at most `max`, largest
 *  first. `limited` is true when some were left out. */
export function pickInstitutions(universe, chosen, max = MAX_LINES) {
  const size = new Map()
  for (const th of universe) size.set(th.institution, (size.get(th.institution) ?? 0) + 1)
  const pool = chosen?.length ? chosen : [...size.keys()]
  const sorted = [...pool].sort((a, b) => (size.get(b) ?? 0) - (size.get(a) ?? 0) || a.localeCompare(b))
  return { codes: sorted.slice(0, max), limited: sorted.length > max, fromFilter: !!chosen?.length }
}

/** The trend: { years, total: points, series: [{ key, points }] }.
 *  `hits` are the theses matching the selection, `universe` all theses under
 *  the filters without the search. `split` is 'all' (no series), 'prog'
 *  (one per programme in the universe, in the order of `programmeCodes`) or
 *  'inst' (the codes in `instCodes`). Each series is counted against its own
 *  denominator: the theses of that programme or institution. */
export function trend({ hits, universe, years, split = 'all', programmeCodes = [], instCodes = [] }) {
  const total = points(years, countBy(hits, () => 'x').get('x'), countBy(universe, () => 'x').get('x'))
  let series = []
  if (split === 'prog' || split === 'inst') {
    const keyOf = split === 'prog' ? (th) => th.programme : (th) => th.institution
    const h = countBy(hits, keyOf)
    const u = countBy(universe, keyOf)
    const keys = split === 'prog' ? programmeCodes.filter((k) => u.has(k)) : instCodes
    series = keys.map((key) => ({ key, points: points(years, h.get(key), u.get(key)) }))
  }
  return { years, total, series }
}

/** Coverage per year for the institutions in `codes` (null = all): authors
 *  found / DBH graduates, summed over the institutions, so that a dip in a
 *  line can be told from a dip in coverage. `rows` is data.coverage. */
export function coverageByYear(rows, years, codes = null) {
  const pick = codes?.length ? new Set(codes) : null
  return years.map((year) => {
    let authors = 0
    let graduates = 0
    for (const r of rows) {
      if (r.year !== year || (pick && !pick.has(r.institution))) continue
      authors += r.authors
      graduates += r.graduates
    }
    return { year, authors, graduates, share: graduates ? authors / graduates : null }
  })
}

/** The coverage table of About: for each institution a row with a cell per
 *  year ({ authors, graduates, share }, or null where DBH has no row), and
 *  the institution's total over all years; plus a totals row per year. */
export function coverageTable(rows, years, institutionCodes) {
  const cell = (list) => {
    const authors = list.reduce((s, r) => s + r.authors, 0)
    const graduates = list.reduce((s, r) => s + r.graduates, 0)
    return { authors, graduates, share: graduates ? authors / graduates : null }
  }
  const byInst = institutionCodes.map((code) => {
    const mine = rows.filter((r) => r.institution === code)
    return { code, cells: years.map((y) => { const l = mine.filter((r) => r.year === y); return l.length ? cell(l) : null }), total: cell(mine) }
  })
  return { rows: byInst, totals: years.map((y) => cell(rows.filter((r) => r.year === y))), grand: cell(rows) }
}

/** How many theses each signal found (a thesis found by several counts for
 *  each). `signalsOf` gives the single codes of a thesis. */
export function signalCounts(theses, signalCodes, signalsOf) {
  const out = new Map(signalCodes.map((c) => [c, 0]))
  for (const th of theses) for (const s of new Set(signalsOf(th))) if (out.has(s)) out.set(s, out.get(s) + 1)
  return out
}

/** Share of the theses of each institution that have each field filled in:
 *  { code: { n, abstract, abstract_alt, supervisors, keywords, department } }
 *  as numbers 0..1. `texts` (id -> {abstract, abstract_alt}) may be null
 *  while the abstracts load; then the English abstract is null. */
export function fillRates(theses, texts) {
  const acc = new Map()
  for (const th of theses) {
    const a = acc.get(th.institution) ?? { n: 0, abstract: 0, abstract_alt: 0, supervisors: 0, keywords: 0, department: 0 }
    a.n++
    if (th.has_abstract) a.abstract++
    if (texts?.get(th.id)?.abstract_alt) a.abstract_alt++
    if (th.supervisors.length) a.supervisors++
    if (th.keywords.length) a.keywords++
    if (th.department) a.department++
    acc.set(th.institution, a)
  }
  const out = {}
  for (const [code, a] of acc) {
    out[code] = { n: a.n }
    for (const k of ['abstract', 'abstract_alt', 'supervisors', 'keywords', 'department']) out[code][k] = k === 'abstract_alt' && !texts ? null : a[k] / a.n
  }
  return out
}

/** Theses with an unknown programme: how many in all, and per year. */
export function unknownProgramme(theses) {
  const perYear = new Map()
  let n = 0
  for (const th of theses) {
    if (th.programme !== 'unknown') continue
    n++
    perYear.set(th.year, (perYear.get(th.year) ?? 0) + 1)
  }
  return { n, perYear }
}
