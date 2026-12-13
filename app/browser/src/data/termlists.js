// Term lists (chainlink #55): a list of terms, each a search expression in
// this app's query syntax, run against the theses and shown as a heatmap of
// the share of theses that match, per year or per institution. Pure
// functions, tested in termlists.test.js; the page is lib/TermLists.svelte.
//
// The file format is the one of the sibling course-plan browser
// (emneplan_LK20/LK20_terms.yaml): a YAML map with `terms`, a list of
//   - id, label       the name of the term
//     query           a search expression of this app (words with word forms,
//                     "phrases", OR, prefix*); without it the term is built
//                     from `variants`, `nynorsk` and `english` joined by OR
//     category        the group of the term (named in the top-level
//                     `categories: { key: { label } }`)
// Any other field (regex, strength, notes ...) is kept and ignored. This app
// has no regular expressions: a term with only `regex` cannot be run.

import { toCsv } from '../download/csv.js'
import { SMALL_N } from './stats.js'

const asList = (v) => (v == null ? [] : Array.isArray(v) ? v.map(String) : [String(v)])
const isObj = (v) => v != null && typeof v === 'object' && !Array.isArray(v)

/** The bundled lists: id (in the URL as `terms=`), file in public/termlists/. */
export const BUNDLED = [
  { id: 'lk20', file: 'LK20_terms.yml', label: 'LK20-begreper' },
  { id: 'eks', file: 'tverrfaglige_temaer.yml', label: 'Eksempel: tverrfaglige temaer' },
]
/** The id of a list the visitor pasted or opened (kept in localStorage). */
export const OWN = 'own'

/** A variant as a query term: a phrase (with spaces) is quoted. */
const variantTerm = (v) => (/\s/.test(v) && !/^".*"$/.test(v) ? `"${v.replace(/"/g, '')}"` : v)

/** The query of a term: its `query`, else its variants (`variants`,
 *  `nynorsk`, `english`) joined by OR; '' when it has neither (a term with
 *  only a regex cannot be run here). */
export function termQuery(t) {
  if (typeof t.query === 'string' && t.query.trim()) return t.query.trim()
  return [...asList(t.variants), ...asList(t.nynorsk), ...asList(t.english)]
    .map((v) => v.trim())
    .filter(Boolean)
    .map(variantTerm)
    .join(' OR ')
}

/** The terms of a YAML list: a list of term objects, of plain strings, or a
 *  map from a term to its query. Every term gets `id`, `label`, `query`. */
function toTerms(v) {
  const term = (fields, id) => {
    const t = { ...fields }
    t.id = String(t.id ?? id ?? t.label ?? '')
    t.label = String(t.label ?? t.id)
    t.query = termQuery(t)
    return t
  }
  const items = Array.isArray(v)
    ? v.map((x) => (isObj(x) ? term(x) : term({ query: String(x) }, String(x))))
    : isObj(v)
      ? Object.entries(v).map(([k, x]) => (isObj(x) ? term(x, k) : term({ query: Array.isArray(x) ? asList(x).map(variantTerm).join(' OR ') : String(x ?? '') }, k)))
      : []
  return items.map((t, i) => (t.id ? t : { ...t, id: `term${i + 1}`, label: t.label || `term${i + 1}` }))
}

/**
 * A term list from YAML text: { name, terms, categories }.
 * `yaml` is the yaml module (loaded on demand by the page: it is a separate
 * chunk); `name` is used when the file has none.
 * @throws when the text is not YAML or holds no term
 */
export function parseTermList(text, name, yaml) {
  const doc = yaml.parse(text)
  if (!isObj(doc)) throw new Error('Ikke en begrepsliste: forventet et YAML-kart med «terms»')
  const terms = toTerms(doc.terms)
  if (!terms.length) throw new Error('Fant ingen begreper (listen «terms» er tom)')
  const categories = isObj(doc.categories) ? Object.fromEntries(Object.entries(doc.categories).map(([k, v]) => [k, String(v?.label ?? k)])) : {}
  return { name: String(doc.name ?? name ?? 'Begrepsliste'), terms, categories }
}

/** The terms in groups, in the order the list names them: [{ key, label,
 *  terms }]. Terms without a category go in one group without a label. */
export function groupTerms(list) {
  const groups = []
  for (const term of list.terms) {
    const key = term.category == null ? '' : String(term.category)
    let g = groups.find((x) => x.key === key)
    if (!g) groups.push((g = { key, label: key ? (list.categories[key] ?? key) : '', terms: [] }))
    g.terms.push(term)
  }
  return groups
}

/** Which institutions are columns: those in the universe, alphabetical by
 *  label (never ranked by size). */
export function institutionColumns(universe, institutions) {
  const used = new Set(universe.map((th) => th.institution))
  return institutions
    .filter((i) => used.has(i.code))
    .sort((a, b) => a.label.localeCompare(b.label, 'nb'))
    .map((i) => ({ key: i.code, label: i.label, title: i.name }))
}

/**
 * The matrix: per term and column (a year or an institution) how many of the
 * theses in `universe` match, out of how many (the column's denominator).
 * @param {{theses, ...}} p
 *   universe  the theses under the filters; each has `row` (its position in data.theses)
 *   hits      per term the positions (Int32Array) of the theses that match; null = not run
 *   columns   [{ key, label }]: years (key = year) or institutions (key = code)
 *   by        'year' | 'inst'
 * @returns {{ denominators: number[], total: number, rows: ({cells, all}|null)[] }}
 *   a cell is { n, d, share, small } (share null when d is 0; small when d < SMALL_N);
 *   `all` is the same for the whole universe
 */
export function termMatrix({ universe, hits, columns, by }) {
  const colOf = new Map(columns.map((c, i) => [c.key, i]))
  const keyOf = by === 'year' ? (th) => th.year : (th) => th.institution
  // for each thesis row in the universe, the column it belongs to (-1: none)
  let maxRow = 0
  for (const th of universe) if (th.row > maxRow) maxRow = th.row
  const colAt = new Int32Array(maxRow + 1).fill(-1)
  const inU = new Uint8Array(maxRow + 1) // 1: the thesis is in the universe
  const denominators = columns.map(() => 0)
  for (const th of universe) {
    inU[th.row] = 1
    const c = colOf.get(keyOf(th))
    if (c == null) continue
    colAt[th.row] = c
    denominators[c]++
  }
  const total = universe.length
  const cell = (n, d) => ({ n, d, share: d ? n / d : null, small: d < SMALL_N })
  const rows = hits.map((h) => {
    if (!h) return null
    const n = columns.map(() => 0)
    let all = 0
    for (let i = 0; i < h.length; i++) {
      const r = h[i]
      if (r >= inU.length || !inU[r]) continue // a thesis outside the universe
      all++
      if (colAt[r] >= 0) n[colAt[r]]++
    }
    return { cells: n.map((x, i) => cell(x, denominators[i])), all: cell(all, total) }
  })
  return { denominators, total, rows }
}

/** The value that gets the darkest shade: the 95th percentile of the shares
 *  (one outlier should not make the rest pale); the largest when that is 0. */
export function shadeTop(values, q = 0.95) {
  const v = values.filter((x) => x != null).sort((a, b) => a - b)
  if (!v.length) return 0
  return v[Math.ceil(q * v.length) - 1] || v[v.length - 1]
}

/** The matrix as CSV (BOM): one row per term and column, with the counts, so
 *  that a share can be recomputed. */
export function matrixCsv({ listName, groups, columns, by, matrix, termIndex }) {
  const rows = []
  for (const g of groups) {
    for (const term of g.terms) {
      const m = matrix.rows[termIndex.get(term)]
      if (!m) continue
      const base = { list: listName, group: g.label, term_id: term.id, term_label: term.label, query: term.query, by: by === 'year' ? 'år' : 'institusjon' }
      columns.forEach((c, i) => rows.push({ ...base, column: c.key, n: m.cells[i].n, d: m.cells[i].d, share: m.cells[i].share }))
      rows.push({ ...base, column: 'alle', n: m.all.n, d: m.all.d, share: m.all.share })
    }
  }
  return toCsv(['list', 'group', 'term_id', 'term_label', 'query', 'by', 'column', 'n', 'd', 'share'], rows)
}

/** localStorage key of the list the visitor loaded. */
export const STORE_KEY = 'teps-termlist'

/** The stored list ({ name, text }) or null; storage may be blocked. */
export function loadStored(store) {
  try {
    store ??= globalThis.localStorage
    const v = JSON.parse(store.getItem(STORE_KEY) ?? 'null')
    return v && typeof v.text === 'string' ? v : null
  } catch {
    return null
  }
}

/** Keep the list's YAML text; false when storage fails. */
export function saveStored(name, text, store) {
  try {
    store ??= globalThis.localStorage
    store.setItem(STORE_KEY, JSON.stringify({ name, text }))
    return true
  } catch {
    return false
  }
}
