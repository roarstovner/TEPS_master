// Screening (the lens "Sjekk søket", #50): a seeded random sample of the current
// hits, the tags a reader gives them (i = inkluder, e = ekskluder, m =
// kanskje, plus a note), and the precision of the search with a 95 %
// confidence interval. Pure functions, tested in screening.test.js; the lens
// is lenses/Screening.svelte.
//
// Precision = inkluder / (inkluder + ekskluder): of the hits the reader could
// judge, how many were relevant. It says nothing about recall (relevant
// theses the search missed). «Kanskje» is left out of the estimate.

import { t } from './i18n.js'
import { parseYears } from './filters.js'
import { toCsv } from '../download/csv.js'

export const SAMPLE_SIZES = [20, 50, 100]
export const DEFAULT_SAMPLE = 50

/** Tags with the key that sets each, and the word written in the CSV. */
export const TAGS = { i: 'include', e: 'exclude', m: 'maybe' }

/** A seed from the URL, cleaned: letters, digits, "-" and "_", at most 24
 *  characters; "" when nothing is left. */
export const cleanSeed = (s) => String(s ?? '').replace(/[^\p{L}\p{N}_-]/gu, '').slice(0, 24)

/** A new seed: six digits. */
export const newSeed = () => String(100000 + Math.floor(Math.random() * 900000))

/** A random generator giving numbers in [0, 1) from a seed text (FNV-1a hash
 *  into mulberry32): the same seed gives the same numbers everywhere. */
export function seededRandom(seed) {
  let h = 0x811c9dc5
  for (const ch of String(seed)) h = Math.imul(h ^ ch.codePointAt(0), 0x01000193)
  let a = h >>> 0
  return () => {
    a = (a + 0x6d2b79f5) | 0
    let x = Math.imul(a ^ (a >>> 15), 1 | a)
    x = (x + Math.imul(x ^ (x >>> 7), 61 | x)) ^ x
    return ((x ^ (x >>> 14)) >>> 0) / 4294967296
  }
}

/**
 * `n` of the ids, drawn at random without replacement. The ids are sorted
 * first, so the sample depends only on WHICH theses are in the selection,
 * not on the order they are listed in (sorting the list differently, or a
 * search that ranks differently, gives the same sample). The sample is
 * returned in the drawn order, which is random: the reader meets the theses
 * in no systematic order. All ids when there are no more than `n`.
 */
export function sampleIds(ids, n, seed) {
  const all = [...ids].sort((a, b) => (a < b ? -1 : a > b ? 1 : 0))
  const rnd = seededRandom(seed)
  const k = Math.min(n, all.length)
  for (let i = 0; i < k; i++) {
    const j = i + Math.floor(rnd() * (all.length - i))
    ;[all[i], all[j]] = [all[j], all[i]]
  }
  return all.slice(0, k)
}

/** The 95 % Wilson score interval for `k` of `n`: [low, high]; [0, 1] when n is 0. */
export function wilson(k, n, z = 1.959964) {
  if (!n) return [0, 1]
  const p = k / n
  const z2 = z * z
  const denom = 1 + z2 / n
  const centre = (p + z2 / (2 * n)) / denom
  const half = (z * Math.sqrt((p * (1 - p)) / n + z2 / (4 * n * n))) / denom
  return [Math.max(0, centre - half), Math.min(1, centre + half)]
}

/** Counts of the tags among the sample's ids, and the precision.
 *  @param {string[]} ids the ids of the sample
 *  @param {Object<string, {tag?: string, note?: string}>} tags
 *  @returns {{ n, i, e, m, rated, judged, precision, low, high }} `rated` =
 *    inkluder + ekskluder (what the estimate rests on); `judged` = every tag */
export function summarize(ids, tags) {
  const c = { i: 0, e: 0, m: 0 }
  for (const id of ids) {
    const tag = tags[id]?.tag
    if (tag in c) c[tag]++
  }
  const rated = c.i + c.e
  const [low, high] = wilson(c.i, rated)
  return { n: ids.length, ...c, rated, judged: rated + c.m, precision: rated ? c.i / rated : null, low: rated ? low : null, high: rated ? high : null }
}

/** A number the Norwegian way with two decimals: 0,84. */
export const dec2 = (x) => x.toFixed(2).replace('.', ',')

// --- what the selection is, in words ----------------------------------------

/** The filters as a short text: "År 2022–2025, NTNU, Bokmål". "ingen" without filters.
 *  `institutionLabel(code)` gives a short name. */
export function describeFilters(filters, institutionLabel = (c) => c) {
  const f = filters ?? {}
  const out = []
  const y = parseYears(f.y)
  if (y) out.push(t('filter.chip.year', { range: `${y[0] ?? ''}–${y[1] ?? ''}` }))
  for (const v of f.inst ?? []) out.push(institutionLabel(v))
  for (const v of f.prog ?? []) out.push(v === 'unknown' ? t('programme.unknown') : v)
  for (const v of f.lang ?? []) out.push(t(`lang.${v}`))
  if (f.authors2?.length) out.push(t('filter.authors2'))
  if (f.abstract?.length) out.push(t('filter.abstract'))
  for (const v of f.signal ?? []) out.push(v)
  for (const v of f.sup ?? []) out.push(t('filter.chip.sup', { name: v }))
  for (const v of f.cluster ?? []) out.push(t('screen.cluster', { n: v }))
  if (f.lasso?.length) out.push(t('filter.chip.lasso'))
  return out.length ? out.join(', ') : t('screen.noFilters')
}

/** Whether any filter is in use (an empty list is not). */
const hasFilters = (f) => Object.values(f ?? {}).some((v) => v.length)

/** The query as it is written in the sentence: «text», cut when long;
 *  "alle oppgaver" when empty. */
export function describeQuery(selection) {
  const q = String(selection.q ?? '').replace(/\s+/g, ' ').trim()
  if (!q) return t('screen.noQuery')
  const cut = q.length > 80 ? `${q.slice(0, 80)}…` : q
  return selection.mode === 'meaning' ? t('screen.meaningQuery', { q: cut, n: selection.n }) : `«${cut}»`
}

/** The sentence to copy into a text:
 *  "Presisjon for søket «mobbing» med filtrene År 2022–2025, NTNU: 0,84 (95 % KI 0,71–0,92; n = 50 trukket, 45 vurdert, frø 1234, dataversjon ...)" */
export function precisionSentence({ selection, institutionLabel, summary: s, seed, version }) {
  if (s.precision == null) return ''
  return t('screen.sentence', {
    query: describeQuery(selection),
    filters: hasFilters(selection.filters) ? t('screen.withFilters', { filters: describeFilters(selection.filters, institutionLabel) }) : t('screen.withoutFilters'),
    p: dec2(s.precision),
    low: dec2(s.low),
    high: dec2(s.high),
    n: s.n,
    rated: s.rated,
    seed,
    version,
  })
}

// --- where the tags are kept ---------------------------------------------------

/** The localStorage key of the tags: data version, selection and seed. A
 *  tag belongs to one sample of one selection of one data version, so a new
 *  search, other filters, another seed or a new harvest starts clean. The
 *  sort order is not part of it (it does not change the sample). */
export function storeKey(version, selection, seed) {
  const sorted = (o) => Object.entries(o ?? {}).filter(([, v]) => v.length).map(([k, v]) => [k, [...v].sort()]).sort(([a], [b]) => (a < b ? -1 : 1))
  const sel = [selection.mode, selection.q, selection.mode === 'meaning' ? selection.n : null, sorted(selection.filters), sorted(selection.off)]
  return `teps-screening:${version}:${seed}:${JSON.stringify(sel)}`
}

/** The tags under a key: { id: { tag, note } }; {} when there are none or
 *  storage is blocked. */
export function loadTags(key, store) {
  try {
    store ??= globalThis.localStorage
    const v = JSON.parse(store.getItem(key) ?? '{}')
    return v && typeof v === 'object' ? v : {}
  } catch {
    return {}
  }
}

/** Store the tags (an empty set removes the key); false when storage fails. */
export function saveTags(key, tags, store) {
  try {
    store ??= globalThis.localStorage
    if (Object.keys(tags).length) store.setItem(key, JSON.stringify(tags))
    else store.removeItem(key)
    return true
  } catch {
    return false
  }
}

// --- the CSV ---------------------------------------------------------------------

export const CSV_COLUMNS = [
  { name: 'id', type: 'character', description: 'Oppgavens id i NVA.' },
  { name: 'title', type: 'character', description: 'Tittel.' },
  { name: 'institution', type: 'character', description: 'Institusjonens kortkode.' },
  { name: 'year', type: 'integer', description: 'Publiseringsår.' },
  { name: 'tag', type: 'character', description: 'Vurderingen: include (inkluder), exclude (ekskluder) eller maybe (kanskje); tom når oppgaven ikke er vurdert.' },
  { name: 'note', type: 'character', description: 'Notat fra den som vurderte.' },
  { name: 'seed', type: 'character', description: 'Frøet som trakk oppgavene.' },
  { name: 'query', type: 'character', description: 'Søketeksten.' },
  { name: 'data_version', type: 'character', description: 'Dataversjonen oppgavene er hentet fra.' },
]

/** The rows of the screening CSV: one per thesis of the sample, in the drawn
 *  order, untagged ones too (tag empty). */
export function screeningRows(sample, tags, { seed, query, version }) {
  return sample.map((th) => ({
    id: th.id,
    title: th.title,
    institution: th.institution,
    year: th.year,
    tag: TAGS[tags[th.id]?.tag] ?? '',
    note: tags[th.id]?.note ?? '',
    seed,
    query,
    data_version: version,
  }))
}

export const screeningCsv = (sample, tags, info) => toCsv(CSV_COLUMNS.map((c) => c.name), screeningRows(sample, tags, info))
