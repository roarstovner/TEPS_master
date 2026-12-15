// Fetching and reading the data files (public/data/). Plain functions, no
// state: data/data.svelte.js calls them and keeps the result.
//   meta.json      first (small, always revalidated; its `version` keys the cache)
//   theses.parquet next: one row per thesis, "||" fields split into arrays here
//   texts.parquet  last, in the background: abstracts (4.6 MB)
// Files are cached with the Cache API under the data version, so a repeat
// visit does not download them again; a new version replaces the old copy.
// Every cache access is guarded: without a cache the app still works.

import { parquetReadObjects } from 'hyparquet'
import { compressors } from 'hyparquet-compressors'

const CACHE = 'teps-theses-browser'

// Where the data files are, relative to the page (works under /TEPS_master/).
const dataUrl = (name) => new URL(`data/${name}`, document.baseURI).href

/** Fetch meta.json, always revalidated. */
export async function loadMeta() {
  const res = await fetch(dataUrl('meta.json'), { cache: 'no-cache' })
  if (!res.ok) throw new Error(`meta.json: HTTP ${res.status}`)
  return res.json()
}

/** A file as an ArrayBuffer, from the cache when it holds this version. */
async function fetchCached(name, version) {
  const url = dataUrl(name)
  const key = `${url}?v=${encodeURIComponent(version)}`
  let cache = null
  try {
    cache = await caches.open(CACHE)
    const hit = await cache.match(key)
    if (hit) return hit.arrayBuffer()
  } catch {
    cache = null
  }
  const res = await fetch(url)
  if (!res.ok) throw new Error(`${name}: HTTP ${res.status}`)
  const buf = await res.arrayBuffer()
  if (cache) {
    try {
      await cache.put(key, new Response(buf.slice(0)))
      for (const req of await cache.keys()) if (req.url.startsWith(`${url}?v=`) && req.url !== key) await cache.delete(req)
    } catch {
      // a full or blocked cache only costs the next visit a download
    }
  }
  return buf
}

/** "a||b" -> ["a", "b"]; empty or missing -> []. */
export function splitMulti(s) {
  return s ? String(s).split('||').filter(Boolean) : []
}

const MULTI = ['authors', 'supervisors', 'keywords', 'signals']

/** Turn one parquet row into a thesis object: numbers as numbers, multi-value
 *  fields as arrays, missing text as "". */
export function toThesis(row) {
  const o = { ...row }
  for (const k of MULTI) o[k] = splitMulti(row[k])
  o.year = Number(row.year)
  o.n_authors = Number(row.n_authors ?? 0)
  for (const k of ['title_alt', 'department', 'url', 'handle', 'course']) o[k] = row[k] ?? ''
  o.has_abstract = Boolean(row.has_abstract)
  o.has_pdf = Boolean(row.has_pdf) // an open PDF on the thesis's page in NVA
  o.embargo = row.embargo || null // ISO date when NVA only shows a notice, else null
  return o
}

/** All theses, as an array of plain objects. */
export async function loadTheses(version) {
  const buf = await fetchCached('theses.parquet', version)
  const rows = await parquetReadObjects({ file: buf, compressors })
  // `row` is the thesis's place in this list, which is also its row in
  // vectors.bin, neighbours.bin and map.parquet's order
  return rows.map((r, i) => Object.assign(toThesis(r), { row: i }))
}

/** The abstracts, as a Map: id -> { abstract, abstract_alt }. */
export async function loadTexts(version) {
  const buf = await fetchCached('texts.parquet', version)
  const rows = await parquetReadObjects({ file: buf, compressors })
  return new Map(rows.map((r) => [r.id, { abstract: r.abstract ?? '', abstract_alt: r.abstract_alt ?? '' }]))
}

/** Coverage: one row per institution and year (authors found, DBH
 *  graduates, coverage = authors / graduates). Brage columns are null from
 *  2025, so only the numbers the pages use are kept. */
export async function loadCoverage(version) {
  const buf = await fetchCached('coverage.parquet', version)
  const rows = await parquetReadObjects({ file: buf, compressors })
  return rows.map((r) => ({
    institution: r.institution,
    year: Number(r.year),
    theses: Number(r.theses ?? 0),
    authors: Number(r.authors ?? 0),
    graduates: Number(r.graduates ?? 0),
  }))
}

/** The map: x, y (0-1) and cluster per thesis (cluster -1 = no abstract), as
 *  Map id -> { x, y, cluster }, and the clusters (id, words, size, x, y). */
export async function loadMap(version) {
  const buf = await fetchCached('map.parquet', version)
  const rows = await parquetReadObjects({ file: buf, compressors })
  const clusters = JSON.parse(new TextDecoder().decode(await fetchCached('clusters.json', version)))
  return { points: new Map(rows.map((r) => [r.id, { x: r.x, y: r.y, cluster: r.cluster }])), clusters }
}

/** The 10 most similar theses of every thesis (neighbours.bin, 200 kB):
 *  { k, indices: Uint16Array, scores: Uint8Array }; thesis `row`'s neighbour
 *  r (0 = most similar) is at row * k + r in both. The layout is in
 *  neighbours.json. Throws if the file does not fit the theses. */
export async function loadNeighbours(version, n) {
  const info = JSON.parse(new TextDecoder().decode(await fetchCached('neighbours.json', version)))
  const buf = await fetchCached('neighbours.bin', version)
  if (info.n !== n) throw new Error(`neighbours: ${info.n} rows, ${n} theses`)
  const size = info.n * info.k
  return {
    k: info.k,
    indices: new Uint16Array(buf, info.indices_offset, size),
    scores: new Uint8Array(buf, info.scores_offset, size),
  }
}

/** The meaning vectors (vectors.bin, 2.7 MB): { dims, scale, vecs: Int8Array
 *  of n * dims numbers }, for meaning search. Throws if the file does not
 *  fit the theses. */
export async function loadVectors(version, n) {
  const info = JSON.parse(new TextDecoder().decode(await fetchCached('vectors.json', version)))
  const buf = await fetchCached('vectors.bin', version)
  if (info.n !== n) throw new Error(`vectors: ${info.n} rows, ${n} theses`)
  return { dims: info.dims, scale: info.scale, vecs: new Int8Array(buf, 0, info.n * info.dims) }
}
