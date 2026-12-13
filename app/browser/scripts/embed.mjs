// embed.mjs: meaning vectors, nearest neighbours, map and clusters (#51).
//
// WHAT IT DOES. Reads public/data/theses.parquet and texts.parquet, turns
// each thesis (title, abstract, keywords) into a 384-number vector with a
// small multilingual embedding model (it handles bokmål, nynorsk and
// English), and from the vectors makes:
//   vectors.bin + vectors.json  the RAW vectors as int8 (for meaning search in
//                               the browser, #53) and how to embed a query
//   neighbours.bin + .json      the 10 most similar theses per thesis, as row
//                               numbers (Uint16) and scores (Uint8)
//   map.parquet                 x, y on a 2D map (0-1) and a cluster number
//                               (-1 = no abstract: placed by title only)
//   clusters.json               4-5 distinctive words per cluster (automatic)
// The vectors only place theses near each other. No text is generated.
//
// HOW LONG. First run: roughly 15-30 minutes on a laptop CPU (the model is
// downloaded once, about 120 MB, into scripts/.cache/). Later runs only
// embed new or changed theses and take about 2 minutes (the map and the
// clusters are recomputed each time; they are seeded, so the same data give
// the same result).
//
// WHEN TO RERUN. After `Rscript data-raw/browser_data.R` has changed
// theses.parquet or texts.parquet. Run: npm run embed (in app/browser).
//
// WHY THESE CHOICES (also in DESIGN.md).
//  - Clusters: k-means (k-means++ start, seeded) on a 10-dimensional UMAP of
//    the vectors. UMAP keeps local neighbourhoods, so clusters follow the
//    same structure as the 2D map and look like regions on it, while still
//    using more than the two map dimensions to decide who belongs together.
//  - Only theses WITH an abstract shape the map and the clusters. A title
//    alone gives a weak, odd vector (short text), and the 470 title-only
//    theses formed an island of their own. Each is placed at the weighted
//    mean position of its 5 nearest theses with an abstract and gets
//    cluster -1; the map draws them hollow.
//  - Language centring: the model puts texts of one language together, so
//    English theses formed an island apart from Norwegian ones on the same
//    topic. Before UMAP, clusters and neighbours, each language group
//    (Norwegian = nob + nno, eng, other) has its mean vector subtracted and
//    the global mean added back (then length 1 again). vectors.bin keeps the
//    raw model vectors so that a query embedded in the browser matches them
//    directly; only the map, clusters and neighbours use centred vectors.
//    EMBED_CENTRE=off turns it off (to compare).
//  - Cluster words: class-based TF-IDF (as in BERTopic) on stems of title and
//    abstract; shown as the most frequent real word of each stem.

import fs from 'node:fs'
import path from 'node:path'
import crypto from 'node:crypto'
import { fileURLToPath } from 'node:url'
import { parquetReadObjects } from 'hyparquet'
import { compressors } from 'hyparquet-compressors'
import { parquetWriteBuffer } from 'hyparquet-writer'
import { UMAP } from 'umap-js'
import { words, stem } from '../src/search/text.js'
import { seededRandom, quantScale, quantize, topK, ctfidf, kmeans, centreByGroup, nearestTo, weightedPosition, packNeighbours } from './embed-helpers.mjs'

// Settings -----------------------------------------------------------------
const MODEL = process.env.EMBED_MODEL || 'Xenova/multilingual-e5-small'
const DTYPE = 'q8' // what transformers.js uses by default in the browser (wasm)
const PREFIX_PASSAGE = 'passage: '
const PREFIX_QUERY = 'query: '
const POOLING = 'mean' // then normalised to length 1
const MAX_TOKENS = 512
const N_NEIGHBOURS = 10
const N_CLUSTERS = 38
const SEED = 20260101
const CLUSTER_WORDS = 5
const PLACE_NEIGHBOURS = 5 // title-only theses: how many neighbours decide the position
const CENTRE = process.env.EMBED_CENTRE !== 'off'

const here = path.dirname(fileURLToPath(import.meta.url))
const dataDir = path.join(here, '..', 'public', 'data')
const cacheDir = path.join(here, '.cache', MODEL.replace(/\W+/g, '_') + '_' + DTYPE)
fs.mkdirSync(cacheDir, { recursive: true })
const t0 = Date.now()
const mins = () => ((Date.now() - t0) / 60000).toFixed(1) + ' min'

// Stop words (Norwegian and English), plus words typical of every thesis.
const STOP = new Set(`og i jeg det at en et den til er som på de med han av ikke ikkje der så var meg seg men ett har om vi min mitt ha hadde hun nå over da ved fra du ut sin dem oss opp man kan hans hvor eller hva skal selv sjøl her alle vil bli ble blei da blitt kunne inn når være kom noen noe ville dere deres som de dei eg ein ei eit har ho hennar hans mi mitt vår vårt dykk denne dette disse hvilke hvilken hvordan hvorfor også bare mellom både mot under etter gjennom hos uten samt slik sånn blant ulike ulik andre annen annet other både både
the of and a to in is that for it as with was on be by this are or from at an not which have has were been their its can these also between how into more than such other using used use
masteroppgave masteroppgaven oppgave oppgaven studie studien studiet denne hensikt formål problemstilling master thesis study aim research
informant informanter informantene undervisningsopplegget undervisningsopplegg problemstillingen funn funnene resultatene resultater lærere lærerne lærer elever elevene elev skolen skole skoler undervisning undervisningen støtte prosess prosessen
teachers students student school schools pupils teacher published files abstract classroom
question what about based interviews viste stort they them their work works through findings experience experiences education teaching learning understanding perspectives perspective way role important development practice
fokus erfaringer erfaring opplevelser opplevelse hvordan beskriver gjennomført gjennomføre bruk bruke brukt viser vise tre fire
å kvalitativ intervju intervjuer data analyse`.split(/\s+/))

// Read the data ------------------------------------------------------------
async function readParquet(file) {
  const b = fs.readFileSync(path.join(dataDir, file))
  return parquetReadObjects({ file: b.buffer.slice(b.byteOffset, b.byteOffset + b.byteLength), compressors })
}
const theses = await readParquet('theses.parquet')
const texts = new Map((await readParquet('texts.parquet')).map((r) => [r.id, r]))
const n = theses.length
const ids = theses.map((t) => t.id)
const idsHash = crypto.createHash('md5').update(ids.join('\n')).digest('hex')

// Text per thesis: title. abstract (else the other-language abstract, else
// the other-language title), then the keywords. The model cuts at 512 tokens.
const docText = theses.map((t) => {
  const x = texts.get(t.id) || {}
  const body = x.abstract || x.abstract_alt || t.title_alt || ''
  const kw = t.keywords ? ' Nøkkelord: ' + t.keywords.split('||').join(', ') + '.' : ''
  return `${t.title}. ${body}${kw}`
})
console.log(`${n} theses; model ${MODEL} (${DTYPE})`)

// Embeddings, with a cache ---------------------------------------------------
// The cache holds one float32 vector per thesis id with the md5 of its text.
const indexFile = path.join(cacheDir, 'index.json')
const vecFile = path.join(cacheDir, 'vectors.f32')
let cache = new Map() // id -> { hash, vec }
if (fs.existsSync(indexFile) && fs.existsSync(vecFile)) {
  const { dims, entries } = JSON.parse(fs.readFileSync(indexFile, 'utf8'))
  const buf = fs.readFileSync(vecFile)
  const all = new Float32Array(buf.buffer, buf.byteOffset, buf.byteLength / 4)
  entries.forEach((e, r) => cache.set(e.id, { hash: e.hash, vec: all.slice(r * dims, (r + 1) * dims) }))
}
function saveCache() {
  const entries = [...cache.entries()]
  const dims = entries[0][1].vec.length
  const all = new Float32Array(entries.length * dims)
  entries.forEach(([, e], r) => all.set(e.vec, r * dims))
  fs.writeFileSync(vecFile, Buffer.from(all.buffer))
  fs.writeFileSync(indexFile, JSON.stringify({ dims, entries: entries.map(([id, e]) => ({ id, hash: e.hash })) }))
}
const hashes = docText.map((s) => crypto.createHash('md5').update(PREFIX_PASSAGE + s).digest('hex'))
const todo = []
for (let i = 0; i < n; i++) if (cache.get(ids[i])?.hash !== hashes[i]) todo.push(i)
console.log(`${n - todo.length} from cache, ${todo.length} to embed`)

if (todo.length) {
  const { pipeline } = await import('@huggingface/transformers')
  const extractor = await pipeline('feature-extraction', MODEL, { dtype: DTYPE })
  // longest texts last so that batches have similar lengths (less padding)
  todo.sort((a, b) => docText[a].length - docText[b].length)
  const BATCH = 8
  const tStart = Date.now()
  for (let s = 0; s < todo.length; s += BATCH) {
    const rows = todo.slice(s, s + BATCH)
    const out = await extractor(rows.map((i) => PREFIX_PASSAGE + docText[i]), {
      pooling: POOLING, normalize: true, truncation: true, max_length: MAX_TOKENS,
    })
    const dims = out.dims[1]
    rows.forEach((i, r) => cache.set(ids[i], { hash: hashes[i], vec: Float32Array.from(out.data.slice(r * dims, (r + 1) * dims)) }))
    const done = s + rows.length
    if ((s / BATCH) % 25 === 0 || done === todo.length) {
      const per = (Date.now() - tStart) / done
      console.log(`  embedded ${done}/${todo.length}, about ${((todo.length - done) * per / 60000).toFixed(1)} min left`)
    }
    if ((s / BATCH) % 100 === 99) saveCache()
  }
  saveCache()
}
const dims = cache.get(ids[0]).vec.length
const flat = new Float32Array(n * dims)
ids.forEach((id, i) => flat.set(cache.get(id).vec, i * dims))
const rowsOf = (i) => flat.subarray(i * dims, (i + 1) * dims)

// Language centring and the set of theses that shape the map ---------------------
// withAbs[i]: the thesis has an abstract. Only those are used to fit UMAP and
// k-means and to compute the language means.
const withAbs = theses.map((t) => !!t.has_abstract)
const absRows = ids.map((_, i) => i).filter((i) => withAbs[i])
const group = theses.map((t) => (t.language === 'nob' || t.language === 'nno' ? 'no' : t.language))
let mapFlat = flat // what the map, clusters and neighbours use
if (CENTRE) {
  const c = centreByGroup(flat, dims, group, withAbs)
  mapFlat = c.flat
}
console.log(`${absRows.length} with abstract, ${n - absRows.length} title-only; language centring ${CENTRE ? 'on' : 'off'}`)

// How much do English theses sit among Norwegian ones? Of the 10 nearest
// theses (with abstract) of each English thesis with an abstract, the share
// that are English too; with a language-blind world it would be about the
// English share of the corpus (about 12 %).
function englishMixing(vectors) {
  const eng = absRows.filter((i) => group[i] === 'eng')
  let same = 0
  for (const i of eng) same += nearestTo(vectors.subarray(i * dims, (i + 1) * dims), vectors, dims, withAbs.map((a, j) => a && j !== i), 10).filter((b) => group[b.index] === 'eng').length
  return same / (eng.length * 10)
}
console.log(`English theses' nearest neighbours that are English: raw ${(englishMixing(flat) * 100).toFixed(0)} %${CENTRE ? `, centred ${(englishMixing(mapFlat) * 100).toFixed(0)} %` : ''} (English share ${(absRows.filter((i) => group[i] === 'eng').length / absRows.length * 100).toFixed(0)} %)`)

// Neighbours -----------------------------------------------------------------
const nbrs = []
for (let i = 0; i < n; i++) nbrs.push(topK(mapFlat, dims, n, i, N_NEIGHBOURS))
console.log(`neighbours done (${mins()})`)

// Sanity check: titles of the nearest neighbours of a few theses
for (const word of ['lesing', 'matematikkangst', 'kunstig intelligens', 'uteskole', 'mobbing', 'reading', 'artificial intelligence']) {
  const i = theses.findIndex((t) => t.title.toLowerCase().includes(word))
  if (i < 0) continue
  console.log(`\n* [${theses[i].language}] ${theses[i].title}`)
  for (const nb of nbrs[i].slice(0, 5)) console.log(`    ${nb.score.toFixed(3)}  [${theses[nb.index].language}] ${theses[nb.index].title.slice(0, 100)}`)
}

// Write a parquet file from columns
async function writeParquet(file, columns) {
  const columnData = Object.entries(columns).map(([name, [type, data]]) => ({ name, type, data }))
  const buf = parquetWriteBuffer({ columnData, createdBy: 'TEPS theses browser' })
  fs.writeFileSync(path.join(dataDir, file), Buffer.from(buf))
}
// neighbours.bin: see packNeighbours (indices first, then scores).
fs.rmSync(path.join(dataDir, 'neighbours.parquet'), { force: true })
fs.writeFileSync(path.join(dataDir, 'neighbours.bin'), packNeighbours(nbrs, N_NEIGHBOURS))
fs.writeFileSync(path.join(dataDir, 'neighbours.json'), JSON.stringify({
  n, k: N_NEIGHBOURS, ids_hash: idsHash,
  layout: 'neighbours.bin = n*k little-endian Uint16 row numbers (rows of theses.parquet), then n*k Uint8 scores. Row i, neighbour r (0 = most similar) is at i*k+r in both blocks. score/255 = cosine similarity in the language-centred space.',
  indices_offset: 0, scores_offset: n * N_NEIGHBOURS * 2, score_scale: 255,
  centred: CENTRE,
}, null, 1))

// Vectors as int8 (RAW model vectors, not centred) -----------------------------------
const vecs = ids.map((_, i) => rowsOf(i))
const scale = quantScale(vecs)
const q = new Int8Array(n * dims)
vecs.forEach((v, i) => q.set(quantize(v, scale), i * dims))
fs.writeFileSync(path.join(dataDir, 'vectors.bin'), Buffer.from(q.buffer))
fs.writeFileSync(path.join(dataDir, 'vectors.json'), JSON.stringify({
  model: MODEL, dtype: DTYPE, dims, scale, pooling: POOLING, normalize: true, max_tokens: MAX_TOKENS,
  prefix_query: PREFIX_QUERY, prefix_passage: PREFIX_PASSAGE, n, ids_hash: idsHash,
  ids_hash_note: 'md5 of the ids joined by newline, in theses.parquet order',
  centred: false,
  centred_note: 'These are the raw model vectors (value = int8 * scale), NOT language-centred: a query embedded in the browser matches them directly. The map, clusters and neighbours.bin use language-centred vectors (see embed.mjs).',
}, null, 1))

// Map and clusters ---------------------------------------------------------------
// Fitted on the theses with an abstract only. UMAP gets cosine distance (the
// vectors have length 1, so this is the same ordering as the model's similarity).
const points = absRows.map((i) => Array.from(mapFlat.subarray(i * dims, (i + 1) * dims)))
function umap(components, seed, nNeighbors, minDist) {
  return new UMAP({ nComponents: components, nNeighbors, minDist, random: seededRandom(seed), distanceFn: cosineDistance }).fit(points)
}
function cosineDistance(a, b) {
  let s = 0
  for (let i = 0; i < a.length; i++) s += a[i] * b[i]
  return 1 - s
}
console.log(`\nUMAP 2D ...`)
const xy = umap(2, SEED, 15, 0.1)
console.log(`UMAP 10D for clusters ... (${mins()})`)
const hi = umap(10, SEED + 1, 15, 0)
const labelAbs = kmeans(hi, N_CLUSTERS, seededRandom(SEED + 2))

// scale to 0-1 (same factor in both directions, so the map is not stretched)
const lo = [0, 1].map((d) => Math.min(...xy.map((p) => p[d])))
const span = Math.max(...[0, 1].map((d) => Math.max(...xy.map((p) => p[d])) - lo[d]))
const mx = new Float32Array(n)
const my = new Float32Array(n)
const label = new Int32Array(n).fill(-1) // -1 = title only
absRows.forEach((i, r) => {
  mx[i] = (xy[r][0] - lo[0]) / span
  my[i] = (xy[r][1] - lo[1]) / span
  label[i] = labelAbs[r]
})
// Title-only theses: the weighted mean position of their nearest theses with an abstract.
for (let i = 0; i < n; i++) {
  if (withAbs[i]) continue
  const near = nearestTo(mapFlat.subarray(i * dims, (i + 1) * dims), mapFlat, dims, withAbs, PLACE_NEIGHBOURS)
  ;[mx[i], my[i]] = weightedPosition(near, mx, my)
}
await writeParquet('map.parquet', {
  id: ['STRING', ids], x: ['FLOAT', Array.from(mx)], y: ['FLOAT', Array.from(my)], cluster: ['INT32', Array.from(label)],
})

// Cluster words (c-TF-IDF over stems of title + abstract, theses with an abstract) --
const stemCache = new Map()
const stemOf = (w) => { let s = stemCache.get(w); if (s === undefined) stemCache.set(w, (s = stem(w))); return s }
const surface = new Map() // cluster -> Map(stem -> Map(word -> count))
const stems = absRows.map((i, r) => {
  const t = theses[i]
  const x = texts.get(t.id) || {}
  const ws = words(`${t.title} ${x.abstract || x.abstract_alt || t.title_alt || ''}`).filter((w) => w.length > 2 && !/^\d+$/.test(w) && !STOP.has(w))
  const m = surface.get(labelAbs[r]) || surface.set(labelAbs[r], new Map()).get(labelAbs[r])
  return ws.map((w) => {
    const s = stemOf(w)
    const byWord = m.get(s) || m.set(s, new Map()).get(s)
    byWord.set(w, (byWord.get(w) || 0) + 1)
    return s
  })
})
const stopStems = new Set([...STOP].map(stemOf))
const top = ctfidf(stems, Array.from(labelAbs), { top: CLUSTER_WORDS, stop: stopStems })
const clusters = []
for (let c = 0; c < N_CLUSTERS; c++) {
  const members = absRows.filter((_, r) => labelAbs[r] === c)
  if (!members.length) continue
  const mean = (a) => members.reduce((s, i) => s + a[i], 0) / members.length
  const wordsOut = (top.get(c) || []).map((s) => [...surface.get(c).get(s)].sort((a, b) => b[1] - a[1])[0][0])
  clusters.push({ id: c, words: wordsOut, size: members.length, x: +mean(mx).toFixed(4), y: +mean(my).toFixed(4) })
}
fs.writeFileSync(path.join(dataDir, 'clusters.json'), JSON.stringify(clusters))

// Summary ----------------------------------------------------------------------
console.log(`\nModel ${MODEL} (${DTYPE}), ${dims} dims; total time ${mins()}`)
for (const c of [...clusters].sort((a, b) => b.size - a.size)) console.log(`  ${String(c.size).padStart(4)}  ${c.words.join(', ')}`)
for (const f of ['vectors.bin', 'vectors.json', 'neighbours.bin', 'neighbours.json', 'map.parquet', 'clusters.json'])
  console.log(`  ${f}: ${(fs.statSync(path.join(dataDir, f)).size / 1024).toFixed(0)} kB`)
