// Small pure functions used by embed.mjs (kept apart so that they can be
// tested: see embed-helpers.test.js). No file or network access here.

/** A seeded random number generator (mulberry32): the same seed always
 *  gives the same numbers, so reruns of the map and the clusters repeat. */
export function seededRandom(seed) {
  let a = seed >>> 0
  return () => {
    a = (a + 0x6d2b79f5) >>> 0
    let t = a
    t = Math.imul(t ^ (t >>> 15), t | 1)
    t ^= t + Math.imul(t ^ (t >>> 7), t | 61)
    return ((t ^ (t >>> 14)) >>> 0) / 4294967296
  }
}

/** One scale for all vectors: the largest absolute value maps to 127.
 *  value is approximately int8 * scale. */
export function quantScale(vectors) {
  let max = 0
  for (const v of vectors) for (let i = 0; i < v.length; i++) max = Math.max(max, Math.abs(v[i]))
  return max / 127
}

/** Float vector -> Int8Array (rounded, clipped to -127..127). */
export function quantize(v, scale) {
  const out = new Int8Array(v.length)
  for (let i = 0; i < v.length; i++) out[i] = Math.max(-127, Math.min(127, Math.round(v[i] / scale)))
  return out
}

/** Int8Array -> Float32Array (the inverse of quantize, up to rounding). */
export function dequantize(q, scale) {
  const out = new Float32Array(q.length)
  for (let i = 0; i < q.length; i++) out[i] = q[i] * scale
  return out
}

/** The k nearest rows to row `i` by dot product (= cosine for unit vectors),
 *  excluding i itself. `flat` is a Float32Array of n rows of `dims`.
 *  Returns [{ index, score }] best first. */
export function topK(flat, dims, n, i, k) {
  const best = [] // sorted, at most k, worst last
  const a = i * dims
  for (let j = 0; j < n; j++) {
    if (j === i) continue
    let s = 0
    const b = j * dims
    for (let d = 0; d < dims; d++) s += flat[a + d] * flat[b + d]
    if (best.length < k || s > best[best.length - 1].score) {
      let p = best.length
      while (p > 0 && best[p - 1].score < s) p--
      best.splice(p, 0, { index: j, score: s })
      if (best.length > k) best.pop()
    }
  }
  return best
}

/**
 * Distinctive words per cluster (class-based TF-IDF, as in BERTopic).
 * `docs`: array of arrays of stems; `labels`: cluster number per doc.
 * For term t in cluster c: weight = tf(t,c) / words(c) * log(1 + A / tf(t)),
 * where A is the mean number of words per cluster and tf(t) the term's total
 * count over all clusters. Terms in more than `maxDocShare` of all documents
 * or in fewer than `minDocs` documents of the cluster are skipped.
 * Returns Map cluster -> [stem, ...] best first.
 */
export function ctfidf(docs, labels, { top = 6, maxDocShare = 0.25, minDocs = 3, stop = new Set() } = {}) {
  const clusters = [...new Set(labels)].sort((a, b) => a - b)
  const tf = new Map() // stem -> Map(cluster -> count)
  const docsIn = new Map() // stem -> Map(cluster -> number of documents)
  const df = new Map()
  const words = new Map(clusters.map((c) => [c, 0]))
  docs.forEach((d, i) => {
    const c = labels[i]
    const seen = new Set()
    for (const s of d) {
      if (stop.has(s)) continue
      words.set(c, words.get(c) + 1)
      if (!tf.has(s)) tf.set(s, new Map())
      tf.get(s).set(c, (tf.get(s).get(c) || 0) + 1)
      if (!seen.has(s)) {
        seen.add(s)
        df.set(s, (df.get(s) || 0) + 1)
        if (!docsIn.has(s)) docsIn.set(s, new Map())
        docsIn.get(s).set(c, (docsIn.get(s).get(c) || 0) + 1)
      }
    }
  })
  const A = [...words.values()].reduce((a, b) => a + b, 0) / clusters.length
  const out = new Map()
  for (const c of clusters) {
    const scored = []
    for (const [s, byCluster] of tf) {
      if (df.get(s) > maxDocShare * docs.length) continue
      if ((docsIn.get(s).get(c) || 0) < minDocs) continue
      const total = [...byCluster.values()].reduce((a, b) => a + b, 0)
      scored.push([s, ((byCluster.get(c) || 0) / words.get(c)) * Math.log(1 + A / total)])
    }
    scored.sort((a, b) => b[1] - a[1] || (a[0] < b[0] ? -1 : 1))
    out.set(c, scored.slice(0, top).map((x) => x[0]))
  }
  return out
}

/** k-means with k-means++ starting points on `points` (array of arrays),
 *  using the seeded generator `rand`. Returns the cluster number per point. */
export function kmeans(points, k, rand, iterations = 100) {
  const n = points.length
  const dim = points[0].length
  const d2 = (p, c) => {
    let s = 0
    for (let i = 0; i < dim; i++) s += (p[i] - c[i]) ** 2
    return s
  }
  const centres = [points[Math.floor(rand() * n)].slice()]
  const near = points.map((p) => d2(p, centres[0]))
  while (centres.length < k) {
    const total = near.reduce((a, b) => a + b, 0)
    let r = rand() * total
    let pick = 0
    while (pick < n - 1 && (r -= near[pick]) > 0) pick++
    centres.push(points[pick].slice())
    for (let i = 0; i < n; i++) near[i] = Math.min(near[i], d2(points[i], centres[centres.length - 1]))
  }
  const label = new Array(n).fill(-1)
  for (let it = 0; it < iterations; it++) {
    let changed = 0
    for (let i = 0; i < n; i++) {
      let best = 0
      let bd = Infinity
      for (let c = 0; c < k; c++) {
        const d = d2(points[i], centres[c])
        if (d < bd) { bd = d; best = c }
      }
      if (label[i] !== best) { label[i] = best; changed++ }
    }
    if (!changed) break
    const sum = centres.map(() => new Array(dim).fill(0))
    const cnt = new Array(k).fill(0)
    for (let i = 0; i < n; i++) { cnt[label[i]]++; for (let d = 0; d < dim; d++) sum[label[i]][d] += points[i][d] }
    for (let c = 0; c < k; c++) if (cnt[c]) centres[c] = sum[c].map((x) => x / cnt[c])
  }
  return label
}

/** Language mean-centring. The model puts texts of one language near each
 *  other, whatever they are about, so English theses form their own island.
 *  For each group (e.g. "no", "eng", "other") this subtracts the group's mean
 *  vector, adds back the global mean, and makes the length 1 again, so the
 *  groups lie on top of each other and topic decides who is near. The means
 *  are taken over the rows where `fit[i]` is true (theses with an abstract:
 *  title-only vectors are different in kind and would skew them), and applied
 *  to all rows. `flat`: Float32Array of n rows of `dims`; `groups`: a label
 *  per row. Returns { flat: new Float32Array, means: { group: Float32Array },
 *  global: Float32Array }. */
export function centreByGroup(flat, dims, groups, fit) {
  const n = groups.length
  const sum = new Map()
  const cnt = new Map()
  const total = new Float64Array(dims)
  let nTotal = 0
  for (let i = 0; i < n; i++) {
    if (!fit[i]) continue
    if (!sum.has(groups[i])) { sum.set(groups[i], new Float64Array(dims)); cnt.set(groups[i], 0) }
    const s = sum.get(groups[i])
    for (let d = 0; d < dims; d++) { s[d] += flat[i * dims + d]; total[d] += flat[i * dims + d] }
    cnt.set(groups[i], cnt.get(groups[i]) + 1)
    nTotal++
  }
  const global = Float32Array.from(total, (x) => x / nTotal)
  const means = {}
  for (const [g, s] of sum) means[g] = Float32Array.from(s, (x) => x / cnt.get(g))
  const out = new Float32Array(flat.length)
  for (let i = 0; i < n; i++) {
    const m = means[groups[i]] // a group without fitted rows is only shifted by nothing
    let len = 0
    for (let d = 0; d < dims; d++) {
      const v = flat[i * dims + d] - (m ? m[d] - global[d] : 0)
      out[i * dims + d] = v
      len += v * v
    }
    len = Math.sqrt(len) || 1
    for (let d = 0; d < dims; d++) out[i * dims + d] /= len
  }
  return { flat: out, means, global }
}

/** The k rows of `flat` (n rows of `dims`) most similar to the vector `v`
 *  by dot product, among the rows where `allowed[j]` is true. Returns
 *  [{ index, score }] best first. */
export function nearestTo(v, flat, dims, allowed, k) {
  const best = []
  const n = allowed.length
  for (let j = 0; j < n; j++) {
    if (!allowed[j]) continue
    let s = 0
    for (let d = 0; d < dims; d++) s += v[d] * flat[j * dims + d]
    if (best.length < k || s > best[best.length - 1].score) {
      let p = best.length
      while (p > 0 && best[p - 1].score < s) p--
      best.splice(p, 0, { index: j, score: s })
      if (best.length > k) best.pop()
    }
  }
  return best
}

/** A position between neighbours: the mean of their [x, y], each weighted by
 *  exp(sharpness * (score - best score)), so the most similar count most. */
export function weightedPosition(nbrs, x, y, sharpness = 20) {
  const top = Math.max(...nbrs.map((b) => b.score))
  let w = 0, px = 0, py = 0
  for (const b of nbrs) {
    const wt = Math.exp(sharpness * (b.score - top))
    w += wt; px += wt * x[b.index]; py += wt * y[b.index]
  }
  return [px / w, py / w]
}

/** Neighbour lists -> the compact file: n*k Uint16 row numbers, then n*k
 *  Uint8 scores (cosine * 255, rounded, 0-255). Rows with fewer than k
 *  neighbours are padded with their own row number and score 0.
 *  Needs n <= 65536. */
export function packNeighbours(lists, k) {
  const n = lists.length
  if (n > 65536) throw new Error('neighbours.bin uses Uint16: at most 65536 theses')
  const idx = new Uint16Array(n * k)
  const sc = new Uint8Array(n * k)
  lists.forEach((l, i) => {
    for (let r = 0; r < k; r++) {
      idx[i * k + r] = l[r] ? l[r].index : i
      sc[i * k + r] = l[r] ? Math.max(0, Math.min(255, Math.round(l[r].score * 255))) : 0
    }
  })
  const out = new Uint8Array(idx.byteLength + sc.byteLength)
  out.set(new Uint8Array(idx.buffer, idx.byteOffset, idx.byteLength), 0) // little-endian on every machine we use
  out.set(sc, idx.byteLength)
  return out
}

/** The inverse of packNeighbours, for tests and for the browser's reading
 *  code: { indices: Uint16Array, scores: Uint8Array }. */
export function unpackNeighbours(bytes, n, k) {
  const buf = bytes.buffer.slice(bytes.byteOffset, bytes.byteOffset + bytes.byteLength)
  return { indices: new Uint16Array(buf, 0, n * k), scores: new Uint8Array(buf, n * k * 2, n * k) }
}
