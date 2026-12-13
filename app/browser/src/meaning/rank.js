// The arithmetic of meaning search (chainlink #53). Pure functions, no
// browser calls, tested in rank.test.js.
//
// The theses are stored as 384 whole numbers each (int8) in vectors.bin, one
// row per thesis in the order of data.theses; the real value is the number
// times `scale`. A search text is turned into 384 decimals by the model (see
// worker.js). Both are length 1, so their dot product is the cosine: 1 means
// the same direction (very similar meaning), 0 means unrelated. Nothing here
// says anything about relevance for a research question: it is only how
// close two texts are to each other.

export const MAX_QUERY = 2000 // longest text accepted (the model reads about 512 tokens anyway)
export const SIZES = [50, 100, 200] // how many top hits can be chosen
export const DEFAULT_SIZE = 100

/** The text as it is used: cut at MAX_QUERY. */
export const trimQuery = (text) => String(text ?? '').slice(0, MAX_QUERY)

/** The cosine of the query with every thesis: a Float32Array with one number
 *  per row. `query` is a Float32Array of `dims` numbers, `vecs` an Int8Array
 *  of n*dims numbers. The scale is applied once per row, not per number. */
export function scoreAll(query, vecs, scale, dims) {
  const n = Math.floor(vecs.length / dims)
  const out = new Float32Array(n)
  for (let i = 0, o = 0; i < n; i++, o += dims) {
    let s = 0
    for (let d = 0; d < dims; d++) s += query[d] * vecs[o + d]
    out[i] = s * scale
  }
  return out
}

/** The theses that are the `n` most similar, best first. `theses` are thesis
 *  objects with a `row` (the filtered ones: the filters are applied before
 *  this, so the top N are the top N under the filters); `scores` is what
 *  scoreAll gave. Ties keep the order given. */
export function topN(theses, scores, n) {
  return [...theses].sort((a, b) => scores[b.row] - scores[a.row]).slice(0, n)
}

/** The k rows with the highest score among those where `allowed[row]` is
 *  true (or among all if `allowed` is null): [{ index, score }], best first. */
export function nearest(scores, k, allowed = null) {
  const best = []
  for (let j = 0; j < scores.length; j++) {
    if (allowed && !allowed[j]) continue
    const s = scores[j]
    if (best.length < k || s > best[best.length - 1].score) {
      let p = best.length
      while (p > 0 && best[p - 1].score < s) p--
      best.splice(p, 0, { index: j, score: s })
      if (best.length > k) best.pop()
    }
  }
  return best
}

/** Where on the map "Din tekst" goes: the mean position of its nearest
 *  theses, each weighted by exp(sharpness * (score - best score)) so that
 *  the most similar count most (the same rule that places title-only
 *  theses on the map in scripts/embed.mjs). `x`, `y` are the map's
 *  coordinates per row. Returns [x, y], or null without neighbours. */
export function markerPosition(nbrs, x, y, sharpness = 20) {
  if (!nbrs.length) return null
  const top = Math.max(...nbrs.map((b) => b.score))
  let w = 0, px = 0, py = 0
  for (const b of nbrs) {
    const wt = Math.exp(sharpness * (b.score - top))
    w += wt
    px += wt * x[b.index]
    py += wt * y[b.index]
  }
  return [px / w, py / w]
}

/** For the bars on the cards: where a score lies between the lowest and the
 *  highest of the shown hits, 0 to 1. (The model's cosines are crowded
 *  between about 0.7 and 0.9, so the bar compares the hits with each other.) */
export function barWidth(score, low, high) {
  return high > low ? Math.max(0, Math.min(1, (score - low) / (high - low))) : 1
}
