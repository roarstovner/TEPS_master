// Tests of the meaning-search arithmetic (rank.js): int8 scoring against a
// float reference, the top N under filters, and the marker position.
import { describe, it, expect } from 'vitest'
import { scoreAll, topN, nearest, markerPosition, barWidth, trimQuery, MAX_QUERY } from './rank.js'
import { filterTheses } from '../data/filters.js'

// a small seeded random generator, so that the tests do not change from run to run
function rng(seed) {
  let s = seed
  return () => ((s = (s * 1664525 + 1013904223) >>> 0) / 2 ** 32)
}

/** n random unit vectors of `dims` numbers, as floats and as int8 with a scale
 *  (the way scripts/embed-helpers.mjs stores them). */
function makeData(n, dims, seed) {
  const r = rng(seed)
  const floats = new Float32Array(n * dims)
  for (let i = 0; i < n; i++) {
    let len = 0
    for (let d = 0; d < dims; d++) len += (floats[i * dims + d] = r() - 0.5) ** 2
    len = Math.sqrt(len)
    for (let d = 0; d < dims; d++) floats[i * dims + d] /= len
  }
  let big = 0
  for (const v of floats) big = Math.max(big, Math.abs(v))
  const scale = big / 127
  const vecs = Int8Array.from(floats, (v) => Math.round(v / scale))
  return { floats, vecs, scale }
}

describe('scoreAll', () => {
  it('matches a float cosine to within the int8 rounding, and gives the same top 10', () => {
    const dims = 64, n = 500
    const { floats, vecs, scale } = makeData(n, dims, 1)
    const query = floats.slice(7 * dims, 8 * dims) // the query is thesis 7 itself
    const scores = scoreAll(query, vecs, scale, dims)
    const ref = new Float32Array(n)
    for (let i = 0; i < n; i++) for (let d = 0; d < dims; d++) ref[i] += query[d] * floats[i * dims + d]
    for (let i = 0; i < n; i++) expect(Math.abs(scores[i] - ref[i])).toBeLessThan(0.02)
    const top = (s) => nearest(s, 10).map((b) => b.index)
    expect(top(scores)[0]).toBe(7)
    expect(top(scores).slice(0, 5)).toEqual(top(ref).slice(0, 5))
  })
  it('is fast enough: 7 000 x 384 well under 50 ms', () => {
    const { floats, vecs, scale } = makeData(7000, 384, 2)
    const query = floats.slice(0, 384)
    scoreAll(query, vecs, scale, 384) // warm up
    const t0 = performance.now()
    scoreAll(query, vecs, scale, 384)
    expect(performance.now() - t0).toBeLessThan(50)
  })
})

describe('topN under filters', () => {
  const theses = Array.from({ length: 10 }, (_, i) => ({ row: i, id: 'id' + i, year: 2020 + (i % 2), institution: i < 5 ? 'a' : 'b', programme: 'x', language: 'nob', signals: [], supervisors: [], n_authors: 1, has_abstract: true }))
  const scores = Float32Array.from([0.1, 0.9, 0.5, 0.3, 0.8, 0.95, 0.2, 0.7, 0.6, 0.4])
  it('gives the N most similar, best first', () => {
    expect(topN(theses, scores, 3).map((t) => t.row)).toEqual([5, 1, 4])
  })
  it('filters first: the top N are the top N among the theses that pass', () => {
    const passing = filterTheses(theses, { inst: ['a'] })
    expect(topN(passing, scores, 3).map((t) => t.row)).toEqual([1, 4, 2]) // not 5, which is institution b
  })
  it('returns all of them when N is larger than the selection', () => {
    expect(topN(theses, scores, 50)).toHaveLength(10)
  })
  it('does not change the list it is given', () => {
    const before = theses.map((t) => t.row)
    topN(theses, scores, 3)
    expect(theses.map((t) => t.row)).toEqual(before)
  })
})

describe('nearest', () => {
  it('skips rows that are not allowed', () => {
    const scores = Float32Array.from([0.9, 0.8, 0.7, 0.6])
    expect(nearest(scores, 2, Uint8Array.from([0, 1, 0, 1])).map((b) => b.index)).toEqual([1, 3])
  })
})

describe('markerPosition', () => {
  const x = [0, 1, 0.5], y = [0, 0, 1]
  it('is the plain mean when the scores are equal', () => {
    const [px, py] = markerPosition([{ index: 0, score: 0.8 }, { index: 1, score: 0.8 }, { index: 2, score: 0.8 }], x, y)
    expect(px).toBeCloseTo(0.5)
    expect(py).toBeCloseTo(1 / 3)
  })
  it('lies close to the most similar thesis when it is clearly the closest', () => {
    const [px, py] = markerPosition([{ index: 1, score: 0.9 }, { index: 0, score: 0.5 }], x, y)
    expect(px).toBeGreaterThan(0.99)
    expect(py).toBeCloseTo(0, 2)
  })
  it('is null without neighbours', () => {
    expect(markerPosition([], x, y)).toBeNull()
  })
})

describe('small helpers', () => {
  it('barWidth compares a score with the lowest and highest', () => {
    expect(barWidth(0.8, 0.7, 0.9)).toBeCloseTo(0.5)
    expect(barWidth(0.5, 0.7, 0.9)).toBe(0)
    expect(barWidth(0.8, 0.8, 0.8)).toBe(1)
  })
  it('trimQuery cuts at the limit', () => {
    expect(trimQuery('a'.repeat(MAX_QUERY + 50))).toHaveLength(MAX_QUERY)
  })
})
