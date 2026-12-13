import { describe, it, expect } from 'vitest'
import { seededRandom, quantScale, quantize, dequantize, topK, ctfidf, kmeans, centreByGroup, nearestTo, weightedPosition, packNeighbours, unpackNeighbours } from './embed-helpers.mjs'

describe('seededRandom', () => {
  it('repeats for the same seed and differs for another', () => {
    const a = seededRandom(7), b = seededRandom(7), c = seededRandom(8)
    const xs = [a(), a(), a()], ys = [b(), b(), b()]
    expect(xs).toEqual(ys)
    expect(c()).not.toBe(xs[0])
    expect(xs.every((x) => x >= 0 && x < 1)).toBe(true)
  })
})

describe('int8 quantisation', () => {
  it('round-trips within half a step', () => {
    const v = Float32Array.from([0.5, -0.25, 0.1, 0, -0.5])
    const s = quantScale([v])
    const back = dequantize(quantize(v, s), s)
    for (let i = 0; i < v.length; i++) expect(Math.abs(back[i] - v[i])).toBeLessThanOrEqual(s / 2 + 1e-9)
    expect(quantize(v, s)[0]).toBe(127)
  })
})

describe('topK', () => {
  it('finds nearest rows, excluding itself', () => {
    const flat = Float32Array.from([1, 0, 0.9, 0.436, 0, 1, -1, 0])
    const r = topK(flat, 2, 4, 0, 2)
    expect(r.map((x) => x.index)).toEqual([1, 2])
    expect(r[0].score).toBeGreaterThan(r[1].score)
  })
})

describe('ctfidf', () => {
  it('picks words typical of one cluster, skips common ones', () => {
    const docs = [['les', 'les', 'bok', 'og'], ['les', 'bok', 'og'], ['les', 'bok', 'og'], ['mat', 'tall', 'og'], ['mat', 'tall', 'og'], ['mat', 'tall', 'og'], ['x', 'y'], ['z', 'w'], ['q', 'r'], ['t', 'u']]
    const labels = [0, 0, 0, 1, 1, 1, 2, 2, 2, 2]
    const r = ctfidf(docs, labels, { top: 2, minDocs: 2, maxDocShare: 0.5 })
    expect(r.get(0)[0]).toBe('les')
    expect(r.get(1)).toContain('mat')
    expect(r.get(0)).not.toContain('og')
  })
})

describe('kmeans', () => {
  it('separates two blobs, repeatably', () => {
    const pts = [[0, 0], [0.1, 0], [0, 0.1], [5, 5], [5.1, 5], [5, 5.1]]
    const l = kmeans(pts, 2, seededRandom(1))
    expect(l[0]).toBe(l[1]); expect(l[3]).toBe(l[4]); expect(l[0]).not.toBe(l[3])
    expect(kmeans(pts, 2, seededRandom(1))).toEqual(l)
  })
})

describe('centreByGroup', () => {
  it('puts group means on top of each other and keeps length 1', () => {
    // two groups offset in the first dimension, same spread otherwise
    const rows = [[1, 0.1], [1, -0.1], [0, 0.1], [0, -0.1]]
    const flat = Float32Array.from(rows.flat())
    const { flat: out, means } = centreByGroup(flat, 2, ['a', 'a', 'b', 'b'], [true, true, true, true])
    expect(means.a[0]).toBeCloseTo(1)
    expect(means.b[0]).toBeCloseTo(0)
    // after centring, both groups have the same mean direction
    const mean = (r) => [(out[r[0] * 2] + out[r[1] * 2]) / 2, (out[r[0] * 2 + 1] + out[r[1] * 2 + 1]) / 2]
    expect(mean([0, 1])[0]).toBeCloseTo(mean([2, 3])[0], 5)
    for (let i = 0; i < 4; i++) expect(Math.hypot(out[i * 2], out[i * 2 + 1])).toBeCloseTo(1)
  })
  it('takes the means from fitted rows only, but moves all rows', () => {
    const flat = Float32Array.from([1, 0, 0, 1, 1, 1])
    const { means } = centreByGroup(flat, 2, ['a', 'a', 'a'], [true, true, false])
    expect(Array.from(means.a)).toEqual([0.5, 0.5])
  })
})

describe('placing title-only theses', () => {
  it('finds the nearest allowed rows and ignores the others', () => {
    const flat = Float32Array.from([1, 0, 0.9, 0.1, 0, 1, 1, 0])
    const got = nearestTo([1, 0], flat, 2, [true, true, true, false], 2)
    expect(got.map((g) => g.index)).toEqual([0, 1])
  })
  it('weights the closest neighbour most', () => {
    const [px] = weightedPosition([{ index: 0, score: 0.9 }, { index: 1, score: 0.5 }], [0, 1], [0, 0])
    expect(px).toBeLessThan(0.01)
    const [mid] = weightedPosition([{ index: 0, score: 0.8 }, { index: 1, score: 0.8 }], [0, 1], [0, 0])
    expect(mid).toBeCloseTo(0.5)
  })
})

describe('neighbours.bin', () => {
  it('packs and unpacks indices and scores, padding short lists', () => {
    const lists = [[{ index: 1, score: 0.8 }, { index: 2, score: 0.5 }], [{ index: 0, score: 1 }]]
    const bytes = packNeighbours(lists, 3)
    expect(bytes.length).toBe(2 * 3 * 3)
    const { indices, scores } = unpackNeighbours(bytes, 2, 3)
    expect(Array.from(indices)).toEqual([1, 2, 0, 0, 1, 1])
    expect(Array.from(scores)).toEqual([204, 128, 0, 255, 0, 0])
  })
})
