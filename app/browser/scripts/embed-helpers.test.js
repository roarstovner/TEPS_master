import { describe, it, expect } from 'vitest'
import { seededRandom, quantScale, quantize, dequantize, topK, ctfidf, kmeans } from './embed-helpers.mjs'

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
