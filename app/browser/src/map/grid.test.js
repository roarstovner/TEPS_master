// Tests for picking the dot under the mouse.
import { describe, it, expect } from 'vitest'
import { buildGrid, nearestPoint } from './grid.js'

const xs = Float32Array.from([0.1, 0.5, 0.52, 0.9, 1.2])
const ys = Float32Array.from([0.1, 0.5, 0.5, 0.9, -0.2])
const all = () => true

describe('nearestPoint', () => {
  const g = buildGrid(xs, ys, 8)
  it('finds the nearest dot within the radius', () => {
    expect(nearestPoint(g, xs, ys, 0.505, 0.5, 0.05, all)).toBe(1)
    expect(nearestPoint(g, xs, ys, 0.53, 0.5, 0.05, all)).toBe(2)
  })
  it('finds nothing outside the radius', () => {
    expect(nearestPoint(g, xs, ys, 0.3, 0.3, 0.05, all)).toBe(-1)
  })
  it('only considers dots that are accepted (e.g. in the selection)', () => {
    expect(nearestPoint(g, xs, ys, 0.505, 0.5, 0.05, (i) => i !== 1)).toBe(2)
  })
  it('handles points outside 0-1 (they sit in the edge cells)', () => {
    expect(nearestPoint(g, xs, ys, 1.2, -0.2, 0.05, all)).toBe(4)
  })
  it('gives the same answer as a brute-force search', () => {
    const n = 500
    const px = Float32Array.from({ length: n }, (_, i) => ((i * 7919) % 1000) / 1000)
    const py = Float32Array.from({ length: n }, (_, i) => ((i * 104729) % 1000) / 1000)
    const gr = buildGrid(px, py, 16)
    for (const [mx, my] of [[0.3, 0.3], [0.77, 0.12], [0.5, 0.95]]) {
      let best = -1, bd = 0.04 ** 2
      for (let i = 0; i < n; i++) { const d = (px[i] - mx) ** 2 + (py[i] - my) ** 2; if (d <= bd) { bd = d; best = i } }
      expect(nearestPoint(gr, px, py, mx, my, 0.04, all)).toBe(best)
    }
  })
})
