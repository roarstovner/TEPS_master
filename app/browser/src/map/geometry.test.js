// Tests for the lasso geometry: point in polygon, simplifying, URL text.
import { describe, it, expect } from 'vitest'
import { pointInPolygon, simplifyPolygon, encodeLasso, decodeLasso } from './geometry.js'

const square = [0.2, 0.2, 0.8, 0.2, 0.8, 0.8, 0.2, 0.8]
// an L shape, to check a concave polygon
const ell = [0, 0, 1, 0, 1, 0.3, 0.3, 0.3, 0.3, 1, 0, 1]

describe('pointInPolygon', () => {
  it('inside and outside a square', () => {
    expect(pointInPolygon(0.5, 0.5, square)).toBe(true)
    expect(pointInPolygon(0.1, 0.5, square)).toBe(false)
    expect(pointInPolygon(0.5, 0.9, square)).toBe(false)
  })
  it('concave polygon: the notch is outside', () => {
    expect(pointInPolygon(0.15, 0.15, ell)).toBe(true)
    expect(pointInPolygon(0.8, 0.15, ell)).toBe(true)
    expect(pointInPolygon(0.7, 0.7, ell)).toBe(false)
  })
  it('NaN (a thesis without map position) is never inside', () => {
    expect(pointInPolygon(NaN, NaN, square)).toBe(false)
  })
})

describe('simplifyPolygon', () => {
  it('keeps a circle drawn with 500 points to at most 40 and its shape', () => {
    const poly = []
    for (let i = 0; i < 500; i++) poly.push(0.5 + 0.3 * Math.cos((i / 500) * 2 * Math.PI), 0.5 + 0.3 * Math.sin((i / 500) * 2 * Math.PI))
    const s = simplifyPolygon(poly, 40)
    expect(s.length / 2).toBeLessThanOrEqual(40)
    expect(s.length / 2).toBeGreaterThanOrEqual(8)
    expect(pointInPolygon(0.5, 0.5, s)).toBe(true)
    expect(pointInPolygon(0.5, 0.9, s)).toBe(false)
  })
  it('leaves a small polygon alone', () => {
    expect(simplifyPolygon(square, 40)).toEqual(square)
  })
})

describe('lasso text for the URL', () => {
  it('round-trips within the resolution, 4 characters per point', () => {
    const code = encodeLasso(square)
    expect(code).toHaveLength(16)
    const back = decodeLasso(code)
    expect(back).toHaveLength(8)
    back.forEach((v, i) => expect(Math.abs(v - square[i])).toBeLessThan(0.0006))
  })
  it('uses only characters that need no escaping in a URL', () => {
    const code = encodeLasso([-0.4, 1.4, 0.5, 0.5, 1, 0, 0.123, 0.987])
    expect(code).toMatch(/^[A-Za-z0-9_-]+$/)
  })
  it('clamps points outside the range', () => {
    const back = decodeLasso(encodeLasso([-9, -9, 9, -9, 9, 9]))
    expect(back[0]).toBeCloseTo(-0.5, 3)
    expect(back[2]).toBeCloseTo(1.5, 3)
  })
  it('gives nothing for fewer than 3 points and null for damaged text', () => {
    expect(encodeLasso([0.1, 0.1, 0.2, 0.2])).toBe('')
    expect(decodeLasso('')).toBeNull()
    expect(decodeLasso('AAAA')).toBeNull()
    expect(decodeLasso('AAAABBBBCCC')).toBeNull()
    expect(decodeLasso('AAAABBBB!!!!')).toBeNull()
    expect(decodeLasso(null)).toBeNull()
  })
})
