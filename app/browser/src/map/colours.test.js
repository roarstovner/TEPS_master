// Tests for the map colour scales.
import { describe, it, expect } from 'vitest'
import { categorical, sequential, binColours, fadedGrey, contrast, hslToRgb } from './colours.js'

const lightness = (c) => Number(/(\d+)%\)$/.exec(c)[1])
const luma = (c) => { const [r, g, b] = c.match(/\d+/g).map(Number); return 0.2126 * r + 0.7152 * g + 0.0722 * b }

describe('categorical', () => {
  it('gives n different colours, also for 38 clusters', () => {
    const c = categorical(38)
    expect(c).toHaveLength(38)
    expect(new Set(c).size).toBe(38)
  })
  it('varies the lightness as well as the hue', () => {
    expect(new Set(categorical(9).map(lightness)).size).toBeGreaterThanOrEqual(3)
  })
  it('is lighter in the dark theme', () => {
    expect(lightness(categorical(1, true)[0])).toBeGreaterThan(lightness(categorical(1, false)[0]))
  })
})

const hslParts = (c) => /hsl\((\d+) (\d+)% (\d+)%\)/.exec(c).slice(1).map(Number)
const rgbParts = (c) => c.match(/\d+/g).map(Number)
const BG = { light: [251, 252, 251], dark: [36, 51, 47] } // --bg in app.css

describe('contrast with the background (WCAG 1.4.11: graphics 3:1)', () => {
  for (const theme of ['light', 'dark']) {
    it(`every cluster colour (40) and every year colour in the ${theme} theme`, () => {
      const dark = theme === 'dark'
      for (const c of categorical(40, dark)) expect(contrast(hslToRgb(...hslParts(c)), BG[theme])).toBeGreaterThanOrEqual(3)
      for (const c of sequential(12, dark)) expect(contrast(rgbParts(c), BG[theme])).toBeGreaterThanOrEqual(3)
    })
  }
})

describe('sequential', () => {
  it('goes from the first ramp colour to the last, and 1 colour is the first', () => {
    const c = sequential(5)
    expect(c).toHaveLength(5)
    expect(new Set(c).size).toBe(5)
    expect(c[0]).toBe('rgb(154 122 0)')
    expect(c[4]).toBe('rgb(58 42 128)')
    expect(sequential(1)).toEqual([c[0]])
  })
  it('gets darker from early to late in the light theme', () => {
    const c = sequential(5)
    expect(luma(c[4])).toBeLessThan(luma(c[2]))
  })
})

describe('binColours and grey', () => {
  it('years are sequential, the others categorical', () => {
    expect(binColours('year', 3)).toEqual(sequential(3))
    expect(binColours('inst', 3)).toEqual(categorical(3))
    expect(binColours('cluster', 3, true)).toEqual(categorical(3, true))
  })
  it('has a faded grey for each theme', () => expect(fadedGrey(true)).not.toBe(fadedGrey(false)))
})
