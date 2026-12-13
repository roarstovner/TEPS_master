// Tests for the typical words of two groups: the math against hand-computed
// numbers, and the whole path on a small index.
import { describe, it, expect } from 'vitest'
import { g2, ratio, pickTypical, compareGroups, G2_LIMIT } from './compare.js'
import { buildIndex } from './index.js'

describe('G2 and the ratio', () => {
  // A word in 30 of 100 theses of A and 10 of 100 of B. By hand:
  // expected counts: 20, 20 (with the word), 80, 80 (without it);
  // observed 30, 10, 70, 90
  // G2 = 2 * (30 ln 1.5 + 10 ln 0.5 + 70 ln 0.875 + 90 ln 1.125)
  //    = 2 * (12.1640 - 6.9315 - 9.3472 + 10.6005) = 12.97
  it('matches a hand-computed table', () => {
    const by = 2 * (30 * Math.log(1.5) + 10 * Math.log(0.5) + 70 * Math.log(0.875) + 90 * Math.log(1.125))
    expect(g2(30, 10, 100, 100)).toBeCloseTo(by, 10)
    expect(g2(30, 10, 100, 100)).toBeCloseTo(12.97, 2)
  })
  it('is 0 when the shares are equal, and the same either way round', () => {
    expect(g2(20, 20, 100, 100)).toBeCloseTo(0, 10)
    expect(g2(10, 30, 100, 100)).toBeCloseTo(g2(30, 10, 100, 100), 10)
  })
  it('copes with a word that is missing in one group (0 ln 0 = 0)', () => {
    // 10 of 100 against 0 of 100: E = 5, 5, 95, 95; G2 = 2 (10 ln 2 + 90 ln(90/95) + 100 ln(100/95))
    const by = 2 * (10 * Math.log(2) + 90 * Math.log(90 / 95) + 100 * Math.log(100 / 95))
    expect(g2(10, 0, 100, 100)).toBeCloseTo(by, 10)
  })
  it('smooths the ratio with 0.5', () => {
    // (30.5 / 101) / (10.5 / 101) = 61 / 21
    expect(ratio(30, 10, 100, 100)).toBeCloseTo(61 / 21, 10)
    expect(Number.isFinite(ratio(10, 0, 100, 100))).toBe(true)
  })
})

describe('pickTypical', () => {
  const cands = [
    { word: 'a', dfA: 30, dfB: 10 }, // typical of A, G2 12.97
    { word: 'b', dfA: 10, dfB: 30 }, // typical of B
    { word: 'c', dfA: 4, dfB: 0 }, // significant but df < 5 in A
    { word: 'd', dfA: 22, dfB: 18 }, // not significant
    { word: 'e', dfA: 40, dfB: 5 }, // stronger than a
  ]
  it('keeps G2 >= 10.83 and df >= 5, sorted by strength, per side', () => {
    expect(G2_LIMIT).toBe(10.83)
    const r = pickTypical(cands, 100, 100)
    expect(r.a.map((w) => w.word)).toEqual(['e', 'a'])
    expect(r.b.map((w) => w.word)).toEqual(['b'])
    expect(r.a[1].ratio).toBeCloseTo(61 / 21, 10)
    expect(r.b[0].ratio).toBeCloseTo(61 / 21, 10) // "times more common in B"
  })
  it('keeps at most `top` words', () => {
    const many = Array.from({ length: 40 }, (_, i) => ({ word: `w${i}`, dfA: 50 + i, dfB: 0 }))
    expect(pickTypical(many, 100, 100).a).toHaveLength(25)
  })
  it('gives nothing for an empty group', () => {
    expect(pickTypical(cands, 0, 100)).toEqual({ a: [], b: [] })
  })
})

describe('compareGroups on an index', () => {
  // 40 theses: the first 20 (A) mention "matematikk" in the title and
  // "lesing" in half; the last 20 (B) "barnehage" and "lesing" in half
  const docs = Array.from({ length: 40 }, (_, i) => ({
    year: 2023,
    title: i < 20 ? 'Matematikken i skolen' : 'Barnehagen og leken',
    abstract: i % 2 ? 'Lesing og lesingen er viktig i dette arbeidet.' : 'Noe annet om andre ting.',
  }))
  const index = buildIndex(docs)
  const A = Array.from({ length: 20 }, (_, i) => i)
  const B = Array.from({ length: 20 }, (_, i) => 20 + i)
  it('finds the words of each group, grouping the forms of a stem', () => {
    const r = compareGroups(index, A, B)
    expect(r.nA).toBe(20)
    const a = r.a.find((w) => w.word.startsWith('matematikk'))
    expect(a).toMatchObject({ dfA: 20, dfB: 0 })
    expect(r.b.find((w) => w.word.startsWith('barnehage'))).toMatchObject({ dfA: 0, dfB: 20 })
  })
  it('leaves out stop words and words equally common in both groups', () => {
    const all = compareGroups(index, A, B)
    const words = [...all.a, ...all.b].map((w) => w.word)
    expect(words).not.toContain('og')
    expect(words).not.toContain('lesing') // 10 of 20 in both
    expect(words).not.toContain('lesingen')
  })
  it('counts a thesis once per word although several forms occur in it', () => {
    const r = compareGroups(index, [1, 3, 5, 7, 9, 11, 13, 15, 17, 19], [20, 22, 24, 26, 28, 30, 32, 34, 36, 38]) // A all with lesing, lesingen; B none
    const l = [...r.a, ...r.b].find((w) => w.word.startsWith('lesing'))
    expect(l.dfA).toBe(10)
  })
  it('is empty when a group is empty', () => {
    expect(compareGroups(index, [], B)).toMatchObject({ a: [], b: [] })
  })
})
