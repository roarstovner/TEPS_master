// Tests for the numbers behind Trends and About.
import { describe, it, expect } from 'vitest'
import { yearList, trend, pickInstitutions, coverageByYear, coverageTable, signalCounts, fillRates, unknownProgramme, SMALL_N } from './stats.js'
import { signalsOf } from './filters.js'

const th = (id, o = {}) => ({ id, institution: 'ntnu', year: 2023, programme: 'MGLU 5-10', signals: ['exam'], supervisors: [], keywords: [], department: '', has_abstract: true, ...o })
// n copies of a thesis, to get denominators of a size we choose
const many = (n, o) => Array.from({ length: n }, (_, i) => th(`${JSON.stringify(o)}${i}`, o))

const years = yearList([2022, 2024])

describe('trend', () => {
  const universe = [...many(40, { year: 2022 }), ...many(50, { year: 2023 }), ...many(10, { year: 2024, institution: 'hvl', programme: 'Lektor 8-13' })]
  const hits = [...many(4, { year: 2022 }).slice(0, 4), ...universe.filter((x) => x.year === 2023).slice(0, 25), universe.at(-1)]

  it('lists the years', () => expect(years).toEqual([2022, 2023, 2024]))

  it('gives hits, denominator and share per year', () => {
    const t = trend({ hits, universe, years })
    expect(t.total.map((p) => [p.n, p.d])).toEqual([[4, 40], [25, 50], [1, 10]])
    expect(t.total[1].share).toBe(0.5)
    expect(t.series).toEqual([])
  })

  it('flags a denominator below the limit as small', () => {
    const t = trend({ hits, universe, years })
    expect(SMALL_N).toBe(30)
    expect(t.total.map((p) => p.small)).toEqual([false, false, true])
  })

  it('a year without theses has no share (not 0 %)', () => {
    const t = trend({ hits: [], universe: [], years })
    expect(t.total.every((p) => p.share === null && p.small)).toBe(true)
  })

  it('splits by programme, each against its own theses', () => {
    const t = trend({ hits, universe, years, split: 'prog', programmeCodes: ['MGLU 1-7', 'MGLU 5-10', 'Lektor 8-13', 'unknown'] })
    expect(t.series.map((s) => s.key)).toEqual(['MGLU 5-10', 'Lektor 8-13']) // only those in the universe
    expect(t.series[0].points.map((p) => [p.n, p.d])).toEqual([[4, 40], [25, 50], [0, 0]])
    expect(t.series[1].points.map((p) => [p.n, p.d])).toEqual([[0, 0], [0, 0], [1, 10]])
  })

  it('splits by institution in the order given', () => {
    const t = trend({ hits, universe, years, split: 'inst', instCodes: ['hvl', 'ntnu'] })
    expect(t.series.map((s) => s.key)).toEqual(['hvl', 'ntnu'])
    expect(t.series[1].points[1]).toMatchObject({ n: 25, d: 50, share: 0.5 })
  })
})

describe('pickInstitutions', () => {
  const universe = [...many(5, { institution: 'a' }), ...many(3, { institution: 'b' }), ...many(9, { institution: 'c' }), ...many(1, { institution: 'd' })]
  it('takes the largest when no institution is chosen', () => {
    expect(pickInstitutions(universe, [], 2)).toEqual({ codes: ['c', 'a'], limited: true, fromFilter: false })
  })
  it('takes the chosen ones, largest first', () => {
    expect(pickInstitutions(universe, ['d', 'b'], 8)).toEqual({ codes: ['b', 'd'], limited: false, fromFilter: true })
  })
  it('says when there are no more than the maximum', () => {
    expect(pickInstitutions(universe, [], 8).limited).toBe(false)
  })
})

describe('coverage', () => {
  const rows = [
    { institution: 'a', year: 2022, authors: 50, graduates: 100 },
    { institution: 'b', year: 2022, authors: 30, graduates: 50 },
    { institution: 'a', year: 2023, authors: 10, graduates: 20 },
  ]
  it('sums authors and graduates over the institutions in the filter', () => {
    expect(coverageByYear(rows, [2022, 2023], null).map((x) => [x.authors, x.graduates, x.share])).toEqual([[80, 150, 80 / 150], [10, 20, 0.5]])
    expect(coverageByYear(rows, [2022, 2023], ['a']).map((x) => x.share)).toEqual([0.5, 0.5])
    expect(coverageByYear(rows, [2024], null)[0].share).toBeNull()
  })
  it('makes the table with totals per year, per institution and overall', () => {
    const t = coverageTable(rows, [2022, 2023], ['a', 'b', 'c'])
    expect(t.rows[0].cells.map((c) => c.share)).toEqual([0.5, 0.5])
    expect(t.rows[1].cells[1]).toBeNull() // no DBH row
    expect(t.rows[2].total.share).toBeNull() // an institution without rows
    expect(t.totals[0]).toEqual({ authors: 80, graduates: 150, share: 80 / 150 })
    expect(t.grand.authors).toBe(90)
  })
})

describe('about numbers', () => {
  const T = [th('a', { signals: ['course+exam'] }), th('b', { signals: ['brage', 'tags'], programme: 'unknown', year: 2022 }), th('c', { signals: ['exam'], programme: 'unknown', year: 2022, institution: 'hvl', has_abstract: false, supervisors: ['X'] })]
  it('counts the theses each signal found', () => {
    const m = signalCounts(T, ['course', 'exam', 'brage', 'tags', 'files'], signalsOf)
    expect([...m]).toEqual([['course', 1], ['exam', 2], ['brage', 1], ['tags', 1], ['files', 0]])
  })
  it('counts unknown programmes per year', () => {
    const u = unknownProgramme(T)
    expect(u.n).toBe(2)
    expect(u.perYear.get(2022)).toBe(2)
  })
  it('gives fill rates per institution; the English abstract is null until the texts are loaded', () => {
    const f = fillRates(T, null)
    expect(f.ntnu).toMatchObject({ n: 2, abstract: 1, supervisors: 0, abstract_alt: null })
    expect(f.hvl.supervisors).toBe(1)
    const g = fillRates(T, new Map([['a', { abstract: 'x', abstract_alt: 'y' }]]))
    expect(g.ntnu.abstract_alt).toBe(0.5)
  })
})
