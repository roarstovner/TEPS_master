// Tests for the filters: each filter, the facet counts (which leave out
// their own filter) and the combination with search hits.
import { describe, it, expect } from 'vitest'
import { filterTheses, facetCounts, parseYears, yearsValue, activeKeys, suggestSupervisors, allSupervisors, toggleValue, signalsOf } from './filters.js'
import { encodeState, decodeState, emptyState } from './url.js'

const th = (id, o = {}) => ({ id, institution: 'ntnu', year: 2023, programme: 'MGLU 5-10', language: 'nob', n_authors: 1, has_abstract: true, signals: ['exam'], supervisors: [], ...o })
const T = [
  th('a'),
  th('b', { institution: 'hvl', year: 2024, language: 'nno', n_authors: 2, signals: ['course+exam'], supervisors: ['Ola Nordmann'] }),
  th('c', { institution: 'hvl', year: 2022, programme: 'unknown', language: 'eng', has_abstract: false, signals: ['brage', 'tags'], supervisors: ['Ola Nordmann', 'Kari Hansen'] }),
  th('d', { institution: 'uio', year: 2025, language: 'other', n_authors: 3, signals: ['files+brage'], supervisors: ['Åse Berg'] }),
]
const ids = (l) => l.map((x) => x.id)

describe('filterTheses', () => {
  it('does nothing without filters', () => expect(filterTheses(T, {})).toBe(T))
  it('year range, also open ended and damaged', () => {
    expect(ids(filterTheses(T, { y: ['2023-2024'] }))).toEqual(['a', 'b'])
    expect(ids(filterTheses(T, { y: ['2024-'] }))).toEqual(['b', 'd'])
    expect(ids(filterTheses(T, { y: ['-2022'] }))).toEqual(['c'])
    expect(ids(filterTheses(T, { y: ['nonsense'] }))).toEqual(['a', 'b', 'c', 'd'])
  })
  it('institution, programme (incl. unknown) and language are OR within one filter', () => {
    expect(ids(filterTheses(T, { inst: ['hvl', 'uio'] }))).toEqual(['b', 'c', 'd'])
    expect(ids(filterTheses(T, { prog: ['unknown'] }))).toEqual(['c'])
    expect(ids(filterTheses(T, { lang: ['nno', 'eng'] }))).toEqual(['b', 'c'])
  })
  it('two authors, abstract', () => {
    expect(ids(filterTheses(T, { authors2: ['1'] }))).toEqual(['b', 'd'])
    expect(ids(filterTheses(T, { abstract: ['1'] }))).toEqual(['a', 'b', 'd'])
  })
  it('signal: any selected signal present, also inside "a+b"', () => {
    expect(signalsOf(T[1])).toEqual(['course', 'exam'])
    expect(ids(filterTheses(T, { signal: ['course'] }))).toEqual(['b'])
    expect(ids(filterTheses(T, { signal: ['brage', 'exam'] }))).toEqual(['a', 'b', 'c', 'd'])
  })
  it('supervisor', () => expect(ids(filterTheses(T, { sup: ['Kari Hansen', 'Åse Berg'] }))).toEqual(['c', 'd']))
  it('different filters are AND', () => expect(ids(filterTheses(T, { inst: ['hvl'], lang: ['eng'] }))).toEqual(['c']))
  it('ignores empty lists', () => expect(activeKeys({ inst: [], y: [] })).toEqual([]))
})

describe('facetCounts', () => {
  it('counts everything when there are no filters', () => {
    const f = facetCounts(T, {})
    expect(Object.fromEntries(f.inst)).toEqual({ ntnu: 1, hvl: 2, uio: 1 })
    expect(Object.fromEntries(f.signal)).toEqual({ exam: 2, course: 1, brage: 2, tags: 1, files: 1 })
    expect(Object.fromEntries(f.sup)).toEqual({ 'Ola Nordmann': 2, 'Kari Hansen': 1, 'Åse Berg': 1 })
    expect(f.authors2).toBe(2)
    expect(f.abstract).toBe(3)
    expect(Object.fromEntries(f.y)).toEqual({ 2023: 1, 2024: 1, 2022: 1, 2025: 1 })
  })
  it('leaves out the own filter but keeps the others', () => {
    const f = facetCounts(T, { inst: ['hvl'], lang: ['eng'] })
    // institution counts: only the language filter applies (eng = c, in hvl)
    expect(Object.fromEntries(f.inst)).toEqual({ hvl: 1 })
    // language counts: only the institution filter applies (b, c in hvl)
    expect(Object.fromEntries(f.lang)).toEqual({ nno: 1, eng: 1 })
    // other dimensions: both filters apply (only c)
    expect(Object.fromEntries(f.prog)).toEqual({ unknown: 1 })
  })
  it('boolean filters count only theses that have the property', () => {
    const f = facetCounts(T, { inst: ['hvl'] })
    expect(f.authors2).toBe(1)
    expect(f.abstract).toBe(1)
  })
  it('works on the search hits only (a subset)', () => {
    const hits = [T[1], T[2]]
    const f = facetCounts(hits, { inst: ['ntnu'] }) // own filter ignored: hvl counts although ntnu is chosen
    expect(Object.fromEntries(f.inst)).toEqual({ hvl: 2 })
    expect(f.prog.size).toBe(0) // nobody in the hits is in ntnu
  })
})

describe('supervisor type-ahead', () => {
  const all = allSupervisors(T)
  it('finds names ignoring case and accents, with counts among the hits', () => {
    const counts = facetCounts([T[3]], {}).sup
    expect(suggestSupervisors(all, counts, 'ase')).toEqual([{ name: 'Åse Berg', n: 1, total: 1 }])
    expect(suggestSupervisors(all, counts, 'nord')).toEqual([{ name: 'Ola Nordmann', n: 0, total: 2 }])
    expect(suggestSupervisors(all, counts, '  ')).toEqual([])
  })
})

describe('helpers and the URL', () => {
  it('year value', () => {
    expect(yearsValue(2022, 2025)).toEqual(['2022-2025'])
    expect(yearsValue(null, 2024)).toEqual(['-2024'])
    expect(yearsValue(null, null)).toEqual([])
    expect(parseYears(['2023-'])).toEqual([2023, null])
  })
  it('toggleValue adds, removes and drops an empty key', () => {
    const a = toggleValue({}, 'inst', 'hvl')
    expect(a).toEqual({ inst: ['hvl'] })
    expect(toggleValue(a, 'inst', 'hvl')).toEqual({})
  })
  it('every filter key round-trips through the URL', () => {
    const s = emptyState()
    s.lens = 'list'
    s.selection.filters = { y: ['2022-2025'], inst: ['ntnu', 'hvl'], prog: ['MGLU 5-10', 'unknown'], lang: ['nob'], authors2: ['1'], abstract: ['1'], signal: ['exam', 'brage'], sup: ['Åse Berg', 'Hansen, Kari'] }
    const back = decodeState(encodeState(s))
    expect(back).toEqual(s)
    expect(encodeState(s)).toContain('prog=MGLU+5-10')
  })
})
