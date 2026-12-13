import { describe, it, expect } from 'vitest'
import { readFileSync } from 'node:fs'
import * as yaml from 'yaml'
import { buildIndex } from '../search/index.js'
import { parseQuery } from '../search/query.js'
import { runQuery } from '../search/rank.js'
import { parseCsv } from '../download/csv.js'
import { BUNDLED, termQuery, parseTermList, groupTerms, institutionColumns, termMatrix, shadeTop, matrixCsv, loadStored, saveStored } from './termlists.js'

const file = (name) => readFileSync(new URL(`../../public/termlists/${name}`, import.meta.url), 'utf8')

describe('term queries', () => {
  it('takes the query, else the variants, else nothing', () => {
    expect(termQuery({ query: ' a OR b ', variants: ['x'] })).toBe('a OR b')
    expect(termQuery({ variants: ['dybdelæring', 'deep learning'], nynorsk: 'djupnelæring', english: 'in-depth learning' })).toBe(
      'dybdelæring OR "deep learning" OR djupnelæring OR "in-depth learning"',
    )
    expect(termQuery({ regex: 'x|y' })).toBe('')
  })
})

describe('reading a list', () => {
  it('reads the bundled LK20 list: 16 terms with a query, in 7 categories', () => {
    const l = parseTermList(file('LK20_terms.yml'), 'x', yaml)
    expect(l.terms).toHaveLength(16)
    expect(l.terms.every((t) => t.query)).toBe(true)
    expect(l.terms[0]).toMatchObject({ id: 'livsmestring', category: 'tverrfaglig_tema', regex: 'folkehelse|livs(meistring|mestring)' })
    expect(Object.keys(l.categories)).toHaveLength(7)
    const g = groupTerms(l)
    expect(g[0]).toMatchObject({ key: 'tverrfaglig_tema', label: 'Tverrfaglig tema' })
    expect(g[0].terms.map((t) => t.id)).toEqual(['livsmestring', 'medborgerskap', 'baerekraftig_utvikling'])
    expect(g.reduce((n, x) => n + x.terms.length, 0)).toBe(16)
  })

  it('reads the example list and every bundled file', () => {
    for (const b of BUNDLED) expect(parseTermList(file(b.file), b.id, yaml).terms.length).toBeGreaterThan(2)
    const l = parseTermList(file('tverrfaglige_temaer.yml'), 'x', yaml)
    expect(l.name).toBe('Eksempel: tverrfaglige temaer')
    expect(groupTerms(l)).toHaveLength(1)
    expect(groupTerms(l)[0].label).toBe('')
  })

  it('reads the other shapes of the sibling format and refuses nonsense', () => {
    expect(parseTermList('terms:\n  - ikt\n  - deep learning\n', 'n', yaml).terms.map((t) => t.query)).toEqual(['ikt', 'deep learning'])
    expect(parseTermList('terms:\n  dybde: [dybdelæring, deep learning]\n  ikt: ikt\n', 'n', yaml).terms.map((t) => t.query)).toEqual(['dybdelæring OR "deep learning"', 'ikt'])
    expect(parseTermList('terms:\n  - id: a\n    regex: x\n', 'n', yaml).terms[0].query).toBe('')
    expect(() => parseTermList('- a\n- b', 'n', yaml)).toThrow()
    expect(() => parseTermList('terms: []', 'n', yaml)).toThrow()
    expect(() => parseTermList('a: [unclosed', 'n', yaml)).toThrow()
  })
})

// six theses: titles only
const TH = [
  { year: 2022, institution: 'a', title: 'Livsmestring i skolen', keywords: [] },
  { year: 2022, institution: 'b', title: 'Folkehelse og læring', keywords: [] },
  { year: 2023, institution: 'a', title: 'Dybdelæring i matematikk', keywords: [] },
  { year: 2023, institution: 'a', title: 'Elevenes medborgerskap', keywords: [] },
  { year: 2023, institution: 'b', title: 'Matematikk', keywords: [] },
  { year: 2024, institution: 'b', title: 'Livsmestring og dybdelæring', keywords: [] },
].map((t, row) => ({ ...t, row }))
const index = buildIndex(TH.map((t) => ({ year: t.year, title: t.title, title_alt: '', keywords: t.keywords })))
const run = (q) => runQuery(index, parseQuery(q), {}).hits
const sorted = (h) => [...h].sort((x, y) => x - y)

describe('evaluating terms', () => {
  it('finds word forms and alternatives', () => {
    expect(sorted(run('livsmestring OR folkehelse'))).toEqual([0, 1, 5])
    expect(sorted(run('dybdelæring'))).toEqual([2, 5])
    expect(sorted(run('medborgerskap OR medborgarskap'))).toEqual([3])
  })
})

describe('the matrix', () => {
  const hits = [run('livsmestring OR folkehelse'), run('dybdelæring'), null]
  const years = [2022, 2023, 2024].map((y) => ({ key: y, label: String(y) }))

  it('counts shares by year with the denominators', () => {
    const m = termMatrix({ universe: TH, hits, columns: years, by: 'year' })
    expect(m.denominators).toEqual([2, 3, 1])
    expect(m.total).toBe(6)
    expect(m.rows[0].cells.map((c) => c.n)).toEqual([2, 0, 1])
    expect(m.rows[0].cells[0]).toMatchObject({ n: 2, d: 2, share: 1 })
    expect(m.rows[1].cells.map((c) => c.share)).toEqual([0, 1 / 3, 1])
    expect(m.rows[0].all).toMatchObject({ n: 3, d: 6, share: 0.5 })
    expect(m.rows[2]).toBeNull() // a term that was not run
  })

  it('flags a denominator under 30 as small, and has no share for an empty column', () => {
    const big = Array.from({ length: 40 }, (_, i) => ({ year: 2022, institution: 'a', row: i }))
    const m = termMatrix({ universe: [...big, ...TH.map((t, i) => ({ ...t, row: 40 + i }))], hits: [new Int32Array([0, 1, 41])], columns: years.concat([{ key: 2025, label: '2025' }]), by: 'year' })
    expect(m.rows[0].cells[0]).toMatchObject({ n: 3, d: 42, small: false })
    expect(m.rows[0].cells[1].small).toBe(true)
    expect(m.rows[0].cells[3]).toMatchObject({ n: 0, d: 0, share: null, small: true })
  })

  it('counts only theses under the filters (the universe)', () => {
    const only2022 = TH.filter((t) => t.year === 2022)
    const m = termMatrix({ universe: only2022, hits, columns: years, by: 'year' })
    expect(m.denominators).toEqual([2, 0, 0])
    expect(m.rows[0].all).toMatchObject({ n: 2, d: 2 }) // the 2024 hit is outside
  })

  it('splits by institution, alphabetical by label', () => {
    const inst = [
      { code: 'b', label: 'Beta', name: 'Beta uni' },
      { code: 'a', label: 'Alfa', name: 'Alfa uni' },
      { code: 'c', label: 'Gamma', name: 'unused' },
    ]
    const cols = institutionColumns(TH, inst)
    expect(cols.map((c) => c.key)).toEqual(['a', 'b'])
    const m = termMatrix({ universe: TH, hits, columns: cols, by: 'inst' })
    expect(m.denominators).toEqual([3, 3])
    expect(m.rows[0].cells.map((c) => c.n)).toEqual([1, 2])
  })

  it('shades by the 95th percentile', () => {
    expect(shadeTop([0.1, 0.2, null, 0.3])).toBe(0.3)
    expect(shadeTop(Array.from({ length: 100 }, (_, i) => (i === 99 ? 1 : 0.1)))).toBe(0.1)
    expect(shadeTop([0, 0, 0.5])).toBe(0.5)
    expect(shadeTop([])).toBe(0)
  })

  it('writes CSV with a BOM, the query and the counts', () => {
    const list = { name: 'T', categories: {}, terms: [{ id: 'l', label: 'Livs, mestring', query: 'livsmestring OR folkehelse' }, { id: 'x', label: 'x', query: '' }] }
    const m = termMatrix({ universe: TH, hits: [hits[0], null], columns: years, by: 'year' })
    const csv = matrixCsv({ listName: 'T', groups: groupTerms(list), columns: years, by: 'year', matrix: m, termIndex: new Map(list.terms.map((t, i) => [t, i])) })
    expect(csv.charCodeAt(0)).toBe(0xfeff)
    const rows = parseCsv(csv)
    expect(rows).toHaveLength(4) // 3 years + "alle"; the term that was not run is left out
    expect(rows[0]).toMatchObject({ list: 'T', term_label: 'Livs, mestring', by: 'år', column: '2022', n: '2', d: '2', share: '1' })
    expect(rows[3]).toMatchObject({ column: 'alle', n: '3', d: '6', share: '0.5' })
  })
})

describe('storage', () => {
  it('keeps a list and copes with blocked storage', () => {
    const mem = new Map()
    const store = { getItem: (k) => mem.get(k) ?? null, setItem: (k, v) => mem.set(k, v) }
    expect(loadStored(store)).toBeNull()
    expect(saveStored('x', 'terms: [a]', store)).toBe(true)
    expect(loadStored(store)).toEqual({ name: 'x', text: 'terms: [a]' })
    const blocked = { getItem: () => { throw new Error('no') }, setItem: () => { throw new Error('no') } }
    expect(loadStored(blocked)).toBeNull()
    expect(saveStored('x', 'y', blocked)).toBe(false)
  })
})
