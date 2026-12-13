// Tests for the screening logic: the seeded sample, the Wilson interval, the
// summary and sentence, the storage keys and the CSV.
import { describe, it, expect } from 'vitest'
import {
  seededRandom, sampleIds, wilson, summarize, precisionSentence, describeFilters, storeKey, loadTags, saveTags, screeningCsv, cleanSeed, newSeed, dec2,
} from './screening.js'
import { parseCsv } from '../download/csv.js'

const ids = Array.from({ length: 500 }, (_, i) => `id${String(i).padStart(4, '0')}`)

describe('the seeded sample', () => {
  it('gives the same numbers for the same seed, other numbers for another', () => {
    const a = seededRandom('1234'), b = seededRandom('1234'), c = seededRandom('1235')
    const x = [a(), a(), a()]
    expect([b(), b(), b()]).toEqual(x)
    expect([c(), c(), c()]).not.toEqual(x)
    expect(x.every((v) => v >= 0 && v < 1)).toBe(true)
  })
  it('draws n distinct ids from the selection', () => {
    const s = sampleIds(ids, 50, '42')
    expect(s.length).toBe(50)
    expect(new Set(s).size).toBe(50)
    expect(s.every((id) => ids.includes(id))).toBe(true)
  })
  it('is the same for the same seed and the same selection, whatever the order of the hits', () => {
    const a = sampleIds(ids, 20, '7')
    expect(sampleIds([...ids].reverse(), 20, '7')).toEqual(a)
    const shuffled = [...ids].sort(() => Math.random() - 0.5)
    expect(sampleIds(shuffled, 20, '7')).toEqual(a)
    expect(sampleIds(ids, 20, '8')).not.toEqual(a)
  })
  it('returns every id when there are not more than n', () => {
    expect(sampleIds(['b', 'a'], 50, '1').sort()).toEqual(['a', 'b'])
    expect(sampleIds([], 50, '1')).toEqual([])
  })
  it('is not tied to the start of the list (roughly uniform)', () => {
    const hits = new Array(10).fill(0)
    for (let seed = 0; seed < 400; seed++) for (const id of sampleIds(ids, 20, String(seed))) hits[Math.floor(Number(id.slice(2)) / 50)]++
    // each tenth of the list should supply about 20 * 400 / 10 = 800
    for (const h of hits) expect(h).toBeGreaterThan(650), expect(h).toBeLessThan(950)
  })
  it('cleans a seed from the URL', () => {
    expect(cleanSeed('12 34<script>')).toBe('1234script')
    expect(cleanSeed(null)).toBe('')
    expect(cleanSeed('x'.repeat(50)).length).toBe(24)
    expect(newSeed()).toMatch(/^\d{6}$/)
  })
})

describe('Wilson interval', () => {
  it('matches known values', () => {
    const near = (got, want) => got.forEach((g, i) => expect(g).toBeCloseTo(want[i], 3))
    near(wilson(10, 20), [0.2993, 0.7007])
    near(wilson(0, 10), [0, 0.2775])
    near(wilson(10, 10), [0.7225, 1])
    near(wilson(42, 50), [0.7148, 0.9166])
    near(wilson(1, 2), [0.0945, 0.9055])
  })
  it('is [0, 1] without observations and always inside [0, 1]', () => {
    expect(wilson(0, 0)).toEqual([0, 1])
    for (let n = 1; n < 30; n++) for (let k = 0; k <= n; k++) {
      const [lo, hi] = wilson(k, n)
      expect(lo).toBeGreaterThanOrEqual(0), expect(hi).toBeLessThanOrEqual(1), expect(lo).toBeLessThanOrEqual(k / n + 1e-9), expect(hi).toBeGreaterThanOrEqual(k / n - 1e-9)
    }
  })
})

describe('summary and sentence', () => {
  const tags = { a: { tag: 'i' }, b: { tag: 'i' }, c: { tag: 'e' }, d: { tag: 'm' }, e: { note: 'bare notat' }, z: { tag: 'i' } }
  it('counts the tags of the sample only, and leaves "kanskje" out of the precision', () => {
    const s = summarize(['a', 'b', 'c', 'd', 'e', 'f'], tags)
    expect(s).toMatchObject({ n: 6, i: 2, e: 1, m: 1, rated: 3, judged: 4 })
    expect(s.precision).toBeCloseTo(2 / 3)
    expect(summarize(['d'], tags).precision).toBeNull()
  })
  it('writes the sentence to copy, with decimal commas', () => {
    const summary = summarize(['a', 'b', 'c'], { a: { tag: 'i' }, b: { tag: 'i' }, c: { tag: 'e' } })
    const sel = { q: 'mobbing', mode: 'words', n: 100, filters: { y: ['2022-2025'], inst: ['ntnu'] }, off: {} }
    const text = precisionSentence({ selection: sel, institutionLabel: (c) => c.toUpperCase(), summary, seed: '1234', version: 'V1' })
    expect(text).toBe('Presisjon for søket «mobbing» med filtrene År 2022–2025, NTNU: 0,67 (95 % KI 0,21–0,94; n = 3 trukket, 3 vurdert, frø 1234, dataversjon V1)')
    expect(dec2(0.84)).toBe('0,84')
  })
  it('describes no filters and no query', () => {
    expect(describeFilters({})).toBe('ingen')
    const s = summarize(['a'], { a: { tag: 'i' } })
    const none = precisionSentence({ selection: { q: '', mode: 'words', filters: {} }, summary: s, seed: '1', version: 'V' })
    expect(none).toContain('alle oppgaver (uten søk) uten filtre: 1,00')
  })
})

describe('storage', () => {
  const sel = { q: 'mobbing', mode: 'words', n: 100, filters: { inst: ['ntnu', 'hvl'], y: ['2022-'] }, off: {}, sort: 'relevance' }
  it('keys by data version, selection and seed', () => {
    const k = storeKey('V1', sel, '5')
    expect(k).not.toBe(storeKey('V2', sel, '5'))
    expect(k).not.toBe(storeKey('V1', sel, '6'))
    expect(k).not.toBe(storeKey('V1', { ...sel, q: 'mobbing2' }, '5'))
    expect(k).not.toBe(storeKey('V1', { ...sel, filters: { inst: ['ntnu'] } }, '5'))
  })
  it('does not depend on the order of filter values, the sort, or empty filters', () => {
    const k = storeKey('V1', sel, '5')
    expect(storeKey('V1', { ...sel, filters: { y: ['2022-'], inst: ['hvl', 'ntnu'] }, sort: 'year' }, '5')).toBe(k)
    expect(storeKey('V1', { ...sel, filters: { ...sel.filters, lang: [] } }, '5')).toBe(k)
  })
  it('ignores n in word search but not in meaning search', () => {
    expect(storeKey('V', { ...sel, n: 50 }, '1')).toBe(storeKey('V', { ...sel, n: 200 }, '1'))
    expect(storeKey('V', { ...sel, mode: 'meaning', n: 50 }, '1')).not.toBe(storeKey('V', { ...sel, mode: 'meaning', n: 200 }, '1'))
  })
  const memory = () => {
    const m = new Map()
    return { getItem: (k) => m.get(k) ?? null, setItem: (k, v) => m.set(k, v), removeItem: (k) => m.delete(k), size: () => m.size }
  }
  it('saves, loads and removes tags; survives broken storage', () => {
    const store = memory()
    expect(saveTags('k', { a: { tag: 'i', note: 'ok' } }, store)).toBe(true)
    expect(loadTags('k', store)).toEqual({ a: { tag: 'i', note: 'ok' } })
    expect(saveTags('k', {}, store)).toBe(true)
    expect(store.size()).toBe(0)
    expect(loadTags('k', { getItem: () => '{broken' })).toEqual({})
    expect(saveTags('k', { a: {} }, { setItem: () => { throw new Error('full') } })).toBe(false)
  })
})

describe('screening CSV', () => {
  it('has a BOM, the columns asked for, and a row for untagged theses too', () => {
    const sample = [{ id: 'a', title: 'En tittel, med komma', institution: 'ntnu', year: 2023 }, { id: 'b', title: 'To', institution: 'hvl', year: 2022 }]
    const csv = screeningCsv(sample, { a: { tag: 'e', note: 'feil "emne"' } }, { seed: '9', query: 'mobbing', version: 'V1' })
    expect(csv.charCodeAt(0)).toBe(0xfeff)
    const rows = parseCsv(csv)
    expect(Object.keys(rows[0])).toEqual(['id', 'title', 'institution', 'year', 'tag', 'note', 'seed', 'query', 'data_version'])
    expect(rows[0]).toMatchObject({ id: 'a', tag: 'exclude', note: 'feil "emne"', seed: '9', query: 'mobbing', data_version: 'V1' })
    expect(rows[1].tag).toBe('')
  })
})
