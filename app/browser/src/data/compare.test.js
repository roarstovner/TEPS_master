// Tests for the Compare lens's logic: the choice of B, the shares, the
// presets and the URL round trip of B's own selection.
import { describe, it, expect } from 'vitest'
import { restOf, ownTheses, groupB, distribution, clusterDifferences, presetProgrammes, presetYears, swapped, activePreset, withWord, lastFullYear } from './compare.js'
import { emptyState, encodeState, decodeState } from './url.js'

const mk = (id, year, institution, programme, cluster = 0) => ({ id, year, institution, programme, cluster })
const all = [mk(1, 2022, 'ntnu', 'MGLU 1-7'), mk(2, 2023, 'ntnu', 'MGLU 5-10', 1), mk(3, 2025, 'hvl', 'MGLU 1-7', 1), mk(4, 2025, 'hvl', 'MGLU 5-10'), mk(5, 2025, 'uio', 'Lektor 8-13', 2)]
const meta = { years: [2022, 2026], last_year_incomplete: true }

describe('B', () => {
  const hits = [all[0], all[2]]
  it('rest = under the same filters, not in A', () => {
    const universe = all.filter((t) => t.programme !== 'Lektor 8-13')
    expect(restOf(universe, hits).map((t) => t.id)).toEqual([2, 4])
    expect(groupB('rest', { hits, universe, all }).map((t) => t.id)).toEqual([2, 4])
  })
  it('all = every thesis', () => {
    expect(groupB('all', { hits, universe: [], all })).toBe(all)
  })
  it('own = its own search positions and filters', () => {
    const own = ownTheses(all, Int32Array.of(4, 3, 1), { inst: ['hvl'] })
    expect(own.map((t) => t.id)).toEqual([4])
    expect(ownTheses(all, null, { y: ['2025-2025'] }).map((t) => t.id)).toEqual([3, 4, 5])
    expect(groupB('own', { hits, universe: [], all, own })).toBe(own)
  })
})

describe('shares', () => {
  it('give n and the share of the whole group, in the order of the keys', () => {
    const d = distribution(all, ['ntnu', 'hvl', 'x'], (t) => t.institution)
    expect(d).toEqual([{ key: 'ntnu', n: 2, share: 0.4 }, { key: 'hvl', n: 2, share: 0.4 }, { key: 'x', n: 0, share: 0 }])
    expect(distribution([], ['a'], () => 'a')).toEqual([{ key: 'a', n: 0, share: null }])
  })
  it('find the clusters that differ most, ignoring -1', () => {
    const A = [mk(1, 2022, 'a', 'p', 0), mk(2, 2022, 'a', 'p', 0), mk(3, 2022, 'a', 'p', -1), mk(4, 2022, 'a', 'p', 1)]
    const B = [mk(5, 2022, 'a', 'p', 1), mk(6, 2022, 'a', 'p', 1)]
    const d = clusterDifferences(A, B, (t) => t.cluster)
    expect(d.map((x) => x.id)).toEqual([1, 0]) // |0.25 - 1| = 0.75, |0.5 - 0| = 0.5
    expect(d[1]).toMatchObject({ a: 2, b: 0, shareA: 0.5, shareB: 0 })
  })
})

describe('presets', () => {
  const sel = { q: 'lesing', filters: { inst: ['ntnu'], prog: ['Lektor 8-13'] }, off: {}, sort: 'relevance', mode: 'words', n: 100 }
  it('MGLU 1-7 against MGLU 5-10 keeps the search and the other filters', () => {
    const p = presetProgrammes(sel)
    expect(p.selection.filters).toEqual({ inst: ['ntnu'], prog: ['MGLU 1-7'] })
    expect(p.compare).toEqual({ b: 'own', q: 'lesing', filters: { inst: ['ntnu'], prog: ['MGLU 5-10'] } })
    expect(activePreset(p.selection, p.compare, meta)).toBe('prog')
  })
  it('first against last full year', () => {
    expect(lastFullYear(meta)).toBe(2025)
    expect(lastFullYear({ years: [2022, 2025], last_year_incomplete: false })).toBe(2025)
    const p = presetYears(sel, meta)
    expect(p.selection.filters.y).toEqual(['2022-2022'])
    expect(p.compare.filters.y).toEqual(['2025-2025'])
    expect(activePreset(p.selection, p.compare, meta)).toBe('years')
  })
  it('swap exchanges A and B only for an own B', () => {
    const p = presetProgrammes(sel)
    const s = swapped(p.selection, p.compare)
    expect(s.selection.filters.prog).toEqual(['MGLU 5-10'])
    expect(s.compare.filters.prog).toEqual(['MGLU 1-7'])
    expect(swapped(sel, { b: 'rest', q: '', filters: {} })).toBeNull()
  })
  it('adds a word to a search', () => {
    expect(withWord('lesing', 'ordforråd')).toBe('lesing ordforråd')
    expect(withWord('', 'ordforråd')).toBe('ordforråd')
  })
})

describe('B in the URL', () => {
  it('round-trips B own with its search and filters (b_ keys)', () => {
    const s = emptyState()
    s.lens = 'compare'
    s.selection.q = 'lesing'
    s.selection.filters = { prog: ['MGLU 1-7'] }
    s.compare = { b: 'own', q: 'kunstig intelligens', filters: { prog: ['MGLU 5-10'], inst: ['ntnu', 'hvl'], y: ['2025-2025'] } }
    const qs = encodeState(s)
    expect(qs).toContain('b=own')
    expect(qs).toContain('b_q=kunstig+intelligens')
    expect(qs).toContain('b_inst=ntnu&b_inst=hvl')
    expect(qs).toContain('b_y=2025-2025')
    const back = decodeState(qs)
    expect(back.compare).toEqual(s.compare)
    expect(back.selection.filters).toEqual({ prog: ['MGLU 1-7'] }) // A's filters are not mixed up with B's
    expect(back.selection.q).toBe('lesing')
  })
  it('writes nothing for the default (rest), and b=all for all', () => {
    const s = emptyState()
    s.lens = 'compare'
    expect(encodeState(s)).toBe('lens=compare')
    s.compare.b = 'all'
    expect(encodeState(s)).toBe('lens=compare&b=all')
    expect(decodeState('lens=compare&b=all').compare.b).toBe('all')
  })
  it('does not write B on other lenses, and ignores a damaged b', () => {
    const s = emptyState()
    s.compare = { b: 'own', q: 'x', filters: { inst: ['ntnu'] } }
    expect(encodeState(s)).toBe('')
    expect(decodeState('lens=compare&b=banan').compare.b).toBe('rest')
  })
})
