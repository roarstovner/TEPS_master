// Tests for the colour groups and the drawing order.
import { describe, it, expect } from 'vitest'
import { makeBins, orderPoints, NO_BIN } from './bins.js'

const ctx = {
  clusters: [{ id: 3, words: ['a', 'b', 'c', 'd'] }, { id: 7, words: ['x'] }],
  programmes: ['P1', 'P2'],
  institutions: [{ code: 'ntnu', label: 'NTNU' }, { code: 'hvl', label: 'HVL' }],
  years: [2022, 2024],
  unknownLabel: 'Ukjent',
}
const T = [
  { cluster: 3, programme: 'P2', institution: 'hvl', year: 2023 },
  { cluster: 7, programme: 'unknown', institution: 'ntnu', year: 2022 },
  { cluster: -1, programme: 'P1', institution: 'ntnu', year: 2024 },
]

describe('makeBins', () => {
  it('clusters: bin = place in the cluster list; no abstract = hollow', () => {
    const { entries, bin } = makeBins('cluster', T, ctx)
    expect(entries.map((e) => e.label)).toEqual(['a, b, c', 'x'])
    expect(Array.from(bin)).toEqual([0, 1, NO_BIN])
  })
  it('programmes include "unknown" as the last entry', () => {
    const { entries, bin } = makeBins('prog', T, ctx)
    expect(entries.map((e) => e.label)).toEqual(['P1', 'P2', 'Ukjent'])
    expect(Array.from(bin)).toEqual([1, 2, NO_BIN])
  })
  it('does not list "unknown" twice when the meta already has it', () => {
    const { entries } = makeBins('prog', T, { ...ctx, programmes: ['P1', 'P2', 'unknown'] })
    expect(entries.map((e) => e.key)).toEqual(['P1', 'P2', 'unknown'])
  })
  it('years run from the first to the last year', () => {
    const { entries, bin } = makeBins('year', T, ctx)
    expect(entries.map((e) => e.label)).toEqual(['2022', '2023', '2024'])
    expect(Array.from(bin)).toEqual([1, 0, NO_BIN])
  })
  it('institutions', () => {
    const { bin } = makeBins('inst', T, ctx)
    expect(Array.from(bin)).toEqual([1, 0, NO_BIN])
  })
})

describe('orderPoints', () => {
  // 2 bins: groups are 0 faded, 1 faded hollow, 2-3 bins, 4 selected hollow
  const bin = Int16Array.from([0, 1, NO_BIN, 0, NO_BIN, 1])
  it('groups the points by style, outside the selection first', () => {
    const selected = Uint8Array.from([1, 0, 0, 0, 1, 1])
    const visible = Uint8Array.from([1, 1, 1, 1, 1, 1])
    const order = new Uint32Array(6), start = new Uint32Array(5 + 1)
    orderPoints({ bin, selected, visible }, 2, order, start)
    const g = (k) => Array.from(order.subarray(start[k], start[k + 1]))
    expect(g(0)).toEqual([1, 3]) // faded
    expect(g(1)).toEqual([2]) // faded hollow
    expect(g(2)).toEqual([0]) // selected, bin 0
    expect(g(3)).toEqual([5]) // selected, bin 1
    expect(g(4)).toEqual([4]) // selected hollow
  })
  it('leaves out hidden points (the year player) and reuses the arrays', () => {
    const selected = Uint8Array.from([1, 1, 1, 1, 1, 1])
    const visible = Uint8Array.from([1, 0, 1, 0, 1, 1])
    const order = new Uint32Array(6), start = new Uint32Array(6)
    orderPoints({ bin, selected, visible }, 2, order, start)
    expect(start[5]).toBe(4)
    expect(Array.from(order.subarray(0, 4)).sort()).toEqual([0, 2, 4, 5])
  })
})
