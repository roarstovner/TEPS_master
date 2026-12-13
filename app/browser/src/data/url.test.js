// Tests for the URL <-> state conversion.
import { describe, it, expect } from 'vitest'
import { encodeState, decodeState, emptyState } from './url.js'

const roundTrip = (s) => decodeState(encodeState(s))

describe('url state', () => {
  it('writes nothing for the empty state (Front)', () => {
    expect(encodeState(emptyState())).toBe('')
    expect(decodeState('')).toEqual(emptyState())
  })

  it('round-trips query, lens, sort and an open thesis', () => {
    const s = emptyState()
    s.lens = 'list'
    s.id = '12345'
    s.selection.q = 'lesing "på tvers" -skole'
    s.selection.sort = 'year'
    expect(roundTrip(s)).toEqual(s)
  })

  it('round-trips filters, including values with commas and æøå', () => {
    const s = emptyState()
    s.lens = 'list'
    s.selection.filters = { inst: ['ntnu', 'hvl'], supervisor: ['Hansen, Åse'], y0: ['2023'] }
    expect(roundTrip(s)).toEqual(s)
  })

  it('round-trips unticked word forms', () => {
    const s = emptyState()
    s.selection.q = 'lese'
    s.selection.off = { les: ['leser', 'lesing'], skole: ['skoleår'] }
    expect(roundTrip(s)).toEqual(s)
  })

  it('opens a thesis from ?id= alone', () => {
    const s = decodeState('?id=987')
    expect(s.id).toBe('987')
    expect(s.lens).toBe('front')
  })

  it('ignores an unknown lens and sort', () => {
    const s = decodeState('?lens=nonsense&sort=nonsense')
    expect(s.lens).toBe('front')
    expect(s.selection.sort).toBe('relevance')
  })

  it('does not take reserved keys as filters', () => {
    expect(decodeState('?q=a&lens=list').selection.filters).toEqual({})
  })
})

describe('trends options', () => {
  it('writes split and measure only on the Trends lens, and reads them back', () => {
    const s = emptyState()
    s.lens = 'trends'
    s.split = 'inst'
    s.measure = 'count'
    expect(encodeState(s)).toBe('lens=trends&split=inst&measure=count')
    expect(decodeState('lens=trends&split=inst&measure=count')).toEqual(s)
    expect(decodeState('split=banana').split).toBe('all')
    expect(decodeState('lens=trends&split=inst').selection.filters).toEqual({})
  })
})

describe('map colour', () => {
  it('is written only on the Map lens, and only when not the cluster colouring', () => {
    const s = emptyState()
    s.lens = 'map'
    expect(encodeState(s)).toBe('lens=map')
    s.colour = 'year'
    expect(encodeState(s)).toBe('lens=map&colour=year')
    expect(decodeState('lens=map&colour=year').colour).toBe('year')
    s.lens = 'list'
    expect(encodeState(s)).toBe('lens=list')
  })
  it('an unknown colour falls back to cluster and is not read as a filter', () => {
    const s = decodeState('lens=map&colour=nonsense')
    expect(s.colour).toBe('cluster')
    expect(s.selection.filters).toEqual({})
    expect(decodeState('colour=year').selection.filters).toEqual({})
  })
})
