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
  it('writes the term list and its columns only on the Trends lens', () => {
    const s = decodeState('lens=trends&terms=lk20&termsby=inst')
    expect(s).toMatchObject({ terms: 'lk20', termsBy: 'inst' })
    expect(encodeState(s)).toBe('lens=trends&terms=lk20&termsby=inst')
    expect(encodeState(decodeState('lens=trends&terms=own'))).toBe('lens=trends&terms=own')
    expect(decodeState('lens=trends&terms=nope').terms).toBe('')
    expect(encodeState({ ...s, lens: 'list' })).toBe('lens=list')
    expect(decodeState('lens=trends&terms=lk20').selection.filters).toEqual({})
  })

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

describe('meaning search (mode and n)', () => {
  it('round-trips mode and n, and writes nothing for the defaults', () => {
    const s = emptyState()
    s.lens = 'list'
    expect(encodeState(s)).toBe('lens=list')
    s.selection.mode = 'meaning'
    s.selection.q = 'elever som ikke vil gå på skolen'
    expect(encodeState(s)).toBe('lens=list&mode=meaning&q=elever+som+ikke+vil+g%C3%A5+p%C3%A5+skolen')
    s.selection.n = 200
    expect(decodeState(encodeState(s))).toEqual(s)
  })
  it('ignores a damaged n or mode, and does not read them as filters', () => {
    const s = decodeState('mode=meaning&n=7&q=x')
    expect(s.selection.n).toBe(100)
    expect(s.selection.filters).toEqual({})
    expect(decodeState('mode=banana').selection.mode).toBe('words')
    expect(decodeState('n=50').selection.n).toBe(100) // n means nothing without the mode
  })
  it('cuts a pasted text at 2 000 characters', () => {
    const s = decodeState('mode=meaning&q=' + 'a'.repeat(2500))
    expect(s.selection.q).toHaveLength(2000)
  })
})

describe('screening seed and sample size', () => {
  it('are written only on the Screening lens', () => {
    const s = emptyState()
    s.seed = '1234'
    s.sample = 100
    expect(encodeState(s)).toBe('')
    s.lens = 'screening'
    expect(encodeState(s)).toBe('lens=screening&seed=1234&sample=100')
    s.sample = 50
    expect(encodeState(s)).toBe('lens=screening&seed=1234')
  })
  it('are read back, cleaned, and are not filters', () => {
    const s = decodeState('lens=screening&seed=12%2034&sample=20&inst=ntnu')
    expect(s).toMatchObject({ seed: '1234', sample: 20 })
    expect(s.selection.filters).toEqual({ inst: ['ntnu'] })
    expect(decodeState('sample=77').sample).toBe(50)
  })
})
