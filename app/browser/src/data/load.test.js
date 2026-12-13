// Tests for the parts of load.js that need no network.
import { describe, it, expect } from 'vitest'
import { splitMulti, toThesis } from './load.js'

describe('load', () => {
  it('splits "||" fields and tolerates empty ones', () => {
    expect(splitMulti('a||b')).toEqual(['a', 'b'])
    expect(splitMulti('')).toEqual([])
    expect(splitMulti(null)).toEqual([])
  })

  it('makes a thesis object with arrays and numbers', () => {
    const t = toThesis({ id: '1', year: 2024n, n_authors: 2n, authors: 'A||B', keywords: null, signals: 'course', title_alt: null, has_abstract: true })
    expect(t.year).toBe(2024)
    expect(t.authors).toEqual(['A', 'B'])
    expect(t.keywords).toEqual([])
    expect(t.title_alt).toBe('')
  })
})
