// Tests for the placeholder title search.
import { describe, it, expect } from 'vitest'
import { searchTheses } from './naive.js'

const theses = [
  { title: 'Lesing i skolen', title_alt: '' },
  { title: 'Matematikk', title_alt: 'Reading in school' },
]
const sel = (q) => ({ q })

describe('naive search', () => {
  it('returns everything for an empty query', () => expect(searchTheses(theses, sel(''))).toHaveLength(2))
  it('ignores case and needs every word', () => {
    expect(searchTheses(theses, sel('LESING skolen'))).toHaveLength(1)
    expect(searchTheses(theses, sel('lesing matematikk'))).toHaveLength(0)
  })
  it('also looks in the alternative title', () => expect(searchTheses(theses, sel('reading'))).toHaveLength(1))
})
