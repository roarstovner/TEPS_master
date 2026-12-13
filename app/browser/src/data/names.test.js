// Tests for the shared author-name parser.
import { describe, it, expect } from 'vitest'
import { splitName, initials } from './names.js'
import { authorName } from './cite.js'

describe('splitName', () => {
  it('reads "Fornavn Etternavn"', () => {
    expect(splitName('Anne Berg Hansen')).toEqual({ last: 'Hansen', first: 'Anne Berg' })
  })
  it('reads "Etternavn, Fornavn"', () => {
    expect(splitName('Hansen, Anne Berg')).toEqual({ last: 'Hansen', first: 'Anne Berg' })
    expect(splitName('Berg Hansen, Anne')).toEqual({ last: 'Berg Hansen', first: 'Anne' })
  })
  it('keeps particles with the surname', () => {
    expect(splitName('Kari van der Berg')).toEqual({ last: 'van der Berg', first: 'Kari' })
    expect(splitName('Maria de la Cruz')).toEqual({ last: 'de la Cruz', first: 'Maria' })
    expect(splitName('de Vries, Jan')).toEqual({ last: 'de Vries', first: 'Jan' })
  })
  it('keeps a hyphenated surname whole', () => {
    expect(splitName('Ola Berg-Hansen')).toEqual({ last: 'Berg-Hansen', first: 'Ola' })
  })
  it('copes with one word and empty input', () => {
    expect(splitName('Madonna')).toEqual({ last: 'Madonna', first: '' })
    expect(splitName('')).toEqual({ last: '', first: '' })
    expect(splitName(undefined)).toEqual({ last: '', first: '' })
  })
})

describe('the citation uses the same parser', () => {
  it('gives the same surname for both forms', () => {
    expect(authorName('Hansen, Anne-Marie Berg')).toBe('Hansen, A.-M. B.')
    expect(authorName('Anne-Marie Berg Hansen')).toBe('Hansen, A.-M. B.')
    expect(authorName('Kari van der Berg')).toBe('van der Berg, K.')
    expect(authorName('Ola Berg-Hansen')).toBe('Berg-Hansen, O.')
    expect(authorName('Berg, Ola')).toBe('Berg, O.')
  })
  it('makes initials', () => {
    expect(initials('Anne-Marie Berg')).toBe('A.-M. B.')
  })
})
