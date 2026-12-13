// Tests for text.js: words, normalising and stems.
import { describe, it, expect } from 'vitest'
import { words, tokenize, stem, normalize } from './text.js'

describe('words', () => {
  it('lower-cases and keeps æ, ø and å', () => {
    expect(words('Elevenes Økonomi på Åsane')).toEqual(['elevenes', 'økonomi', 'på', 'åsane'])
  })

  it('splits at hyphens, punctuation and quotes', () => {
    expect(words('LK20-fag, KI-verktøy og «tilpasset opplæring» i 1.–4. trinn')).toEqual(['lk20', 'fag', 'ki', 'verktøy', 'og', 'tilpasset', 'opplæring', 'i', '1', '4', 'trinn'])
  })

  it('makes a decomposed å the same as a typed one (NFC)', () => {
    expect(words('Åse')).toEqual(['åse'])
    expect(normalize('Åse')).toBe('Åse')
  })

  it('gives the place of each word in the text', () => {
    const { tokens } = tokenize('Om lesing.')
    expect(tokens).toEqual([
      { word: 'om', start: 0, end: 2 },
      { word: 'lesing', start: 3, end: 9 },
    ])
  })

  it('copes with empty and missing text', () => {
    expect(words('')).toEqual([])
    expect(words(null)).toEqual([])
  })
})

describe('stem', () => {
  it('groups the bokmål and nynorsk forms of lesing', () => {
    for (const w of ['lesing', 'lesinga', 'lesingen', 'lesingar', 'lesingane']) expect(stem(w)).toBe('lesing')
  })

  it('groups nynorsk and bokmål plurals', () => {
    for (const w of ['elevane', 'elevene', 'elever', 'elevar']) expect(stem(w)).toBe('elev')
    for (const w of ['opplæring', 'opplæringa', 'opplæringen']) expect(stem(w)).toBe('opplæring')
  })

  it('does not cut derivational endings (kunstig is not a form of kunst)', () => {
    expect(stem('kunstig')).toBe('kunstig')
    expect(stem('kunstige')).toBe('kunstig')
    expect(stem('kunsten')).toBe('kunst')
    expect(stem('faglige')).toBe('faglig')
  })

  it('is always the start of the word', () => {
    for (const w of ['matematikken', 'barnehagane', 'tilpassa', 'intelligensen', 'lærerne']) expect(w.startsWith(stem(w))).toBe(true)
  })
})
