// Tests for the query parser (query.js).
import { describe, it, expect } from 'vitest'
import { parseQuery, MAX_TERMS } from './query.js'

/** A compact view of a parse: clauses and exclusions as term keys. */
const brief = (q) => {
  const p = parseQuery(q)
  return { and: p.clauses.map((c) => c.map((k) => p.terms[k].key)), not: p.exclude.map((k) => p.terms[k].key), warnings: p.warnings }
}

describe('parseQuery', () => {
  it('ANDs words and lower-cases them', () => {
    expect(brief('Lesing  matematikk')).toEqual({ and: [['lesing'], ['matematikk']], not: [], warnings: [] })
  })

  it('reads OR between words, binding tighter than AND', () => {
    expect(brief('motivasjon OR mestring').and).toEqual([['motivasjon', 'mestring']])
    expect(brief('skole motivasjon OR mestring').and).toEqual([['skole'], ['motivasjon', 'mestring']])
    expect(brief('a OR b OR c').and).toEqual([['a', 'b', 'c']])
  })

  it('takes lower-case "or" as a word', () => {
    expect(brief('lesing or skriving').and).toEqual([['lesing'], ['or'], ['skriving']])
  })

  it('excludes -word and NOT word', () => {
    expect(brief('mobbing -barnehage')).toEqual({ and: [['mobbing']], not: ['barnehage'], warnings: [] })
    expect(brief('mobbing NOT barnehage').not).toEqual(['barnehage'])
  })

  it('reads quotes as a phrase or one exact word', () => {
    const p = parseQuery('"tilpasset opplæring" «lesing»')
    expect(p.terms.map((t) => [t.kind, t.key, t.words])).toEqual([
      ['phrase', '"tilpasset opplæring"', ['tilpasset', 'opplæring']],
      ['exact', '"lesing"', ['lesing']],
    ])
  })

  it('reads word* as a prefix', () => {
    const t = parseQuery('digital*').terms[0]
    expect([t.kind, t.key, t.words]).toEqual(['prefix', 'digital*', ['digital']])
  })

  it('reads a hyphenated word as a phrase of its parts', () => {
    const t = parseQuery('LK20-fag').terms[0]
    expect([t.kind, t.words]).toEqual(['phrase', ['lk20', 'fag']])
  })

  it('excludes a quoted phrase', () => {
    expect(brief('-"tilpasset opplæring" lesing')).toEqual({ and: [['lesing']], not: ['"tilpasset opplæring"'], warnings: [] })
  })

  it('reads an unclosed quote to the end, with a warning', () => {
    const p = parseQuery('lesing "tilpasset opplæring')
    expect(p.terms[1].words).toEqual(['tilpasset', 'opplæring'])
    expect(p.warnings).toEqual(['unclosedQuote'])
  })

  it('ignores a stray OR, with a warning', () => {
    expect(brief('OR lesing')).toEqual({ and: [['lesing']], not: [], warnings: ['strayOr'] })
    expect(brief('lesing OR')).toEqual({ and: [['lesing']], not: [], warnings: ['strayOr'] })
    expect(brief('lesing OR OR skriving').and).toEqual([['lesing', 'skriving']])
    expect(brief('lesing OR -skriving')).toEqual({ and: [['lesing']], not: ['skriving'], warnings: ['strayOr'] })
  })

  it('ignores what has no letters: a lone minus, brackets, punctuation', () => {
    expect(brief('- , () ""')).toEqual({ and: [], not: [], warnings: [] })
    expect(brief('(lesing OR skriving) vurdering').and).toEqual([['lesing', 'skriving'], ['vurdering']])
  })

  it('counts a repeated word once', () => {
    expect(brief('lesing lesing').and).toEqual([['lesing']])
  })

  it('stops after MAX_TERMS terms, with a warning', () => {
    const p = parseQuery(Array.from({ length: MAX_TERMS + 5 }, (_, i) => `ord${i}`).join(' '))
    expect(p.terms).toHaveLength(MAX_TERMS)
    expect(p.warnings).toEqual(['tooManyTerms'])
  })

  it('gives nothing for an empty query', () => {
    expect(parseQuery('   ')).toEqual({ terms: [], clauses: [], exclude: [], warnings: [] })
    expect(parseQuery(undefined).terms).toEqual([])
  })
})
