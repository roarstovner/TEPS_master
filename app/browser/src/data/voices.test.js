import { describe, it, expect } from 'vitest'
import { findQuote, restOfTitle, voices } from './voices.js'

describe('findQuote', () => {
  it('finds «…», “…”, „…“ and "…" with three words or more', () => {
    expect(findQuote('«Jeg følte meg ikke sett»: elevers opplevelser').quote).toBe('Jeg følte meg ikke sett')
    expect(findQuote('“We just want to play” - children in kindergarten').quote).toBe('We just want to play')
    expect(findQuote('„Det går alltid bra“ om læreres trygghet').quote).toBe('Det går alltid bra')
    expect(findQuote('"Man må tørre å feile" : en studie').quote).toBe('Man må tørre å feile')
  })
  it('ignores short quotes, and takes a later long one', () => {
    expect(findQuote('«Matte» og «lesing» i skolen')).toBeNull()
    expect(findQuote('Om «KI» og «det er jo bare hjelp å få»').quote).toBe('det er jo bare hjelp å få')
  })
  it('gives null for no quotation or an unclosed one', () => {
    expect(findQuote('Lesing i skolen')).toBeNull()
    expect(findQuote('«Jeg ble aldri hørt')).toBeNull()
    expect(findQuote(undefined)).toBeNull()
  })
  it('gives what is before and after', () => {
    const q = findQuote('Elever om «å bli sett av læreren» i klassen')
    expect(q).toMatchObject({ before: 'Elever om', after: 'i klassen' })
    expect(restOfTitle(q)).toBe('Elever om … i klassen')
    expect(restOfTitle(findQuote('«Jeg ble ikke sett» - elevers erfaringer'))).toBe('elevers erfaringer')
  })
})

describe('voices', () => {
  it('lists the theses with a quote', () => {
    const v = voices([{ title: 'Lesing' }, { title: '«Vi ble ikke hørt»: lærere' }])
    expect(v).toHaveLength(1)
    expect(v[0]).toMatchObject({ quote: 'Vi ble ikke hørt', rest: 'lærere' })
  })
})
