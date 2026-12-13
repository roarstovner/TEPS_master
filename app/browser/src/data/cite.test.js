// Tests for the citation formatter.
import { describe, it, expect } from 'vitest'
import { authorName, authorList, citeText, citeParts } from './cite.js'

describe('citation', () => {
  it('turns "Fornavn Etternavn" into "Etternavn, F."', () => {
    expect(authorName('Kari Hansen')).toBe('Hansen, K.')
    expect(authorName('Anne-Marie Berg Hansen')).toBe('Hansen, A.-M. B.')
    expect(authorName('Madonna')).toBe('Madonna')
    expect(authorName('')).toBe('')
  })
  it('lists one, two and three authors', () => {
    expect(authorList(['Kari Hansen'])).toBe('Hansen, K.')
    expect(authorList(['Kari Hansen', 'Ola Berg'])).toBe('Hansen, K., & Berg, O.')
    expect(authorList(['Kari Hansen', 'Ola Berg', 'Per Åse Dal'])).toBe('Hansen, K., Berg, O., & Dal, P. Å.')
    expect(authorList([])).toBe('')
  })
  it('cuts a very long list after 19 authors', () => {
    const many = Array.from({ length: 22 }, (_, i) => `A${i} B${i}`)
    expect(authorList(many).startsWith('B0, A.,')).toBe(true)
    expect(authorList(many).endsWith('… B21, A.')).toBe(true)
  })
  it('builds the whole citation, with the title as a separate italic piece', () => {
    const th = { authors: ['Kari Hansen', 'Ola Berg'], year: 2023, title: 'Lesing i skolen', url: 'https://nva.sikt.no/registration/1' }
    expect(citeText(th, 'NTNU')).toBe('Hansen, K., & Berg, O. (2023). Lesing i skolen [Masteroppgave, NTNU]. NVA. https://nva.sikt.no/registration/1')
    expect(citeParts(th, 'NTNU')[1]).toEqual({ text: 'Lesing i skolen', italic: true })
  })
  it('does not double the full stop after a title that ends with one', () => {
    const th = { authors: ['Kari Hansen'], year: 2023, title: 'Hva nå?', url: '' }
    expect(citeText(th, 'UiO')).toBe('Hansen, K. (2023). Hva nå? [Masteroppgave, UiO]. NVA.')
  })
})
