// Tests for the index, the word forms and the ranking (index.js, forms.js,
// rank.js) on a small made-up corpus with real Norwegian usage.
import { describe, it, expect } from 'vitest'
import { buildIndex, formsWithPrefix, formsContaining } from './index.js'
import { termForms } from './forms.js'
import { parseQuery } from './query.js'
import { runQuery } from './rank.js'

const DOCS = [
  /* 0 */ { year: 2023, title: 'Lesinga i småskulen', abstract: 'Denne studien handlar om lesinga til elevane.' },
  /* 1 */ { year: 2024, title: 'Høytlesing i barnehagen', abstract: 'Om lesingen i barnehagen og høytlesing for barn.' },
  /* 2 */ { year: 2022, title: 'Matematikkundervisning på mellomtrinnet', abstract: 'Studien ser på matematikkundervisning og tilpasset opplæring.' },
  /* 3 */ { year: 2025, title: 'Tilpasset undervisning', abstract: 'Opplæring som er tilpasset hver elev. Tilpasset og variert opplæring.' },
  /* 4 */ { year: 2023, title: 'Mobbing i skolen', abstract: 'Mobbing blant elever på ungdomsskolen.' },
  /* 5 */ { year: 2024, title: 'Mobbing i barnehagen', abstract: 'Mobbing blant barn i barnehage.' },
  /* 6 */ { year: 2022, title: 'Motivasjon i matematikk', abstract: 'Elevenes motivasjon og mestring.' },
  /* 7 */ { year: 2023, title: 'Mestring i kroppsøving', abstract: 'Om mestringsopplevelser.' },
  /* 8 */ { year: 2024, title: 'Digitale verktøy i norskfaget', abstract: 'Digitalisering og digital kompetanse.' },
  /* 9 */ { year: 2021, title: 'Lærerens rolle', abstract: 'Om matematikk og lesing i klasserommet.' },
  /* 10 */ { year: 2022, title: 'LK20-fag og KI-verktøy', keywords: ['tilpasset', 'opplæring'] },
]
const index = buildIndex(DOCS)

/** Run a query; returns the hit numbers in order (and the whole result). */
const run = (q, off) => runQuery(index, parseQuery(q), off)
const hits = (q, off) => Array.from(run(q, off).hits)
const formsOf = (q, kind) => run(q).terms[0].groups.find((g) => g.kind === kind).forms.map((f) => f.form)

describe('index', () => {
  it('counts the theses that contain each form', () => {
    expect(index.docCount[index.formId.get('mobbing')]).toBe(2)
    expect(index.stats.theses).toBe(DOCS.length)
  })

  it('finds forms by prefix and by substring', () => {
    const names = (ids) => ids.map((f) => index.forms[f]).sort()
    expect(names(formsWithPrefix(index, 'digital'))).toEqual(['digital', 'digitale', 'digitalisering'])
    expect(names(formsContaining(index, 'lesing'))).toEqual(['høytlesing', 'lesing', 'lesinga', 'lesingen'])
    expect(formsContaining(index, 'zzz')).toEqual([])
  })
})

describe('word forms', () => {
  it('"lesing" has its nynorsk and bokmål inflections, and høytlesing as a compound', () => {
    expect(formsOf('lesing', 'inflections').sort()).toEqual(['lesing', 'lesinga', 'lesingen'])
    expect(formsOf('lesing', 'compounds')).toEqual(['høytlesing'])
    expect(hits('lesing').sort()).toEqual([0, 1, 9])
  })

  it('"matematikk" lists matematikkundervisning as a compound', () => {
    expect(formsOf('matematikk', 'compounds')).toEqual(['matematikkundervisning'])
    expect(hits('matematikk').sort()).toEqual([2, 6, 9])
  })

  it('gives no compounds for words shorter than 5 letters', () => {
    const t = termForms(index, parseQuery('ki').terms[0])
    expect(t.compounds).toEqual([])
    expect(t.inflections.map((f) => index.forms[f])).toEqual(['ki'])
  })

  it('counts theses per form, most first', () => {
    const forms = run('mobbing').terms[0].groups[0].forms
    expect(forms).toEqual([{ form: 'mobbing', n: 2, on: true }])
  })

  it('unticking a form drops the theses that only have that form', () => {
    expect(hits('lesing', { lesing: ['lesinga'] }).sort()).toEqual([1, 9])
    const r = run('lesing', { lesing: ['lesinga'] })
    expect(r.terms[0].groups[0].forms.find((f) => f.form === 'lesinga').on).toBe(false)
    // thesis 1 has both lesingen and høytlesing: unticking one keeps it
    expect(hits('lesing', { lesing: ['høytlesing'] }).sort()).toEqual([0, 1, 9])
  })

  it('"lesing" quoted is only the exact word', () => {
    expect(hits('"lesing"')).toEqual([9])
  })
})

describe('matching', () => {
  it('a phrase matches only words side by side, in one field', () => {
    // 3 has both words but apart; 10 has them as two keywords
    expect(hits('"tilpasset opplæring"')).toEqual([2])
    expect(run('"tilpasset opplæring"').terms[0].groups[0]).toEqual({ kind: 'phrase', forms: [{ form: 'tilpasset opplæring', n: 1, on: true }] })
  })

  it('mobbing -barnehage leaves out the thesis about kindergartens', () => {
    expect(hits('mobbing -barnehage')).toEqual([4])
  })

  it('motivasjon OR mestring finds either, both first', () => {
    const h = hits('motivasjon OR mestring')
    expect(h.sort()).toEqual([6, 7])
    expect(hits('motivasjon OR mestring')[0]).toBe(6)
  })

  it('digital* finds the words that begin with digital', () => {
    expect(hits('digital*')).toEqual([8])
    expect(formsOf('digital*', 'inflections').sort()).toEqual(['digital', 'digitale', 'digitalisering'])
  })

  it('finds parts of hyphenated words, and the hyphenated word as a phrase', () => {
    expect(hits('KI')).toEqual([10])
    expect(hits('LK20-fag')).toEqual([10])
    expect(hits('fag-LK20')).toEqual([])
  })

  it('needs every AND-part', () => {
    expect(hits('lesing matematikk')).toEqual([9])
    expect(hits('lesing finnesikke')).toEqual([])
  })
})

describe('ranking', () => {
  it('puts a title hit above an abstract-only hit', () => {
    const h = hits('matematikk')
    expect(h.indexOf(6)).toBeLessThan(h.indexOf(9)) // 6 has it in the title, 9 only in the abstract
  })

  it('breaks ties by year, newest first', () => {
    const twins = buildIndex([
      { year: 2020, title: 'Uteskole' },
      { year: 2024, title: 'Uteskole' },
      { year: 2022, title: 'Uteskole' },
    ])
    expect(Array.from(runQuery(twins, parseQuery('uteskole')).hits)).toEqual([1, 2, 0])
  })

  it('lists everything, newest first, for an empty query', () => {
    const r = run('')
    expect(r.hits).toHaveLength(DOCS.length)
    const years = Array.from(r.hits, (d) => DOCS[d].year)
    expect(years).toEqual([...years].sort((a, b) => b - a))
  })

  it('lists everything except the excluded for a query of only -words', () => {
    expect(hits('-mobbing').sort((a, b) => a - b)).toEqual([0, 1, 2, 3, 6, 7, 8, 9, 10])
  })

  it('weighs a compound less than the word itself', () => {
    const r = runQuery(
      buildIndex([
        { year: 2022, title: 'x', abstract: 'Om matematikkundervisning.' },
        { year: 2022, title: 'x', abstract: 'Om matematikk sitt.' },
      ]),
      parseQuery('matematikk'),
    )
    expect(Array.from(r.hits)).toEqual([1, 0])
    expect(r.scores[0]).toBeGreaterThan(r.scores[1])
  })
})

describe('word forms of nouns in -er', () => {
  it('"lærer" has lærere, læreren and lærerne as inflections, not as compounds', () => {
    const ix = buildIndex([{ year: 2022, title: 'Lærer lærere læreren lærerne lærernes lærerutdanning' }])
    const t = termForms(ix, parseQuery('lærer').terms[0])
    expect(t.inflections.map((f) => ix.forms[f]).sort()).toEqual(['lærer', 'lærere', 'læreren', 'lærerne', 'lærernes'])
    expect(t.compounds.map((f) => ix.forms[f])).toEqual(['lærerutdanning'])
  })
})
