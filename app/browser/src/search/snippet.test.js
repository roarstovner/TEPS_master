// Tests for snippets and highlighting (snippet.js).
import { describe, it, expect } from 'vitest'
import { buildIndex } from './index.js'
import { parseQuery } from './query.js'
import { runQuery } from './rank.js'
import { makeMarker, highlight, snippet, sentences, SNIPPET_MAX } from './snippet.js'

const index = buildIndex([
  { year: 2023, title: 'Lesinga i småskulen', abstract: 'Om lesing og høytlesing.' },
  { year: 2023, title: 'Tilpasset opplæring', abstract: 'Tilpasset opplæring.' },
])
const marker = (q, off) => makeMarker(runQuery(index, parseQuery(q), off).terms)
/** The marked words of some segments. */
const marked = (segs) => segs.filter((s) => s.hit).map((s) => s.text)
const plain = (segs) => segs.map((s) => s.text).join('')

describe('highlight', () => {
  it('marks the ticked forms in a title, keeping the original letters', () => {
    const segs = highlight('Lesinga i småskulen', marker('lesing'))
    expect(segs).toEqual([
      { text: 'Lesinga', hit: true },
      { text: ' i småskulen', hit: false },
    ])
  })

  it('does not mark an unticked form or an excluded term', () => {
    expect(marked(highlight('Lesinga og høytlesing', marker('lesing', { lesing: ['høytlesing'] })))).toEqual(['Lesinga'])
    expect(marked(highlight('Lesinga', marker('-lesing')))).toEqual([])
  })

  it('marks a phrase only where its words stand side by side', () => {
    const segs = highlight('Tilpasset opplæring og opplæring som er tilpasset', marker('"tilpasset opplæring"'))
    expect(marked(segs)).toEqual(['Tilpasset', 'opplæring'])
  })

  it('keeps markup as plain text (rendered as text, never as HTML)', () => {
    const segs = highlight('<b>lesing</b>', marker('lesing'))
    expect(plain(segs)).toBe('<b>lesing</b>')
    expect(marked(segs)).toEqual(['lesing'])
  })

  it('gives the whole text unmarked without a query', () => {
    expect(highlight('Lesinga', makeMarker([]))).toEqual([{ text: 'Lesinga', hit: false }])
  })
})

describe('sentences', () => {
  it('ends a sentence at . ! ? before a capital, not inside "bl.a. lesing"', () => {
    const t = 'Vi så bl.a. lesing. Neste setning! «Tredje» her'
    expect(sentences(t).map((s) => t.slice(s.start, s.end))).toEqual(['Vi så bl.a. lesing.', 'Neste setning!', '«Tredje» her'])
  })
})

describe('snippet', () => {
  const abstract = 'Denne studien handler om skolen. Elevene leser mye. Lesinga blir bedre med høytlesing. Til slutt drøftes funnene.'

  it('picks the sentence with the most terms hit, then the earliest', () => {
    const s = snippet(abstract, '', marker('lesing'))
    expect(plain(s.segments).startsWith('Lesinga blir bedre')).toBe(true)
    expect(marked(s.segments)).toEqual(['Lesinga', 'høytlesing'])
    expect(s.alt).toBe(false)
  })

  it('gives the first sentences when nothing is hit', () => {
    const s = snippet(abstract, '', makeMarker([]))
    expect(plain(s.segments)).toBe('Denne studien handler om skolen. Elevene leser mye.')
    expect(marked(s.segments)).toEqual([])
  })

  it('uses the other abstract when the hit is only there', () => {
    const s = snippet('Ingen treff her.', 'Om lesing i engelsk.', marker('lesing'))
    expect(s.alt).toBe(true)
    expect(marked(s.segments)).toEqual(['lesing'])
  })

  it('cuts a very long sentence around its first hit, with …', () => {
    const long = `${'ord '.repeat(150)}lesing ${'mer '.repeat(150)}slutt.`
    const s = snippet(long, '', marker('lesing'))
    const text = plain(s.segments)
    expect(text.startsWith('… ')).toBe(true)
    expect(text.endsWith(' …')).toBe(true)
    expect(text.length).toBeLessThanOrEqual(SNIPPET_MAX + 4)
    expect(marked(s.segments)).toEqual(['lesing'])
  })

  it('is null without an abstract', () => {
    expect(snippet('', null, marker('lesing'))).toBeNull()
  })
})
