// Tests for the export: CSV, RIS, BibTeX, the manifest, rebuild.R and the ZIP.
import { describe, it, expect } from 'vitest'
import { unzipSync, strFromU8 } from 'fflate'
import { parquetReadObjects } from 'hyparquet'
import { toCsv, parseCsv } from './csv.js'
import { columnsFor, thesisRows } from './columns.js'
import { splitName, risRecord, toRis, texEscape, bibKey, bibEntry, toBibtex } from './refs.js'
import { makeManifest, qdaNames, qdaText } from './manifest.js'
import { rebuildR, filterLines } from './rebuild.js'
import { buildExport, zipName } from './bundle.js'

const inst = (c) => ({ ntnu: 'Norges teknisk-naturvitenskapelige universitet', hvl: 'Høgskulen på Vestlandet' })[c] ?? c

const th = (o = {}) => ({
  id: '019914c04ebe-114cd297-614c-4b53-91ff-f773a6129ec4',
  institution: 'ntnu',
  year: 2023,
  programme: 'MGLU 5-10',
  title: 'Læring og «mobbing» i skolen',
  title_alt: '',
  language: 'nob',
  authors: ['Åse Øvrebø Hansen'],
  n_authors: 1,
  supervisors: [],
  department: '',
  keywords: ['mobbing', 'sosial læring'],
  url: 'https://nva.sikt.no/registration/019914c04ebe',
  handle: '11250/1||11250/2',
  course: '',
  signals: ['exam', 'brage'],
  has_abstract: true,
  row: 0,
  ...o,
})
const texts = new Map([['019914c04ebe-114cd297-614c-4b53-91ff-f773a6129ec4', { abstract: 'Om "mobbing".\nAndre linje.', abstract_alt: '' }]])

describe('csv', () => {
  it('starts with a BOM, ends lines with CRLF and quotes what needs it', () => {
    const out = toCsv(['a', 'b'], [{ a: 'x,y', b: 'sa"y' }, { a: 'line\nbreak', b: null }, { a: true, b: 1 }])
    expect(out.charCodeAt(0)).toBe(0xfeff)
    expect(out).toBe('﻿a,b\r\n"x,y","sa""y"\r\n"line\nbreak",\r\nTRUE,1\r\n')
  })
  it('keeps æøå and reads back what it wrote', () => {
    const rows = [{ t: 'Håp, ære og øl', u: 'a "b"\nc' }]
    expect(parseCsv(toCsv(['t', 'u'], rows))).toEqual(rows)
  })
})

describe('columns and rows', () => {
  it('joins several values with "; " and adds abstracts, rank and score', () => {
    const rows = thesisRows([th(), th({ id: 'x', authors: ['A B', 'C D'] })], texts, () => 1.5, 'score')
    expect(rows[0].keywords).toBe('mobbing; sosial læring')
    expect(rows[0].handle).toBe('11250/1; 11250/2')
    expect(rows[0].abstract).toContain('mobbing')
    expect(rows[1].authors).toBe('A B; C D')
    expect(rows.map((r) => r.rank)).toEqual([1, 2])
    expect(rows[0].score).toBe(1.5)
    expect(columnsFor('score').map((c) => c.name).slice(-2)).toEqual(['rank', 'score'])
    expect(columnsFor(null).some((c) => c.name === 'score')).toBe(false)
    expect(columnsFor('similarity').at(-1).name).toBe('similarity')
  })
})

describe('RIS', () => {
  it('writes the tags in order, with surname first and the full institution name', () => {
    const r = risRecord(th(), texts.get(th().id), inst).split('\r\n')
    expect(r[0]).toBe('TY  - THES')
    expect(r).toContain('AU  - Hansen, Åse Øvrebø')
    expect(r).toContain('PY  - 2023')
    expect(r).toContain('TI  - Læring og «mobbing» i skolen')
    expect(r).toContain('PB  - Norges teknisk-naturvitenskapelige universitet')
    expect(r).toContain('M3  - Masteroppgave')
    expect(r).toContain('LA  - nob')
    expect(r).toContain('UR  - https://nva.sikt.no/registration/019914c04ebe')
    expect(r).toContain('KW  - mobbing')
    expect(r).toContain('KW  - sosial læring')
    expect(r.at(-1)).toBe('ER  - ')
    // line breaks in the abstract must not start a new RIS line
    expect(r).toContain('AB  - Om "mobbing". Andre linje.')
  })
  it('has one AU per author and leaves out a missing year, abstract and language', () => {
    const r = risRecord(th({ authors: ['Kari Nordmann', 'Ola Berg'], year: NaN, language: 'other', keywords: [] }), undefined, inst).split('\r\n')
    expect(r.filter((l) => l.startsWith('AU')).length).toBe(2)
    expect(r.some((l) => l.startsWith('PY'))).toBe(false)
    expect(r.some((l) => l.startsWith('AB'))).toBe(false)
    expect(r.some((l) => l.startsWith('LA'))).toBe(false)
    expect(r.some((l) => l.startsWith('KW'))).toBe(false)
  })
  it('uses the other-language abstract when it is all there is', () => {
    expect(risRecord(th(), { abstract: '', abstract_alt: 'English only' }, inst)).toContain('AB  - English only')
  })
  it('puts records one after the other', () => {
    const out = toRis([th(), th({ id: 'b' })], () => undefined, inst)
    expect(out.match(/ER {2}- /g).length).toBe(2)
    expect(out.endsWith('\r\n')).toBe(true)
  })
  it('splits names: last word is the surname', () => {
    expect(splitName('Anne Berg Hansen')).toEqual({ last: 'Hansen', first: 'Anne Berg' })
    expect(splitName('Hansen, Anne Berg')).toEqual({ last: 'Hansen', first: 'Anne Berg' })
    expect(splitName('Madonna')).toEqual({ last: 'Madonna', first: '' })
  })
})

describe('BibTeX', () => {
  it('escapes the special characters and keeps æøå', () => {
    expect(texEscape('A & B: 50 % of C_D #1 {x} $5 ~ ^ \\')).toBe('A \\& B: 50 \\% of C\\_D \\#1 \\{x\\} \\$5 \\textasciitilde{} \\textasciicircum{} \\textbackslash{}')
    expect(texEscape('Håp og ære')).toBe('Håp og ære')
  })
  it('makes a stable ascii key from surname, year and the id', () => {
    expect(bibKey(th())).toBe('hansen2023_114c')
    expect(bibKey(th({ authors: ['Per Øvrebø'] }))).toBe('ovrebo2023_114c')
    expect(bibKey(th({ authors: [], year: NaN }))).toBe('nva_114c')
  })
  it('writes @mastersthesis with protected title and two authors', () => {
    const e = bibEntry(th({ authors: ['Kari Nordmann', 'Ola Berg'], title: 'Skole & {læring}' }), texts.get(th().id), inst)
    expect(e.startsWith('@mastersthesis{nordmann2023_114c,')).toBe(true)
    expect(e).toContain('author = {Nordmann, Kari and Berg, Ola}')
    expect(e).toContain('title = {{Skole \\& \\{læring\\}}}')
    expect(e).toContain('school = {Norges teknisk-naturvitenskapelige universitet}')
    expect(e).toContain('year = {2023}')
    expect(e).toContain('keywords = {mobbing, sosial læring}')
    expect(e).toContain('abstract = {Om "mobbing". Andre linje.}')
    expect(e.endsWith('\n}')).toBe(true)
  })
  it('leaves out a missing year and abstract, and keeps keys unique', () => {
    const e = bibEntry(th({ year: NaN }), undefined, inst)
    expect(e).not.toContain('year =')
    expect(e).not.toContain('abstract =')
    const both = toBibtex([th(), th()], () => undefined, inst)
    expect(both).toContain('@mastersthesis{hansen2023_114c,')
    expect(both).toContain('@mastersthesis{hansen2023_114ca,')
  })
})

const ctx = (o = {}) => ({
  selection: { q: 'mobbing', filters: { y: ['2022-2024'], inst: ['ntnu'] }, off: { mobbing: ['mobbingen'] }, sort: 'year', mode: 'words', n: 100 },
  url: 'https://example.org/app/?lens=list&q=mobbing',
  version: '2026-12-09-abc',
  citation: 'Stovner, R. (2026). Datasett.',
  date: new Date('2026-12-13T10:00:00Z'),
  institutionName: inst,
  ...o,
})

describe('manifest', () => {
  it('records the query, mode, filters, unticked forms, sort, version, link and time', () => {
    const m = makeManifest({ ...ctx(), count: 3, format: 'csv', files: ['a.csv'] })
    expect(m).toMatchObject({
      query: 'mobbing',
      mode: 'ord',
      filters: { y: ['2022-2024'], inst: ['ntnu'] },
      unticked_word_forms: ['mobbing:mobbingen'],
      sort: 'year',
      n_theses: 3,
      data_version: '2026-12-09-abc',
      url: 'https://example.org/app/?lens=list&q=mobbing',
      created: '2026-12-13T10:00:00.000Z',
    })
    expect(m.app).toContain('Masteroppgaver')
    expect(m.meaning_n).toBeUndefined()
  })
  it('says betydning and how many for meaning search', () => {
    const m = makeManifest({ ...ctx({ selection: { ...ctx().selection, mode: 'meaning', n: 50 } }), count: 50, format: 'csv', files: [] })
    expect(m.mode).toBe('betydning')
    expect(m.meaning_n).toBe(50)
  })
})

describe('rebuild.R', () => {
  it('reads the ids, warns when the dataset differs and has the filters as comments', () => {
    const r = rebuildR({ ...ctx(), count: 3 })
    expect(r).toContain('https://github.com/roarstovner/TEPS_master/raw/main/data/nva_masters.RDS')
    expect(r).toContain('ider.csv')
    expect(r).toContain('warning(')
    expect(r).toContain('#   filter(year >= 2022, year <= 2024) |>')
    expect(r).toContain('#   filter(institution %in% c("ntnu"))')
    expect(r).toContain('id list')
    expect(r).toContain('2026-12-09-abc')
  })
  it('writes each filter as dplyr and notes the browser-only ones', () => {
    const lines = filterLines({ prog: ['unknown'], lang: ['nob', 'other'], authors2: ['1'], abstract: ['1'], signal: ['exam'], sup: ['Hansen, K.'], cluster: ['3'], lasso: ['abc'] })
    expect(lines.join('\n')).toContain('coalesce(programme, "unknown") %in% c("unknown")')
    expect(lines.join('\n')).toContain('n_authors >= 2')
    expect(lines.join('\n')).toContain('!is.na(abstract)')
    expect(lines.join('\n')).toContain('(^|\\\\+)(exam)(\\\\+|$)')
    expect(lines.join('\n')).toContain('Hansen, K\\\\.')
    expect(lines.filter((l) => l.startsWith('#')).length).toBe(2)
  })
  it('escapes quotes in what it writes', () => {
    const r = rebuildR({ ...ctx({ selection: { ...ctx().selection, filters: { sup: ['O"Brien'] } } }), count: 1 })
    expect(r).toContain('O\\"Brien')
  })
})

describe('qda names and text', () => {
  it('names files from institution, year and id, and numbers clashes', () => {
    expect(qdaNames([th(), th({ id: '019914c04ebe-zzz' }), th()])).toEqual(['ntnu_2023_019914c04ebe', 'ntnu_2023_019914c04ebe_2', 'ntnu_2023_019914c04ebe_3'])
  })
  it('puts the metadata first and then the abstract', () => {
    const x = qdaText(th(), texts.get(th().id), inst)
    expect(x.startsWith('﻿Læring og')).toBe(true)
    expect(x).toContain('Institusjon: Norges teknisk')
    expect(x).toContain('Om "mobbing".')
  })
})

describe('the ZIP', () => {
  const theses = [th(), th({ id: 'b-2222', authors: ['Kari Nordmann'], title: 'Annen tittel', row: 1 })]
  const files = async (format, extra = {}) => {
    const { name, bytes } = await buildExport({ format, theses, texts, scoreOf: (x) => x.row + 0.5, scoreName: 'score', ctx: ctx(), ...extra })
    return { name, z: unzipSync(bytes) }
  }
  it('has the table plus manifest, variables, ids, rebuild.R and LESMEG', async () => {
    const { name, z } = await files('csv')
    expect(name).toBe('masteroppgaver_2026-12-13_2.zip')
    expect(Object.keys(z).sort()).toEqual(['LESMEG.txt', 'ider.csv', 'manifest.json', 'masteroppgaver.csv', 'rebuild.R', 'variabler.csv'])
    const rows = parseCsv(strFromU8(z['masteroppgaver.csv']))
    expect(rows.length).toBe(2)
    expect(rows[0].title).toBe('Læring og «mobbing» i skolen')
    expect(rows[1].score).toBe('1.5')
    expect(parseCsv(strFromU8(z['ider.csv'])).map((r) => r.id)).toEqual(['019914c04ebe-114cd297-614c-4b53-91ff-f773a6129ec4', 'b-2222'])
    const vars = parseCsv(strFromU8(z['variabler.csv']))
    expect(vars.map((v) => v.variabel)).toEqual(Object.keys(rows[0]))
    expect(vars.every((v) => v.beskrivelse)).toBe(true)
    const m = JSON.parse(strFromU8(z['manifest.json']))
    expect(m.n_theses).toBe(2)
    expect(m.files).toContain('masteroppgaver.csv')
    expect(strFromU8(z['LESMEG.txt'])).toContain('Stovner, R. (2026). Datasett.')
    expect(strFromU8(z['LESMEG.txt'])).toContain('https://example.org/app/?lens=list&q=mobbing')
  })
  it('writes Parquet with types and missing values', async () => {
    const { z } = await files('parquet')
    const rows = await parquetReadObjects({ file: z['masteroppgaver.parquet'].buffer.slice(z['masteroppgaver.parquet'].byteOffset, z['masteroppgaver.parquet'].byteOffset + z['masteroppgaver.parquet'].byteLength) })
    expect(rows.length).toBe(2)
    expect(rows[0].year).toBe(2023)
    expect(rows[0].has_abstract).toBe(true)
    expect(rows[1].abstract).toBeNull()
    expect(rows[1].score).toBe(1.5)
  })
  it('writes RIS and BibTeX files', async () => {
    expect(strFromU8((await files('ris')).z['masteroppgaver.ris'])).toContain('TY  - THES')
    expect(strFromU8((await files('bibtex')).z['masteroppgaver.bib'])).toContain('@mastersthesis{')
  })
  it('writes one text per thesis and a classification sheet for QDA', async () => {
    const { z } = await files('qda')
    expect(Object.keys(z).filter((k) => k.startsWith('tekster/')).length).toBe(2)
    const sheet = parseCsv(strFromU8(z['klassifisering.csv']))
    expect(sheet[0].dokument).toBe('ntnu_2023_019914c04ebe')
    expect(Object.keys(sheet[0])).not.toContain('abstract')
    expect(strFromU8(z['LESMEG.txt'])).toContain('tekster/ (2 filer)')
  })
  it('names the zip from the date and the number', () => {
    expect(zipName(new Date('2026-01-02T00:00:00Z'), 7)).toBe('masteroppgaver_2026-01-02_7.zip')
  })
})
