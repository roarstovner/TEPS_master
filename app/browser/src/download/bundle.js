// Builds a download: every download is one ZIP with the data file(s) and the
// files that explain them (manifest.json, variabler.csv, ider.csv, rebuild.R,
// LESMEG.txt). The writers (fflate for the ZIP, hyparquet-writer for Parquet)
// are imported only when a download is made, so they are not in the main
// bundle.

import { toCsv } from './csv.js'
import { columnsFor, thesisRows } from './columns.js'
import { toRis, toBibtex } from './refs.js'
import { makeManifest, variablesCsv, idsCsv, readmeText, qdaText, qdaNames } from './manifest.js'
import { rebuildR } from './rebuild.js'

/** File name of a ZIP: masteroppgaver_2026-12-13_42.zip */
export const zipName = (date, count, stem = 'masteroppgaver') => `${stem}_${date.toISOString().slice(0, 10)}_${count}.zip`

/**
 * Put files in a ZIP together with the explaining files.
 * @param {object} o
 * @param {{path: string, data: string|Uint8Array, about: string}[]} o.files the data files
 * @param {{path: string, about: string}[]} [o.listed] what LESMEG.txt and the manifest list instead of `files` (QDA: one line for all the texts)
 * @param {{name, type, description}[]} o.columns the columns, for variabler.csv
 * @param {string[]} o.ids ids in the exported order, for ider.csv and rebuild.R
 * @param {object} o.ctx { selection, url, version, citation, date, format, extra }
 * @returns {Promise<Uint8Array>}
 */
export async function zipBundle({ files, listed: shown, columns, ids, ctx }) {
  const { strToU8, zipSync } = await import('fflate')
  const count = ids.length
  const explain = [
    { name: 'manifest.json', about: 'Søket, filtrene og dataversjonen (maskinlesbart)' },
    { name: 'variabler.csv', about: 'Kolonnene og hva de betyr' },
    { name: 'ider.csv', about: 'Id-ene til oppgavene i utvalget' },
    { name: 'rebuild.R', about: 'R-kode som bygger utvalget på nytt fra datasettet på GitHub' },
    { name: 'LESMEG.txt', about: 'Denne forklaringen og hvordan du siterer' },
  ]
  const listed = [...(shown ?? files).map((f) => ({ name: f.path, about: f.about })), ...explain]
  const bytes = (d) => (typeof d === 'string' ? strToU8(d) : d)
  const out = {}
  for (const f of files) out[f.path] = bytes(f.data)
  out['variabler.csv'] = strToU8(variablesCsv(columns))
  out['ider.csv'] = strToU8(idsCsv(ids))
  out['rebuild.R'] = strToU8(rebuildR({ ...ctx, count }))
  out['LESMEG.txt'] = strToU8(readmeText({ ...ctx, count, files: listed }))
  const manifest = makeManifest({ ...ctx, count, files: listed.map((f) => f.name) })
  out['manifest.json'] = strToU8(JSON.stringify(manifest, null, 2) + '\n')
  return zipSync(out, { level: 6 })
}

/** A Parquet file from rows; the column types come from `columns`. Empty
 *  text becomes a missing value (NA in R). */
async function parquetBytes(columns, rows) {
  const { parquetWriteBuffer } = await import('hyparquet-writer')
  const TYPE = { character: 'STRING', integer: 'INT32', double: 'DOUBLE', logical: 'BOOLEAN' }
  const columnData = columns.map((c) => ({
    name: c.name,
    type: TYPE[c.type] ?? 'STRING',
    data: rows.map((r) => (r[c.name] === '' || r[c.name] == null ? null : r[c.name])),
  }))
  return new Uint8Array(parquetWriteBuffer({ columnData, createdBy: 'TEPS masteroppgaver' }))
}

/**
 * Make a download of the given theses.
 * @param {object} o
 * @param {'csv'|'parquet'|'ris'|'bibtex'|'qda'} o.format
 * @param {object[]} o.theses in the exported order
 * @param {Map} o.texts id -> { abstract, abstract_alt } (all abstracts loaded)
 * @param {null|((th) => number)} o.scoreOf
 * @param {'score'|'similarity'|null} o.scoreName
 * @param {object} o.ctx see zipBundle; `institutionName(code)` also needed
 * @returns {Promise<{ name: string, bytes: Uint8Array }>}
 */
export async function buildExport({ format, theses, texts, scoreOf, scoreName, ctx }) {
  const institutionName = ctx.institutionName
  const textsOf = (th) => texts?.get(th.id)
  const columns = columnsFor(scoreName)
  const rows = thesisRows(theses, texts, scoreOf, scoreName)
  const ids = theses.map((th) => th.id)
  let files, cols = columns

  if (format === 'csv') {
    files = [{ path: 'masteroppgaver.csv', data: toCsv(columns.map((c) => c.name), rows), about: 'Tabellen (CSV, UTF-8 med BOM)' }]
  } else if (format === 'parquet') {
    files = [{ path: 'masteroppgaver.parquet', data: await parquetBytes(columns, rows), about: 'Tabellen (Parquet)' }]
  } else if (format === 'ris') {
    files = [{ path: 'masteroppgaver.ris', data: toRis(theses, textsOf, institutionName), about: 'Referanser (RIS)' }]
    cols = RIS_COLUMNS
  } else if (format === 'bibtex') {
    files = [{ path: 'masteroppgaver.bib', data: toBibtex(theses, textsOf, institutionName), about: 'Referanser (BibTeX)' }]
    cols = BIB_COLUMNS
  } else if (format === 'qda') {
    const names = qdaNames(theses)
    files = theses.map((th, i) => ({ path: `tekster/${names[i]}.txt`, data: qdaText(th, textsOf(th), institutionName), about: '' }))
    const sheetCols = [{ name: 'dokument', type: 'character', description: 'Filnavnet i tekster/ uten .txt (dokumentnavnet i NVivo, MAXQDA og ATLAS.ti).' }, ...columns.filter((c) => !c.name.startsWith('abstract'))]
    const sheet = rows.map((r, i) => ({ dokument: names[i], ...r }))
    const csv = toCsv(sheetCols.map((c) => c.name), sheet)
    cols = sheetCols
    files.push({ path: 'klassifisering.csv', data: csv, about: 'Én rad per oppgave: dokumentnavn og egenskaper (klassifiseringsark)' })
  } else throw new Error(`unknown format ${format}`)

  // QDA: LESMEG.txt and the manifest list the texts/ folder as one line, not thousands
  const shown = format === 'qda' ? [{ path: `tekster/ (${theses.length} filer)`, data: new Uint8Array(0), about: 'Én tekstfil per oppgave: tittel, metadata og sammendrag' }, files[files.length - 1]] : files
  const bytes = await zipBundle({ files, listed: shown, columns: cols, ids, ctx: { ...ctx, format } })
  return { name: zipName(ctx.date, theses.length), bytes }
}

const RIS_COLUMNS = [
  ['TY', 'Type: THES (avhandling)'], ['AU', 'Forfatter, «Etternavn, Fornavn»'], ['PY', 'År'], ['TI', 'Tittel'],
  ['PB', 'Institusjonens fulle navn'], ['M3', 'Type: Masteroppgave'], ['LA', 'Språk (nob, nno, eng)'],
  ['UR', 'Lenke til NVA'], ['AB', 'Sammendrag'], ['KW', 'Nøkkelord, ett per linje'], ['ER', 'Slutt på posten'],
].map(([name, description]) => ({ name, type: 'RIS-merke', description }))

const BIB_COLUMNS = [
  ['author', 'Forfattere, «Etternavn, Fornavn and ...»'], ['title', 'Tittel (i klammer så store bokstaver beholdes)'],
  ['school', 'Institusjonens fulle navn'], ['year', 'År'], ['type', 'Masteroppgave'], ['url', 'Lenke til NVA'],
  ['keywords', 'Nøkkelord, atskilt med komma'], ['abstract', 'Sammendrag'],
].map(([name, description]) => ({ name, type: 'BibTeX-felt', description }))

/**
 * The download of a screening: the CSV of the sample with its tags, in a ZIP
 * with the same explaining files as any download. The ids in ider.csv are the
 * sample's (rebuild.R rebuilds the sample, not the whole selection).
 * @param {object} o { sample, summary, sentence, selection, seed, url, version, citation, date, csv, columns }
 */
export async function buildScreeningExport({ sample, summary, sentence, selection, seed, url, version, citation, date, csv, columns }) {
  const extra = { screening: { seed, sample_size: sample.length, tags: { include: summary.i, exclude: summary.e, maybe: summary.m }, precision: summary.precision, ci95: summary.precision == null ? null : [summary.low, summary.high], sentence } }
  const files = [{ path: 'vurderinger.csv', data: csv, about: 'De trukne oppgavene med vurderinger (CSV, UTF-8 med BOM)' }]
  const ids = sample.map((th) => th.id)
  const bytes = await zipBundle({ files, columns, ids, ctx: { selection, url, version, citation, date, format: 'screening', extra } })
  return { name: zipName(date, sample.length, 'vurderinger'), bytes }
}
