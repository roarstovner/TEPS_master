// What travels with every download so that the selection can be understood
// and rebuilt later: manifest.json (the query, filters and so on), ider.csv
// (the ids), variabler.csv (the columns) and LESMEG.txt (what the files are
// and how to cite them). Pure functions; bundle.js puts them in the ZIP.

import { toCsv } from './csv.js'

export const APP_NAME = 'Masteroppgaver fra lærerutdanningene (TEPS)'

/** The unticked word forms as a flat list "term:form" (as in the URL). */
const offList = (off) => Object.entries(off ?? {}).flatMap(([term, forms]) => forms.map((f) => `${term}:${f}`))

/**
 * manifest.json as an object.
 * @param {object} c
 * @param {object} c.selection { q, filters, off, sort, mode, n }
 * @param {string} c.url the full link to the view
 * @param {string} c.version data version (meta.version)
 * @param {Date} c.date
 * @param {number} c.count number of theses
 * @param {string} c.format 'csv' | 'parquet' | 'ris' | 'bibtex' | 'qda' | 'screening'
 * @param {string[]} c.files the files in the ZIP
 * @param {object} [c.extra] more fields (screening: seed, tags)
 */
export function makeManifest({ selection, url, version, date, count, format, files, extra }) {
  const s = selection
  return {
    app: APP_NAME,
    created: date.toISOString(),
    data_version: version,
    format,
    query: s.q,
    mode: s.mode === 'meaning' ? 'betydning' : 'ord',
    // meaning search keeps only the n most similar theses
    ...(s.mode === 'meaning' ? { meaning_n: s.n } : {}),
    filters: s.filters,
    unticked_word_forms: offList(s.off),
    sort: s.sort,
    n_theses: count,
    url,
    files,
    ...(extra ?? {}),
  }
}

/** variabler.csv: one row per column. `columns` is [{ name, type, description }]. */
export const variablesCsv = (columns) =>
  toCsv(['variabel', 'type', 'beskrivelse'], columns.map((c) => ({ variabel: c.name, type: c.type, beskrivelse: c.description })))

/** ider.csv: the ids of the exported theses, in the exported order. */
export const idsCsv = (ids) => toCsv(['id'], ids.map((id) => ({ id })))

/** LESMEG.txt: what the files are, the citation and the link. */
export function readmeText({ citation, url, version, count, format, files, date }) {
  const what = {
    csv: 'Tabell (CSV, UTF-8 med BOM). I norsk Excel: bruk Data > Fra tekst/CSV og velg komma som skilletegn. I R: readr::read_csv().',
    parquet: 'Tabell i Parquet-format. I R: arrow::read_parquet(). I Python: pandas.read_parquet().',
    ris: 'Referanser i RIS-format. Importeres i Zotero, EndNote og Mendeley.',
    bibtex: 'Referanser i BibTeX-format (@mastersthesis). Importeres i Zotero, JabRef og LaTeX.',
    qda: 'En tekstfil per oppgave (mappen tekster/) og klassifisering.csv med ett rad per oppgave, til import i NVivo, MAXQDA eller ATLAS.ti. Kolonnen «dokument» er filnavnet uten .txt.',
    screening: 'Vurderingene fra utvalgsvisningen: en rad per oppgave i det trukne utvalget, med valg (inkluder/ekskluder/kanskje) og notat.',
  }[format]
  return `${'﻿'}Nedlasting fra ${APP_NAME}
${date.toISOString().slice(0, 10)} - ${count} oppgaver - dataversjon ${version}

Filene
${files.map((f) => `  ${f.name}${' '.repeat(Math.max(1, 22 - f.name.length))}${f.about}`).join('\n')}

${what}

Hvordan utvalget ble laget
manifest.json har søket, filtrene og sorteringen. Selve tekstsøket gjøres i
nettleseren og kan ikke kjøres på nytt utenfra. Id-listen (ider.csv) er det som
gjengir utvalget nøyaktig. rebuild.R henter datasettet fra GitHub og plukker
ut disse oppgavene.

Lenke til utvalget i nettleseren
${url}

Slik siterer du dataene
${citation}
`
}

/** The text of one thesis for QDA programs (one .txt per thesis). */
export function qdaText(th, tx, institutionName) {
  const head = [
    th.title,
    th.authors.length ? `Forfatter: ${th.authors.join('; ')}` : null,
    `Institusjon: ${institutionName(th.institution)}`,
    `År: ${th.year}`,
    `Program: ${th.programme}`,
    th.url ? `NVA: ${th.url}` : null,
  ]
  const body = [tx?.abstract, tx?.abstract_alt && `--- Sammendrag på annet språk ---\n${tx.abstract_alt}`].filter(Boolean)
  return `﻿${head.filter(Boolean).join('\n')}\n\n${body.join('\n\n')}\n`
}

/** Names of the QDA text files (no .txt): institution, year and the start of
 *  the id; a number is added where two would be the same. */
export function qdaNames(theses) {
  const seen = new Map()
  return theses.map((th) => {
    const base = `${th.institution}_${th.year}_${String(th.id).replace(/[^A-Za-z0-9]/g, '').slice(0, 12)}`
    const n = seen.get(base) ?? 0
    seen.set(base, n + 1)
    return n ? `${base}_${n + 1}` : base
  })
}
