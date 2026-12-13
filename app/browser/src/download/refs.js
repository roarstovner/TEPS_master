// References for reference managers (Zotero, EndNote, Mendeley, JabRef):
// RIS and BibTeX. Authors are stored as "Fornavn Etternavn", so the last word
// is taken as the surname, as in data/cite.js (a double surname such as
// "Berg Hansen" ends up as "Hansen, ... Berg"; there is no way to tell).
//
// `institutionName` is a function: institution code -> full name.

/** "Anne Berg Hansen" -> { last: "Hansen", first: "Anne Berg" }. Some names
 *  in NVA are already "Hansen, Anne Berg": a comma means surname first. */
export function splitName(full) {
  if (String(full).includes(',')) {
    const [last, ...rest] = String(full).split(',')
    return { last: last.trim(), first: rest.join(',').trim() }
  }
  const words = String(full).trim().split(/\s+/).filter(Boolean)
  if (words.length < 2) return { last: words[0] ?? '', first: '' }
  return { last: words[words.length - 1], first: words.slice(0, -1).join(' ') }
}

/** "Hansen, Anne Berg" (just the surname when there is no first name). */
const lastFirst = (full) => {
  const { last, first } = splitName(full)
  return first ? `${last}, ${first}` : last
}

/** One line of text: line breaks and runs of spaces become one space. */
const oneLine = (s) => String(s ?? '').replace(/\s+/g, ' ').trim()

// ---------------------------------------------------------------- RIS

/** One thesis as an RIS record (CRLF lines, as the format asks). */
export function risRecord(th, texts, institutionName) {
  const lines = []
  const add = (tag, value) => {
    const v = oneLine(value)
    if (v) lines.push(`${tag}  - ${v}`)
  }
  lines.push('TY  - THES')
  for (const a of th.authors) add('AU', lastFirst(a))
  if (Number.isFinite(th.year) && th.year > 0) add('PY', th.year)
  add('TI', th.title)
  add('PB', institutionName(th.institution))
  add('M3', 'Masteroppgave')
  if (th.language && th.language !== 'other') add('LA', th.language)
  add('UR', th.url)
  add('AB', texts?.abstract || texts?.abstract_alt)
  for (const k of th.keywords) add('KW', k)
  lines.push('ER  - ')
  return lines.join('\r\n')
}

/** Many theses as one RIS file. `textsOf(th)` gives { abstract, abstract_alt } or undefined. */
export function toRis(theses, textsOf, institutionName) {
  return theses.map((th) => risRecord(th, textsOf(th), institutionName)).join('\r\n') + '\r\n'
}

// ---------------------------------------------------------------- BibTeX

// What BibTeX treats as special inside braces. UTF-8 letters (æøå) are kept:
// current LaTeX (biblatex/biber, or LuaLaTeX/XeLaTeX) and all reference
// managers read them directly.
const TEX = {
  '\\': '\\textbackslash{}',
  '{': '\\{',
  '}': '\\}',
  '&': '\\&',
  '%': '\\%',
  $: '\\$',
  '#': '\\#',
  _: '\\_',
  '^': '\\textasciicircum{}',
  '~': '\\textasciitilde{}',
}

/** Text safe inside a BibTeX field: special characters escaped, line breaks
 *  turned into spaces. */
export function texEscape(s) {
  return oneLine(s).replace(/[\\{}&%$#_^~]/g, (c) => TEX[c])
}

/** Letters a-z only, lower case: "Åse Øvrebø" -> "aseovrebo" (for keys). */
function asciiFold(s) {
  return String(s)
    .replace(/[æÆ]/g, 'ae')
    .replace(/[øØ]/g, 'o')
    .replace(/[åÅ]/g, 'a')
    .normalize('NFD')
    .replace(/[^a-zA-Z]/g, '')
    .toLowerCase()
}

/** A key that is the same every time for the same thesis, whatever the
 *  selection: surname, year, and four characters of the NVA id
 *  ("hansen2023_114c"). Without author: "nva". */
export function bibKey(th) {
  const who = asciiFold(splitName(th.authors[0] ?? '').last) || 'nva'
  const part = String(th.id).split('-')[1] ?? String(th.id).slice(-8)
  return `${who}${th.year || ''}_${part.slice(0, 4)}`
}

/** One thesis as a @mastersthesis entry. `key` is given so that a file can
 *  make its keys unique. The title is wrapped in an extra pair of braces so
 *  that BibTeX keeps its capitals. */
export function bibEntry(th, texts, institutionName, key = bibKey(th)) {
  const fields = []
  const add = (name, value) => {
    if (value) fields.push(`  ${name} = {${value}}`)
  }
  add('author', th.authors.map((a) => texEscape(lastFirst(a))).join(' and '))
  add('title', `{${texEscape(th.title)}}`)
  add('school', texEscape(institutionName(th.institution)))
  if (Number.isFinite(th.year) && th.year > 0) add('year', String(th.year))
  add('type', 'Masteroppgave')
  add('url', oneLine(th.url).replace(/[{}]/g, ''))
  add('keywords', th.keywords.map((k) => texEscape(k).replace(/,/g, ' ')).join(', '))
  add('abstract', texEscape(texts?.abstract || texts?.abstract_alt))
  return `@mastersthesis{${key},\n${fields.join(',\n')}\n}`
}

/** Many theses as one .bib file; a key used twice gets a, b, c ... added. */
export function toBibtex(theses, textsOf, institutionName) {
  const used = new Map()
  const entries = theses.map((th) => {
    const base = bibKey(th)
    const n = used.get(base) ?? 0
    used.set(base, n + 1)
    const key = n ? `${base}${String.fromCharCode(96 + n)}` : base
    return bibEntry(th, textsOf(th), institutionName, key)
  })
  return entries.join('\n\n') + '\n'
}
