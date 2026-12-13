// The query parser: the text in the search box -> a list of terms and how
// they combine. Close to the emneplan browser's syntax (its README, "Query
// Syntax"), but simpler: no brackets, no sections, no regular expressions.
//
//   lesing matematikk        both words (AND is the default)
//   motivasjon OR mestring   either word (OR in capitals); OR binds tighter
//                            than AND: `a b OR c` is a AND (b OR c)
//   -barnehage, NOT barnehage   without that word
//   "tilpasset opplæring"    the exact phrase (also «…» and “…”)
//   "lesing"                 only this exact word: no other forms
//   digital*                 words that begin with "digital"
//   LK20-fag                 a word with a hyphen is the phrase "lk20 fag"
//
// Odd input never fails; it is read in the most likely way, and a warning
// code says what happened (the interface translates it, i18n `search.warn.*`):
//   unclosedQuote   a quote without its end: the rest is read as the phrase
//   strayOr         an OR without a word on both sides: ignored
//   tooManyTerms    more than MAX_TERMS terms: the rest is ignored
// Brackets, lower-case "or" and a lone "-" are not operators. A "*" that is
// not at the end of a word separates words, like any non-letter.
//
// Result: { terms, clauses, exclude, warnings }
//   terms[i]   { key, text, kind, words, negated }
//              kind: 'word' (with inflections and compounds), 'prefix'
//              (word*), 'exact' (one quoted word) or 'phrase';
//              key: the term as the word-forms panel and the URL
//              (`off=key:form`) name it: "lesing", "digital*", "\"ikt\"".
//   clauses    the AND of ORs: [[i, j], [k]] is (terms[i] OR terms[j]) AND terms[k]
//   exclude    term numbers that a thesis must not contain

import { words } from './text.js'

export const MAX_TERMS = 30
const QUOTES = '"«»“”„'

/** A term from one bare word of the query ("lesing", "digital*", "LK20-fag"),
 *  or null when it has no letters or digits. */
function wordTerm(raw) {
  const prefix = raw.endsWith('*')
  const ws = words(raw)
  if (!ws.length) return null
  if (ws.length > 1) return { key: ws.join('-'), text: ws.join('-'), kind: 'phrase', words: ws }
  const w = ws[0]
  return prefix ? { key: `${w}*`, text: `${w}*`, kind: 'prefix', words: ws } : { key: w, text: w, kind: 'word', words: ws }
}

/** A term from the inside of quotes: one exact word or a phrase. */
function quotedTerm(inner) {
  const ws = words(inner)
  if (!ws.length) return null
  const text = `"${ws.join(' ')}"`
  return { key: text, text, kind: ws.length === 1 ? 'exact' : 'phrase', words: ws }
}

/** Split the query into terms and the operators OR and NOT, in order. */
function scan(q, warnings) {
  const items = [] // { term, negated } or { op: 'OR' }
  const n = q.length
  let i = 0
  let not = false // a NOT just before
  while (i < n) {
    if (/\s/.test(q[i])) {
      i++
      continue
    }
    let negated = not
    not = false
    // "-word": the minus must touch the word ("- word" and "-" alone are nothing)
    if (q[i] === '-' && i + 1 < n && !/\s/.test(q[i + 1])) {
      negated = true
      i++
    }
    let term
    if (QUOTES.includes(q[i])) {
      let end = i + 1
      while (end < n && !QUOTES.includes(q[end])) end++
      if (end >= n) warnings.add('unclosedQuote')
      term = quotedTerm(q.slice(i + 1, end))
      i = end + 1
    } else {
      const start = i
      while (i < n && !/\s/.test(q[i]) && !QUOTES.includes(q[i])) i++
      const raw = q.slice(start, i)
      if (!negated && raw === 'OR') {
        items.push({ op: 'OR' })
        continue
      }
      if (!negated && raw === 'AND') continue // AND is the default anyway
      if (!negated && raw === 'NOT') {
        not = true
        continue
      }
      term = wordTerm(raw)
    }
    if (term) items.push({ term, negated })
  }
  return items
}

/** Parse a query string; see the top of this file. Never throws. */
export function parseQuery(q) {
  const warnings = new Set()
  const items = scan(String(q ?? ''), warnings)
  const terms = []
  const clauses = []
  const exclude = []
  const seen = new Map() // "key|negated" -> term number, so a repeated word counts once
  let orPending = false // an OR after a positive term, waiting for the next one
  let lastPositive = false
  for (const it of items) {
    if (it.op) {
      if (lastPositive && !orPending) orPending = true
      else warnings.add('strayOr')
      continue
    }
    const id = `${it.term.key}|${it.negated}`
    let k = seen.get(id)
    if (k === undefined) {
      if (terms.length >= MAX_TERMS) {
        warnings.add('tooManyTerms')
        continue
      }
      k = terms.length
      terms.push({ ...it.term, negated: it.negated })
      seen.set(id, k)
    }
    if (it.negated) {
      if (orPending) warnings.add('strayOr') // "a OR -b": read as "a -b"
      orPending = false
      lastPositive = false
      if (!exclude.includes(k)) exclude.push(k)
      continue
    }
    const last = clauses[clauses.length - 1]
    if (orPending) last.includes(k) || last.push(k)
    else if (!clauses.some((c) => c.length === 1 && c[0] === k)) clauses.push([k])
    orPending = false
    lastPositive = true
  }
  if (orPending) warnings.add('strayOr') // OR at the end
  return { terms, clauses, exclude, warnings: [...warnings] }
}
