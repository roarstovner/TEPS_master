// Text helpers shared by the search index, the query parser and the
// snippets: normalising, splitting a text into words, and stemming.
// Plain JavaScript without browser APIs, so node scripts can use it too
// (the embedding script of #51 imports it).
//
// What a word is: a run of letters and digits (any alphabet, æ, ø and å
// included), lower-cased and in Unicode NFC (so a decomposed "å", a + ring,
// is the same word as a typed "å"; 49 abstracts have such letters).
// Everything else separates words, hyphens and apostrophes too: "LK20-fag"
// is the two words "lk20" and "fag", so a search for LK20 finds it, and
// "KI-verktøy" is found by KI. (A query word with a hyphen becomes a phrase
// of its parts, see query.js.)
//
// Stemming uses the Snowball stemmer for Norwegian (bokmål, but it also
// strips the nynorsk endings -a, -ar, -ane, -inga: "lesinga", "lesingen",
// "lesingar" all give "lesing"), without its last step (see stem()). The
// package is @orama/stemmers (Apache-2.0), a JavaScript build of the
// Snowball algorithm (BSD). The stem is only used to group word forms; the
// index and the word-forms panel show real words.

import { stemmer } from '@orama/stemmers/norwegian'

// IS_WORD[c] is 1 when the UTF-16 code unit c is a letter, a digit or a
// combining mark. Built once: a table lookup per character is much faster
// than a regular expression over 18 million characters of abstracts.
const IS_WORD = new Uint8Array(65536)
{
  const word = /[\p{L}\p{N}\p{M}]/u
  for (let c = 0; c < 65536; c++) {
    if (c >= 0xd800 && c <= 0xdfff) continue // halves of rare characters: not letters here
    if (word.test(String.fromCharCode(c))) IS_WORD[c] = 1
  }
}

/** Whether the character at position i of s is part of a word. */
export const isWordChar = (s, i) => i >= 0 && i < s.length && IS_WORD[s.charCodeAt(i)] === 1

/** A text in Unicode NFC; null and undefined become "". Why: the same letter
 *  can be stored in two ways, and only one of them should be searched. */
export function normalize(s) {
  return s ? String(s).normalize('NFC') : ''
}

/**
 * Call fn(word, start, end) for each word of `text`, in order. `word` is
 * lower-cased; start and end are offsets into `text` (so the caller can
 * mark the word in the original). The text should be normalised first.
 * Why a callback: the index reads 2.7 million words and should not build an
 * object for each of them.
 */
export function eachWord(text, fn) {
  const lower = text.toLowerCase()
  // lower-casing changes the length only for a few rare letters (Turkish İ);
  // then lower-case word by word so that the offsets stay right
  const sameLength = lower.length === text.length
  const n = text.length
  let i = 0
  while (i < n) {
    if (IS_WORD[text.charCodeAt(i)] !== 1) {
      i++
      continue
    }
    const start = i
    while (i < n && IS_WORD[text.charCodeAt(i)] === 1) i++
    fn(sameLength ? lower.slice(start, i) : text.slice(start, i).toLowerCase(), start, i)
  }
}

/** The words of a text as an array of lower-case strings. */
export function words(text) {
  const out = []
  eachWord(normalize(text), (w) => out.push(w))
  return out
}

/** The words of a text with their places: { text (normalised), tokens:
 *  [{ word, start, end }] }. For snippets and highlighting, where the
 *  places are needed to cut the text into marked and unmarked parts. */
export function tokenize(text) {
  const t = normalize(text)
  const tokens = []
  eachWord(t, (word, start, end) => tokens.push({ word, start, end }))
  return { text: t, tokens }
}

// Snowball's last step cuts derivational endings: "kunstig" -> "kunst",
// "faglig" -> "fag", "personlig" -> "person", "skriftlig" -> "skrift". For
// grouping the forms of one word that goes too far (kunstig is not a form
// of kunst), so stem() puts such an ending back. Longest first.
const DERIVATIONAL = ['hetslov', 'elig', 'eleg', 'elov', 'slov', 'leg', 'eig', 'lig', 'els', 'lov', 'ig']

/**
 * The stem of a lower-case word, for grouping its inflections: the Snowball
 * stem without Snowball's last step ("lesingen", "lesinga" -> "lesing";
 * "kunstige" -> "kunstig", not "kunst"). The stem is always the start of the
 * word: the stemmer only cuts endings, and the step undone here only cut
 * the ending put back.
 */
export function stem(word) {
  const s = stemmer(word)
  if (s.length < word.length) for (const end of DERIVATIONAL) if (word.startsWith(s + end)) return s + end
  return s
}
