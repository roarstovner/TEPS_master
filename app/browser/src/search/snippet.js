// Snippets and highlighting: which words of a title or an abstract are hits,
// and the best sentence or two of an abstract to show under a search hit.
// Runs on the main thread, for the cards on screen only (a few dozen).
//
// Everything returns segments, [{ text, hit }], that the page renders as
// plain text and <mark> (lib/Marked.svelte). Never as HTML: the titles and
// abstracts are the authors' text, and must not be able to inject markup.
//
// Which words are hits comes from the search result's terms (rank.js): the
// ticked forms of every term that is not excluded, and the phrases (marked
// only where their words stand side by side).

import { tokenize } from './text.js'

/** The longest snippet, in characters; a longer sentence is cut around its
 *  first hit, with "…". */
export const SNIPPET_MAX = 320

/** What to mark, from the terms of a search result:
 *  { words: Map form -> term number, phrases: [{ words, term }] }. */
export function makeMarker(terms = []) {
  const words = new Map()
  const phrases = []
  terms.forEach((t, k) => {
    if (t.negated) return
    if (t.kind === 'phrase') phrases.push({ words: t.words, term: k })
    else for (const g of t.groups) for (const f of g.forms) if (f.on && !words.has(f.form)) words.set(f.form, k)
  })
  return { words, phrases }
}

/** For each token, the term it is a hit for, or -1. */
function hitsOf(tokens, marker) {
  const hit = new Int32Array(tokens.length).fill(-1)
  if (!marker) return hit
  tokens.forEach((tk, i) => {
    const k = marker.words.get(tk.word)
    if (k !== undefined) hit[i] = k
  })
  for (const p of marker.phrases) {
    const len = p.words.length
    for (let i = 0; i + len <= tokens.length; i++) {
      let j = 0
      while (j < len && tokens[i + j].word === p.words[j]) j++
      if (j === len) for (j = 0; j < len; j++) hit[i + j] = p.term
    }
  }
  return hit
}

/** Cut text[from, to) into segments, marking the hit tokens. */
function segmentsOf(text, tokens, hit, from, to) {
  const out = []
  let at = from
  tokens.forEach((tk, i) => {
    if (hit[i] < 0 || tk.start < from || tk.end > to) return
    if (tk.start > at) out.push({ text: text.slice(at, tk.start), hit: false })
    out.push({ text: text.slice(tk.start, tk.end), hit: true })
    at = tk.end
  })
  if (at < to) out.push({ text: text.slice(at, to), hit: false })
  return out
}

/** A whole text (a title) as segments with its hits marked. */
export function highlight(text, marker) {
  const { text: t, tokens } = tokenize(text)
  return segmentsOf(t, tokens, hitsOf(tokens, marker), 0, t.length)
}

// A sentence ends at . ! ? or … (and any closing quote or bracket) followed
// by space and a capital letter, digit or opening quote, or at a line break.
// So "bl.a. lesing" does not end one.
const BREAK = /([.!?…]+["»”’')\]]*)\s+(?=[\p{Lu}\p{N}«"“(])|\s*\n\s*/gu

/** The sentences of a text, as [{ start, end }] offsets. */
export function sentences(text) {
  const out = []
  let start = 0
  for (const m of text.matchAll(BREAK)) {
    const end = m.index + (m[1]?.length ?? 0)
    if (end > start) out.push({ start, end })
    start = m.index + m[0].length
  }
  const end = text.trimEnd().length
  if (end > start) out.push({ start, end })
  return out
}

/** The best window of one or two sentences in a tokenised text: the most
 *  distinct terms hit, then the earliest, then the longer one (more context)
 *  if it fits within SNIPPET_MAX. A window starts with a sentence that has a
 *  hit (unless nothing is hit). Returns { from, to, terms }. */
function bestWindow(t, tokens, hit) {
  const sents = sentences(t)
  if (!sents.length) return null
  // the distinct terms hit in each sentence
  const termsIn = sents.map(() => new Set())
  let s = 0
  tokens.forEach((tk, i) => {
    while (s < sents.length - 1 && tk.start >= sents[s].end) s++
    if (hit[i] >= 0) termsIn[s].add(hit[i])
  })
  const anyHit = termsIn.some((x) => x.size)
  let best = null
  for (let i = 0; i < sents.length; i++) {
    if (anyHit && !termsIn[i].size) continue
    for (const j of [i, i + 1]) {
      if (j >= sents.length) continue
      const from = sents[i].start
      const to = sents[j].end
      if (j > i && to - from > SNIPPET_MAX) continue // two sentences only when they fit
      const terms = j > i ? new Set([...termsIn[i], ...termsIn[j]]).size : termsIn[i].size
      const better = !best || terms > best.terms || (terms === best.terms && (from < best.from || (from === best.from && to > best.to)))
      if (better) best = { from, to, terms }
    }
  }
  return best
}

/** Shorten a window that is too long: SNIPPET_MAX characters around its
 *  first hit, cut at word boundaries, with "…" where text was left out. */
function trimWindow(w, tokens, hit) {
  if (w.to - w.from <= SNIPPET_MAX) return { ...w, before: false, after: false }
  const first = tokens.find((tk, i) => hit[i] >= 0 && tk.start >= w.from && tk.end <= w.to)
  let from = first ? Math.max(w.from, first.start - 80) : w.from
  let to = Math.min(w.to, from + SNIPPET_MAX)
  const inside = tokens.filter((tk) => tk.start >= from && tk.end <= to)
  if (inside.length) {
    from = from === w.from ? from : inside[0].start
    to = to === w.to ? to : inside[inside.length - 1].end
  }
  return { ...w, from, to, before: from > w.from, after: to < w.to }
}

/**
 * The snippet for one thesis: the best one or two sentences of its abstract
 * with the hits marked, as { segments, alt }. Uses the other abstract
 * (`alt`: true; often the English one) when it hits more terms. Without
 * hits (an empty query, or a title-only hit) it is the first sentence or
 * two. Null when the thesis has no abstract.
 */
export function snippet(abstract, abstractAlt, marker) {
  const tries = [abstract, abstractAlt].map((text, k) => {
    if (!text || !String(text).trim()) return null
    const { text: t, tokens } = tokenize(text)
    const hit = hitsOf(tokens, marker)
    const w = bestWindow(t, tokens, hit)
    return w && { t, tokens, hit, w, alt: k === 1 }
  })
  const [main, alt] = tries
  const pick = main && (!alt || main.w.terms >= alt.w.terms) ? main : alt
  if (!pick) return null
  const w = trimWindow(pick.w, pick.tokens, pick.hit)
  const segments = segmentsOf(pick.t, pick.tokens, pick.hit, w.from, w.to)
  if (w.before) segments.unshift({ text: '… ', hit: false })
  if (w.after) segments.push({ text: ' …', hit: false })
  return { segments, alt: pick.alt }
}
