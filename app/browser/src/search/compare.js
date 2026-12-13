// Typical words of two groups of theses (the Compare lens, chainlink #54).
// Pure functions on the search index (index.js), so they run in the search
// worker and in tests.
//
// For every word (forms with the same stem count as one word) we count in
// how many theses of group A and of group B it occurs (document frequency,
// df). A word is typical of A when its share of A's theses is clearly
// higher than its share of B's theses:
//   - the strength is the log-likelihood ratio G2 of the 2 x 2 table
//     (df in A, df in B, theses without the word in A and in B); G2 >= 10.83
//     corresponds to p < 0.001 with one degree of freedom;
//   - the size is the ratio of the two shares, each smoothed by adding 0.5
//     to the count (so that a word missing in one group gives a finite ratio).
// The words are sorted by G2. This describes the word frequencies of the two
// groups; it is not a test of a hypothesis and not a finding.

import { NF } from './index.js'
import { STOP, stopStems } from './stopwords.js'

/** G2 at p < 0.001 (chi-square, 1 degree of freedom). */
export const G2_LIMIT = 10.83
/** A word must occur in at least this many theses of the group it is typical of. */
export const MIN_DF = 5
/** How many words are kept per group. */
export const TOP = 25

/** Log-likelihood ratio G2 (Dunning) for a word in `a` of the nA theses of A
 *  and `b` of the nB theses of B: 2 * sum of O * ln(O / E) over the four
 *  cells, where E comes from the row and column totals (0 * ln 0 = 0). */
export function g2(a, b, nA, nB) {
  const n = nA + nB
  const w = a + b // theses with the word
  let sum = 0
  for (const [o, rowTotal, colTotal] of [
    [a, nA, w],
    [b, nB, w],
    [nA - a, nA, n - w],
    [nB - b, nB, n - w],
  ]) {
    const e = (rowTotal * colTotal) / n
    if (o > 0 && e > 0) sum += o * Math.log(o / e)
  }
  return 2 * sum
}

/** The ratio of the shares with 0.5 added to the counts: ((a + 0.5) / (nA +
 *  1)) / ((b + 0.5) / (nB + 1)). Above 1: more common in A. */
export function ratio(a, b, nA, nB) {
  return (a + 0.5) / (nA + 1) / ((b + 0.5) / (nB + 1))
}

/** From candidate words { word, dfA, dfB } pick the typical words of each
 *  group: G2 >= limit, df >= minDf in the group where the word is over-
 *  represented, sorted by G2, at most `top` per group. Each result has
 *  { word, dfA, dfB, g2, ratio } where ratio is "how many times more common
 *  in this group than in the other" (above 1 on both sides). */
export function pickTypical(cands, nA, nB, { limit = G2_LIMIT, minDf = MIN_DF, top = TOP } = {}) {
  const a = []
  const b = []
  if (!nA || !nB) return { a, b }
  for (const c of cands) {
    const inA = c.dfA / nA > c.dfB / nB // over-represented in A (by share)
    if ((inA ? c.dfA : c.dfB) < minDf) continue
    const g = g2(c.dfA, c.dfB, nA, nB)
    if (g < limit) continue
    const r = ratio(c.dfA, c.dfB, nA, nB)
    ;(inA ? a : b).push({ ...c, g2: g, ratio: inA ? r : 1 / r })
  }
  const byStrength = (x, y) => y.g2 - x.g2 || (x.word < y.word ? -1 : 1)
  return { a: a.sort(byStrength).slice(0, top), b: b.sort(byStrength).slice(0, top) }
}

// stems of the stop words, made once
let stopStemSet = null

/** Can this word form be a typical word at all: three letters or more, not a number. */
const eligible = (form) => form.length >= 3 && !/^\d/.test(form) && !STOP.has(form)

/**
 * The typical words of group A (theses `rowsA`, positions in the index) and
 * group B (`rowsB`). Counts in how many theses of each group a word (all the
 * forms of one stem together) occurs, in any field, then `pickTypical`.
 * Returns { nA, nB, a, b, words } with `words` = number of words looked at;
 * `word` is the most common form of the stem and `forms` the other forms.
 */
export function compareGroups(index, rowsA, rowsB, options) {
  const nA = rowsA.length
  const nB = rowsB.length
  if (!nA || !nB) return { nA, nB, a: [], b: [], words: 0 }
  stopStemSet ??= stopStems()
  const member = new Uint8Array(index.n) // 1 = in A, 2 = in B, 3 = both
  for (const d of rowsA) member[d] |= 1
  for (const d of rowsB) member[d] |= 2
  const seenA = new Int32Array(index.n) // the last word (counted from 1) that was seen in the thesis
  const seenB = new Int32Array(index.n)
  const cands = []
  let g = 0
  for (const [s, ids] of index.stemForms) {
    if (stopStemSet.has(s)) continue
    const forms = ids.filter((f) => eligible(index.forms[f]))
    if (!forms.length) continue
    let total = 0
    for (const f of forms) total += index.docCount[f]
    if (total < MIN_DF) continue
    g++
    let dfA = 0
    let dfB = 0
    let best = forms[0]
    for (const f of forms) {
      if (index.docCount[f] > index.docCount[best]) best = f
      for (let p = index.postStart[f]; p < index.postStart[f + 1]; p++) {
        const d = (index.postSlot[p] / NF) | 0
        const m = member[d]
        if (!m) continue
        if (m & 1 && seenA[d] !== g) {
          seenA[d] = g
          dfA++
        }
        if (m & 2 && seenB[d] !== g) {
          seenB[d] = g
          dfB++
        }
      }
    }
    if (dfA + dfB) cands.push({ word: index.forms[best], dfA, dfB })
  }
  return { nA, nB, ...pickTypical(cands, nA, nB, options), words: g }
}
