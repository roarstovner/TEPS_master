// What colour group each thesis is in, and the order to draw them in
// (chainlink #52). Pure, tested in bins.test.js.
//
// A "bin" is one colour of the legend: a cluster, a programme, a year or an
// institution. Theses without an abstract (cluster -1) have no bin: they are
// drawn hollow and grey in every colouring.

export const NO_BIN = -1

/** For a colouring mode ('cluster' | 'prog' | 'year' | 'inst') and the
 *  loaded data, the legend entries and each thesis's bin:
 *  { entries: [{ key, label }], bin: Int16Array (NO_BIN = hollow) }.
 *  `ctx`: { clusters: [{ id, words }], programmes: [code], institutions:
 *  [{ code, label }], years: [first, last], unknownLabel }. */
export function makeBins(mode, theses, ctx) {
  let entries
  let of // thesis -> key
  if (mode === 'cluster') {
    entries = ctx.clusters.map((c) => ({ key: c.id, label: c.words.slice(0, 3).join(', ') }))
    of = (th) => th.cluster
  } else if (mode === 'prog') {
    entries = [...new Set([...ctx.programmes, 'unknown'])].map((p) => ({ key: p, label: p === 'unknown' ? ctx.unknownLabel : p }))
    of = (th) => th.programme
  } else if (mode === 'year') {
    entries = []
    for (let y = ctx.years[0]; y <= ctx.years[1]; y++) entries.push({ key: y, label: String(y) })
    of = (th) => th.year
  } else {
    entries = ctx.institutions.map((i) => ({ key: i.code, label: i.label }))
    of = (th) => th.institution
  }
  const at = new Map(entries.map((e, i) => [e.key, i]))
  const bin = new Int16Array(theses.length)
  theses.forEach((th, i) => {
    bin[i] = th.cluster < 0 || th.cluster === undefined ? NO_BIN : (at.get(of(th)) ?? NO_BIN)
  })
  return { entries, bin }
}

/** Sort the points into drawing order, without making new arrays: fills
 *  `order` (Uint32Array, length >= n) with the indices of the points that are
 *  `visible`, grouped so that each group is drawn with one style, and returns
 *  the group boundaries. Groups, in drawing order:
 *    0                 outside the selection, filled grey
 *    1                 outside the selection, hollow (no abstract)
 *    2 .. 1+nBins      in the selection, one group per bin (its colour)
 *    2+nBins           in the selection, hollow (no abstract)
 *  `start` (Uint32Array of nBins + 4) gets the offsets: group g is
 *  order[start[g] .. start[g+1]). */
export function orderPoints({ bin, selected, visible }, nBins, order, start) {
  const n = bin.length
  const groups = nBins + 3
  start.fill(0, 0, groups + 1)
  const groupOf = (i) => (selected[i] ? (bin[i] < 0 ? groups - 1 : 2 + bin[i]) : bin[i] < 0 ? 1 : 0)
  for (let i = 0; i < n; i++) if (visible[i]) start[groupOf(i) + 1]++
  for (let g = 0; g < groups; g++) start[g + 1] += start[g]
  const fill = start.slice(0, groups)
  for (let i = 0; i < n; i++) if (visible[i]) order[fill[groupOf(i)]++] = i
  return start
}
