// A plain title search, only so that the data path works end to end.
// #44 replaces this file with the real search (ranking, stemming, word
// forms). Keep the same entry point: searchTheses(theses, selection) returns
// the matching theses; later it may become async and run in a worker.

/** Theses whose title (or alternative title) contains every word of the
 *  query, ignoring case. An empty query matches everything. */
export function searchTheses(theses, selection) {
  const words = selection.q.toLowerCase().split(/\s+/).filter(Boolean)
  if (!words.length) return theses
  return theses.filter((t) => {
    const text = `${t.title} ${t.title_alt}`.toLowerCase()
    return words.every((w) => text.includes(w))
  })
}
