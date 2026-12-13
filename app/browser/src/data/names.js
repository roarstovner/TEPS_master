// One parser for author names, used by the citation (data/cite.js) and the
// reference files (download/refs.js). NVA stores some authors as
// "Etternavn, Fornavn" and others as "Fornavn Etternavn"; both end up as
// { last, first }.
//
// Rules: a comma means surname first. Without a comma the last word is the
// surname, together with lower-case particles just before it ("van der
// Berg", "de la Cruz"). A double surname written without a comma ("Berg
// Hansen") cannot be told from a middle name, so "Hansen" is the surname.

// Lower-case words that belong to the surname when they stand before it.
const PARTICLES = new Set(['van', 'von', 'der', 'den', 'de', 'di', 'da', 'du', 'la', 'le', 'ter', 'ten', 'af', 'del', 'della', 'al', 'el'])

/** "Anne Berg Hansen" -> { last: "Hansen", first: "Anne Berg" };
 *  "Hansen, Anne Berg" -> the same; "Kari van der Berg" -> last "van der Berg". */
export function splitName(full) {
  const s = String(full ?? '')
  if (s.includes(',')) {
    const [last, ...rest] = s.split(',')
    return { last: last.trim(), first: rest.join(',').trim() }
  }
  const words = s.trim().split(/\s+/).filter(Boolean)
  if (words.length < 2) return { last: words[0] ?? '', first: '' }
  let cut = words.length - 1 // index where the surname starts
  while (cut > 1 && PARTICLES.has(words[cut - 1])) cut--
  return { last: words.slice(cut).join(' '), first: words.slice(0, cut).join(' ') }
}

/** Initials of a first name: "Anne-Marie Berg" -> "A.-M. B." */
export function initials(first) {
  return String(first)
    .split(/\s+/)
    .filter(Boolean)
    .map((w) => w.split('-').filter(Boolean).map((p) => p[0].toUpperCase() + '.').join('-'))
    .join(' ')
}
