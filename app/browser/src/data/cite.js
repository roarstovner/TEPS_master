import { splitName, initials } from './names.js'

// A citation of one thesis in the style of APA 7, for the "Siter" box on the
// thesis page. Authors are stored as "Fornavn Etternavn" or "Etternavn, Fornavn"
// (data/names.js reads both), and the citation wants "Etternavn, F.".
//   Etternavn, F., & Etternavn, G. (2023). *Tittel* [Masteroppgave, NTNU]. NVA. url
// citeParts gives the pieces [{ text, italic }] for showing (the title in
// italics); citeText is the same as plain text for copying.

/** "Anne-Marie Berg Hansen" or "Hansen, Anne-Marie Berg" -> "Hansen, A.-M. B.";
 *  a single word stays as it is. */
export function authorName(full) {
  const { last, first } = splitName(full)
  return first ? `${last}, ${initials(first)}` : last
}

/** The author list: "A", "A, & B", "A, B, & C" (APA lists up to 20; more
 *  than that is cut after 19 with an ellipsis and the last author). */
export function authorList(authors) {
  const names = authors.map(authorName).filter(Boolean)
  if (names.length <= 1) return names[0] ?? ''
  if (names.length === 2) return `${names[0]}, & ${names[1]}`
  if (names.length > 20) return `${names.slice(0, 19).join(', ')}, … ${names[names.length - 1]}`
  return `${names.slice(0, -1).join(', ')}, & ${names[names.length - 1]}`
}

/** The citation as pieces. `institution` is the short label ("NTNU"). */
export function citeParts(th, institution) {
  const who = authorList(th.authors)
  const head = who ? `${who} (${th.year}). ` : `(${th.year}). `
  const title = String(th.title)
  const tail = ` [Masteroppgave, ${institution}]. NVA.${th.url ? ' ' + th.url : ''}`
  return [{ text: head, italic: false }, { text: title, italic: true }, { text: tail, italic: false }]
}

export const citeText = (th, institution) => citeParts(th, institution).map((p) => p.text).join('')
