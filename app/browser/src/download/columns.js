// The columns of an export of theses and what they mean (also written to
// variabler.csv in every download), and the rows made from thesis objects.
// The columns are those of theses.parquet plus the abstracts, the rank in the
// exported list and, when there is a search, its score (word search) or
// similarity (meaning search). Several values in one cell are joined with "; ".

/** [column, R/parquet type, description] */
const BASE = [
  ['id', 'character', 'Oppgavens id i NVA (Nasjonalt vitenarkiv). Nøkkelen som kobler til data/nva_masters.RDS.'],
  ['institution', 'character', 'Institusjonens kortkode (for eksempel ntnu, hvl).'],
  ['year', 'integer', 'Publiseringsår i NVA.'],
  ['programme', 'character', 'Studieprogram (for eksempel MGLU 5-10). «unknown» når programmet ikke er funnet.'],
  ['title', 'character', 'Tittel.'],
  ['title_alt', 'character', 'Tittel på et annet språk, når oppgaven har det.'],
  ['language', 'character', 'Språk: nob (bokmål), nno (nynorsk), eng (engelsk) eller other.'],
  ['authors', 'character', 'Forfattere, atskilt med «; ».'],
  ['n_authors', 'integer', 'Antall forfattere.'],
  ['supervisors', 'character', 'Veiledere, atskilt med «; ».'],
  ['department', 'character', 'Institutt eller fakultet.'],
  ['keywords', 'character', 'Nøkkelord, atskilt med «; ».'],
  ['url', 'character', 'Lenke til oppgaven i NVA.'],
  ['has_pdf', 'logical', 'Om oppgaven har en åpen PDF på siden sin i NVA, da den ble hentet (TRUE/FALSE).'],
  ['handle', 'character', 'Handle-adresser (Brage), atskilt med «; ».'],
  ['course', 'character', 'Emnekode oppgaven er funnet ved, når den er funnet ved emnekode.'],
  ['signals', 'character', 'Signalene som viste at oppgaven kommer fra lærerutdanningen (course, exam, brage, files, tags, description, frontpage), atskilt med «; ».'],
  ['has_abstract', 'logical', 'Om oppgaven har sammendrag (TRUE/FALSE).'],
  ['abstract', 'character', 'Sammendrag (på oppgavens språk).'],
  ['abstract_alt', 'character', 'Sammendrag på et annet språk, når oppgaven har det.'],
  ['rank', 'integer', 'Plassen i det nedlastede utvalget (1 = først), i rekkefølgen utvalget hadde i nettleseren.'],
]
const SCORE = ['score', 'double', 'Treffpoengsum fra ordsøket (BM25 med feltvekter). Høyere er bedre; bare sammenlignbar innen dette utvalget.']
const SIMILARITY = ['similarity', 'double', 'Likhet (cosinus) mellom oppgaven og teksten i betydningssøket. Likhet er ikke relevans.']

/** The columns for a download: [{ name, type, description }]. `withScore`:
 *  'score' (word search), 'similarity' (meaning search) or null (no search). */
export function columnsFor(withScore) {
  const all = withScore === 'score' ? [...BASE, SCORE] : withScore === 'similarity' ? [...BASE, SIMILARITY] : BASE
  return all.map(([name, type, description]) => ({ name, type, description }))
}

const join = (list) => (list && list.length ? list.join('; ') : '')

/**
 * The rows of the table: one object per thesis, in the order given.
 * @param {object[]} theses thesis objects (data/load.js `toThesis`)
 * @param {Map|null} texts id -> { abstract, abstract_alt }
 * @param {null|((th: object) => number)} scoreOf score or similarity of a thesis
 * @param {'score'|'similarity'|null} scoreName name of the extra column
 */
export function thesisRows(theses, texts, scoreOf = null, scoreName = null) {
  return theses.map((th, i) => {
    const tx = texts?.get(th.id)
    const row = {
      id: th.id,
      institution: th.institution,
      year: th.year,
      programme: th.programme,
      title: th.title,
      title_alt: th.title_alt || '',
      language: th.language,
      authors: join(th.authors),
      n_authors: th.n_authors,
      supervisors: join(th.supervisors),
      department: th.department || '',
      keywords: join(th.keywords),
      url: th.url || '',
      has_pdf: th.has_pdf,
      handle: join(th.handle ? String(th.handle).split('||').filter(Boolean) : []),
      course: th.course || '',
      signals: join(th.signals),
      has_abstract: th.has_abstract,
      abstract: tx?.abstract || '',
      abstract_alt: tx?.abstract_alt || '',
      rank: i + 1,
    }
    if (scoreName && scoreOf) row[scoreName] = scoreOf(th)
    return row
  })
}
