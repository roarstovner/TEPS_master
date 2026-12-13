// All text shown in the interface, in Norwegian bokmål. Pattern from the
// emneplan browser: `t('key', {param: value})` fills `{param}` in the string.
// To add English later: put a second language in STRINGS (STRINGS.en) and set
// `lang`; nothing else needs to change. Keys are grouped by place: app.*,
// nav.*, front.*, list.*, about.*, load.*.

const STRINGS = {
  nb: {
    'app.title': 'Masteroppgaver fra lærerutdanningene',
    'app.skip': 'Hopp til innholdet',
    'app.version': 'Data: versjon {version}',
    'app.nav': 'Visninger',
    'app.error': 'Kunne ikke laste dataene: {message}',
    'app.retry': 'Prøv igjen',

    'nav.front': 'Forside',
    'nav.list': 'Oppgaver',
    'nav.trends': 'Trender',
    'nav.map': 'Kart',
    'nav.compare': 'Sammenlign',
    'nav.screening': 'Utvalg',
    'nav.about': 'Om dataene',

    'soon.text': 'Kommer.',

    'load.theses': 'Laster oppgaver …',
    'load.texts': 'Laster sammendrag …',
    'load.done': 'Alle data er lastet.',

    'front.heading': 'Hva skriver lærerstudentene om?',
    'front.search': 'Søk i masteroppgavene',
    'front.placeholder': 'Søk i titler …',
    'front.sentence':
      '{n} oppgaver fra {inst} institusjoner, {y0}–{y1}. Tallene dekker ikke alle kandidater – se {about}.',
    'front.aboutLink': 'Om dataene',

    'list.heading': 'Oppgaver',
    'list.counts': '{shown} av {n} oppgaver vist (utvalg: {total} oppgaver)',
    'list.live': '{n} oppgaver i utvalget',
    'list.none': 'Ingen oppgaver passer.',
    'list.search': 'Søk i titler',

    'about.heading': 'Om dataene',
    'about.version': 'Versjon',
    'about.built': 'Bygget',
    'about.n': 'Antall oppgaver',
    'about.years': 'År',
    'about.lastIncomplete': 'Siste år er ikke komplett.',
    'about.cite': 'Siter',
    'about.repo': 'Kode og data',

    'programme.unknown': 'Ukjent program',
  },
}

let lang = 'nb'

/** A UI string with `{name}` replaced from `params`; the key when missing
 *  (so a missing string is visible, not blank). */
export function t(key, params) {
  const s = STRINGS[lang][key] ?? key
  return params ? s.replace(/\{(\w+)\}/g, (m, k) => (k in params ? String(params[k]) : m)) : s
}

/** Numbers in the Norwegian way (thin spaces between thousands). */
export const num = (n) => new Intl.NumberFormat('nb-NO').format(n)
