// All text shown in the interface, in Norwegian bokmål. Pattern from the
// emneplan browser: `t('key', {param: value})` fills `{param}` in the string.
// To add English later: put a second language in STRINGS (STRINGS.en) and set
// `lang`; nothing else needs to change. Keys are grouped by place: app.*,
// nav.*, front.*, list.*, about.*, load.*, search.* (the search box and its
// help), wf.* (the word-forms panel).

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
    'front.sentence':
      '{n} oppgaver fra {inst} institusjoner, {y0}–{y1}. Tallene dekker ikke alle kandidater – se {about}.',
    'front.aboutLink': 'Om dataene',

    'list.heading': 'Oppgaver',
    'list.counts': '{n} av {total} oppgaver',
    'list.counts.search': '{n} av {total} oppgaver ({m} treff på søket før filtrene)',
    'list.showing': 'Viser {shown} av {n}',
    'list.more': 'Vis flere',
    'list.formsSummary': '{term}: {n} former',
    'list.keys': 'Tastatur: / søker, j og k flytter mellom oppgavene, Enter åpner, Esc lukker oppgaven.',
    'list.supervisors': 'Veiledere: ',
    'list.filterSupervisor': 'Vis oppgaver med veileder {name}',
    'list.none': 'Ingen oppgaver passer.',
    'list.sort': 'Sorter',
    'list.sort.relevance': 'Relevans',
    'list.sort.year': 'År, nyeste først',
    'list.sort.title': 'Tittel',
    'list.time': 'Søket tok {ms} ms',
    'list.altAbstract': 'Fra det andre sammendraget',

    'search.label': 'Søk i masteroppgavene',
    'search.placeholder': 'Søk i titler, emneord og sammendrag …',
    'search.building': 'Bygger søkeindeks … Foreløpig søkes det bare i titler og emneord.',
    'search.error': 'Søket virker ikke nå. Last siden på nytt for å prøve igjen.',
    'search.help': 'Søketips',
    'search.help.and': 'begge ordene (OG er standard)',
    'search.help.or': 'ett av ordene (OR med store bokstaver)',
    'search.help.not': 'uten ordet med minustegn foran',
    'search.help.phrase': 'nøyaktig denne frasen',
    'search.help.exact': 'bare akkurat dette ordet, ingen andre former',
    'search.help.prefix': 'ord som begynner med «digital»',
    'search.help.hyphen': 'ord med bindestrek søkes som frase: «lk20 fag»',
    'search.help.forms':
      'Et ord finner også bøyningsformene sine (lesing: lesinga, lesingen) og, når ordet har minst fem bokstaver, sammensetninger (høytlesing, lesingsforståelse). Under søkefeltet ser du formene, med antall oppgaver, og kan fjerne haken for dem du ikke vil ha med.',
    'search.help.rank':
      'Treffene sorteres etter relevans (BM25): treff i tittelen teller mest (3), så engelsk tittel og emneord (2), så sammendragene (1); sammensetninger teller litt mindre enn ordet selv. Ved lik relevans kommer nyeste først.',
    'search.warn.unclosedQuote': 'Anførselstegnet er ikke lukket, så resten av søket leses som en frase.',
    'search.warn.strayOr': 'OR må stå mellom to ord. Den ble oversett.',
    'search.warn.tooManyTerms': 'Søket har for mange ord; bare de første {n} brukes.',

    'wf.heading': 'Ordformer i søket',
    'wf.excluded': 'uten',
    'wf.theses': '{n} oppgaver',
    'wf.inflections': 'Bøyningsformer',
    'wf.prefix': 'Begynner med «{prefix}»',
    'wf.exact': 'Akkurat dette ordet',
    'wf.compounds': 'Sammensetninger',
    'wf.phrase': 'Frase',
    'wf.none': 'Finnes ikke i oppgavene.',
    'wf.form': '{form}: {n} oppgaver',
    'wf.more': 'Vis alle ({n})',
    'wf.fewer': 'Vis færre',

    'about.heading': 'Om dataene',
    'about.version': 'Versjon',
    'about.built': 'Bygget',
    'about.n': 'Antall oppgaver',
    'about.years': 'År',
    'about.lastIncomplete': 'Siste år er ikke komplett.',
    'about.cite': 'Siter',
    'about.repo': 'Kode og data',

    'filter.heading': 'Filtre',
    'filter.button': 'Filtre ({n})',
    'filter.button0': 'Filtre',
    'filter.reset': 'Nullstill filtre',
    'filter.close': 'Vis oppgavene',
    'filter.active': 'Valgte filtre',
    'filter.remove': 'Fjern filter: {label}',
    'filter.year': 'År',
    'filter.yearFrom': 'Fra',
    'filter.yearTo': 'Til',
    'filter.yearAny': 'Alle',
    'filter.yearCounts': 'Oppgaver per år: {list}',
    'filter.inst': 'Institusjon',
    'filter.prog': 'Program',
    'filter.lang': 'Språk',
    'filter.signal': 'Funnet av',
    'filter.other': 'Andre',
    'filter.authors2': 'To eller flere forfattere',
    'filter.abstract': 'Har sammendrag',
    'filter.sup': 'Veileder',
    'filter.supSearch': 'Skriv et navn',
    'filter.supHelp': 'Skriv en del av navnet for å få forslag.',
    'filter.supNone': 'Ingen veileder med dette navnet.',
    'filter.chip.year': 'År {range}',
    'filter.chip.sup': 'Veileder: {name}',
    'filter.zero': '0 oppgaver',
    'filter.n': '{n} oppgaver',
    'lang.nob': 'Bokmål',
    'lang.nno': 'Nynorsk',
    'lang.eng': 'Engelsk',
    'lang.other': 'Annet',

    'thesis.back': 'Tilbake til listen',
    'thesis.loading': 'Laster oppgaven …',
    'thesis.notFound': 'Fant ingen oppgave med denne id-en. Lenken kan være gammel, eller dataene er oppdatert.',
    'thesis.authors': 'Forfatter(e)',
    'thesis.institution': 'Institusjon',
    'thesis.programme': 'Program',
    'thesis.year': 'År',
    'thesis.language': 'Språk',
    'thesis.department': 'Institutt',
    'thesis.course': 'Emnekode',
    'thesis.supervisors': 'Veiledere',
    'thesis.supervisorHint': 'Klikk på et navn for å se oppgavene de har veiledet.',
    'thesis.altTitle': 'Alternativ tittel',
    'thesis.abstract': 'Sammendrag',
    'thesis.abstractIn': 'Sammendrag ({lang})',
    'thesis.abstractAlt': 'Alternativt sammendrag',
    'thesis.abstractLoading': 'Laster sammendrag …',
    'thesis.abstractNone': 'Oppgaven har ikke sammendrag i dataene.',
    'thesis.keywords': 'Emneord',
    'thesis.keywordHint': 'Klikk på et emneord for å søke på det.',
    'thesis.found': 'Funnet av',
    'thesis.foundExplain': 'Et signal er en opplysning som viser at en oppgave kommer fra lærerutdanningen, for eksempel en emnekode eller en eksamen.',
    'thesis.foundMore': 'Les mer i metodebeskrivelsen',
    'thesis.links': 'Lenker',
    'thesis.nva': 'Les oppgaven i NVA',
    'thesis.brage': 'Brage ({handle})',
    'thesis.copy': 'Kopier lenke',
    'thesis.copied': 'Lenken er kopiert.',
    'thesis.copyFailed': 'Kunne ikke kopiere. Marker lenken i adressefeltet.',
    'thesis.cite': 'Siter',
    'thesis.citeCopy': 'Kopier sitatet',
    'thesis.citeCopied': 'Sitatet er kopiert.',
    'thesis.report': 'Feil klassifisering?',
    'thesis.reportTitle': 'Feil klassifisering: {title}',
    'thesis.reportBody':
      'Oppgave: {title}\nNVA-id: {id}\nInstitusjon: {institution}\nÅr: {year}\nProgram: {programme}\nFunnet av: {signals}\nLenke: {link}\n\nHva er galt? (for eksempel: dette er ikke en lærerutdanningsoppgave, eller programmet er feil)\n',
    'thesis.similar': 'Lignende oppgaver',
    'thesis.similarSoon': 'Kommer senere: oppgaver som ligner på denne, funnet med innebygging av tekstene (chainlink #53).',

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
