// Stop words: function words (Norwegian bokmål and nynorsk, English) and
// words that are typical of every master's thesis ("oppgave", "informanter",
// "lærere", "elever" ...). Used by the embedding script (scripts/embed.mjs,
// for the cluster words of the map) and by the Compare lens (the typical
// words of two groups, search/compare.js). A word on this list is never
// shown as a distinctive word. Plain JavaScript: node scripts can import it.
//
// The list works on word forms as written (lower case); `stopStems` gives
// the stems of the same words, so that "lærere" and "lærerne" go with
// "lærer" (the stem is how word forms are grouped, see text.js).

import { stem } from './text.js'

export const STOP = new Set(`og i jeg det at en et den til er som på de med han av ikke ikkje der så var meg seg men ett har om vi min mitt ha hadde hun nå over da ved fra du ut sin dem oss opp man kan hans hvor eller hva skal selv sjøl her alle vil bli ble blei da blitt kunne inn når være kom noen noe ville dere deres som de dei eg ein ei eit har ho hennar hans mi mitt vår vårt dykk denne dette disse hvilke hvilken hvordan hvorfor også bare mellom både mot under etter gjennom hos uten samt slik sånn blant ulike ulik andre annen annet other både både
the of and a to in is that for it as with was on be by this are or from at an not which have has were been their its can these also between how into more than such other using used use
masteroppgave masteroppgaven oppgave oppgaven studie studien studiet denne hensikt formål problemstilling master thesis study aim research
informant informanter informantene undervisningsopplegget undervisningsopplegg problemstillingen funn funnene resultatene resultater lærere lærerne lærer elever elevene elev skolen skole skoler undervisning undervisningen støtte prosess prosessen
teachers students student school schools pupils teacher published files abstract classroom
question what about based interviews viste stort they them their work works through findings experience experiences education teaching learning understanding perspectives perspective way role important development practice
fokus erfaringer erfaring opplevelser opplevelse hvordan beskriver gjennomført gjennomføre bruk bruke brukt viser vise tre fire
å kvalitativ intervju intervjuer data analyse
hvis dersom fordi siden enn flere mange mer mest hver hele første innen innenfor utenfor rundt per skulle måtte bør burde kanskje ofte aldri alltid enda ennå hvorvidt hvem hvilket hvert sitt sine si ned gjør gjøre gjort får få fikk går gå fått blir blitt bleiv vært hadde ha har dei deira dette desse då korleis kvifor kva kven ikkje også berre mellom både eller men om
were was is are been being do does did would could should may might will shall must we our us you your he she his her they those there here when where who whom whose why while during after before above below out up down off again then once only own same so too very just if because since each any some all both few most no nor than
nb nn eng bokmål nynorsk
`.split(/\s+/).filter(Boolean))

/** The stems of the stop words. */
export const stopStems = () => new Set([...STOP].map((w) => stem(w)))
