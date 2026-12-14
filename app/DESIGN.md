# Design: the new theses browser

Chainlink #37 (plan in #40). Builds on `app/BRAINSTORM.md`.

**This is the design as built** (as of 2026-12-14, chainlink #41-#58). It
began as the brief for the build and has been updated to what the app does.
How to run, update and publish the app is in `app/browser/README.md`; this
file says what it is for and why. Keep it up to date when a decision changes.
The open questions for the owner are at the end.

## Decisions (user, 2026-12-13)

- **Stack:** Svelte 5 + Vite, the same as the emneplan browser in
  `../TEPS_course_content_harvest/app/browser/`. We **copy** what fits from
  there (no shared code across repos) and adapt it.
- **Hosting:** a static site on GitHub Pages, public in the end. The repo is
  public, so **deploying means publishing**. Deploying is a manual, deliberate
  step (`npm run deploy`) that only the user runs.
- **No language-model content in this phase.** Coding the theses (method,
  participants, themes …) is phase two of the research project, done properly
  with human coders. No LLM profiles, no LLM summaries, no LLM cluster labels.
  Embeddings are used only to place theses near each other (map, "more like
  this", meaning search), and are explained as such.
- **Themes:** for now only what the data suggest: clusters on the map,
  labelled with their most distinctive words. A principled theme vocabulary
  belongs to phase two.
- **Interface in Norwegian bokmål.** All strings live in one file so English
  can be added later.
- **Supervisors** are shown by name on thesis cards and can be filtered on
  (OK while testing; revisit before going public). No overview of counts per
  person.
- Work happens on the branch `browser-v2`; the old Shiny app is deleted (it
  stays in git history).

## Decision (user, 2026-12-14): search and filters on every view

On review the user found that the search still applied on Trender and Kart,
but the search box and the filters were only on Oppgaver, so it looked as if
it did not. The user suggested keeping the search and the filters at the
side on every tab, and changing only the view, and left the design to us.
Built so (chainlink #62): the views of the selection (Liste, Trender, Kart,
Sammenlign, Sjekk søket) share one workspace (`lib/Workspace.svelte`): a grey
panel with the search, the word forms (folded under "Ordformer") and the
filters, which stays put; tabs above the view; and one shared line with the
count, the filters in use and "Last ned utvalget". The header has only the
pages: Forside, Søk (back to the view seen last), Om dataene, Hjelp. The
List tab is called "Liste" (a view, like Trender and Kart). The views' own
headings are for screen readers only, since the tab names the view. On a
phone the search is on top and the filters are in a dialog, as before.

## Decision (user, 2026-12-14): a friendlier look, and a theme switch

On review the user found the look technical and colourless and the dark
theme very hard, and asked for a button to choose between the light and
the dark theme. The design was left to us (chainlink #64). Built so:

- **A classroom, not a dashboard.** The header is a blackboard (dark green,
  chalk-white text) with a wooden chalk tray under it, in both themes; on
  the front page the board runs on into the question, the search box and the
  examples. The dark theme is the board itself: soft slate green with warm
  chalk-white text, 10:1 instead of 14:1, so less glare.
- **Three colours, one job each:** board green frames the page (header,
  filter panel, tabs), ink blue is what can be clicked, chalk yellow marks
  what the search found.
- **Softer controls:** buttons have a soft fill and a quiet edge (their text
  names them); text fields, selects and checkboxes keep an edge at 3:1;
  rounder corners.
- **Lexend** (user agreed to a font package, chainlink #65), served from
  the site (`@fontsource-variable/lexend`), 15px for the body. It was made
  to make reading easier for pupils, and is open and friendly. Atkinson
  Hyperlegible Next was tried first and dropped: its zero is slashed, which
  in Norwegian reads like the letter Ø (2Ø26). Lexend has no tabular figures
  and no italic; numbers in tables are right-aligned, and the browser slants
  the few italics (citations).
- **Lys | Mørk** at the right of the header. Until the visitor chooses, the
  page follows the system setting; the choice is kept in the browser, and
  choosing the system's own theme again forgets it.

## Users

1. **The topic seeker:** "What do teacher students' theses say about X?"
2. **The corpus researcher:** "What do they write about, how, and how has it
   changed?"
3. **The student choosing a topic:** "Has this been done? Who supervises
   it?"

## Concepts

- **Selection:** search + filters. It is the whole state and lives in the URL.
- **Lens:** a page. The **views** of the selection are List, Trends, Map,
  Compare and Screening; they share the workspace (search and filters at the
  side, a tab per view). Switching lenses keeps the selection.
- Project words (README "Words") apply: **programme**, **signal**,
  `"unknown"`. In the interface: "Ukjent program", and signals in plain
  Norwegian ("emnekode", "eksamen", "Brage-samling", "emneord", "filnavn"),
  with the code in a tooltip.

## Non-negotiables (acceptance criteria for every issue)

1. Ranked search with Norwegian stemming, compounds and a word-forms panel;
   under 100 ms per keystroke.
2. Every thesis links to NVA (and its Brage handle), shows the authors' own
   title and abstract unchanged, and shows the signals that found it. A
   "Feil klassifisering?" link opens a prefilled GitHub issue.
3. Every count has its denominator. Comparisons across years or institutions
   show coverage (theses found against DBH graduates) next to them. The last
   year is marked incomplete. "Ukjent program" is shown, never dropped. No
   rankings of institutions.
4. The whole state is in the URL; each thesis has a permalink
   (`?id=<nva id>`).
5. Export of the selection, with a manifest and R code that rebuilds it.
6. Works on a phone, by keyboard and with screen readers: WCAG 2.1 AA.
7. The data version (harvest date) is shown on Om dataene, in the "Siter"
   box with the citation and in every export (not in the header: user,
   2026-12-14).
8. No per-student pages, no league tables, no similarity checks between
   students.

## Layout

```
data-raw/browser_data.R      R: data/ → app/browser/public/data/ (#42)
app/browser/
  README.md                  how it is built, run, updated and published
  package.json  vite.config.js  svelte.config.js  index.html
  scripts/embed.mjs          node: embeddings, neighbours, map, clusters (#51)
  scripts/smoke.mjs          the smoke test: main flows + axe in a real browser (#57)
  public/data/               built files, committed (they are derived from
                             data/nva_masters.RDS, which is in git too)
  src/
    main.js  App.svelte  app.css
    data/     load.js (fetch + cache by version), url.js (state ⇄ URL),
              filters.js, stats.js, i18n.js (nb strings)
    search/   worker.js, client.svelte.js (main thread <-> worker), text.js
              (tokenise, fold, stem), query.js (parse), index.js (inverted
              index), forms.js (word forms), rank.js (match, BM25), snippet.js
    lenses/   Front.svelte, List.svelte, Thesis.svelte, Trends.svelte,
              Map.svelte, Compare.svelte, Screening.svelte, About.svelte,
              Help.svelte
    lib/      small shared components (Header, Workspace, FilterPanel, CheckList, …)
    download/ bundle.js (ZIP), csv.js, columns.js, refs.js (RIS, BibTeX),
              manifest.js, rebuild.js (the rebuild.R template), save.js
    meaning/  meaning search: rank.js, client.svelte.js, worker.js
    map/      helpers of the Map lens
```

Plain, commented code. A comment at the top of each file says what it does.
Tests (vitest) sit next to the code as `*.test.js` and cover the logic
(search, query parsing, filters, URL state, stats, export), not the looks.

## Data files (`app/browser/public/data/`, written by `data-raw/browser_data.R`)

Parquet with zstd, read in the browser with hyparquet (as in the emneplan
browser); `meta.json` is plain JSON.

| File | One row per | Columns | Loaded |
|---|---|---|---|
| `meta.json` | – | version (harvest date + short hash of the data), built, n_theses, years, last_year_incomplete, institutions (code, label, name), programmes, signals (code, label), citation | first |
| `theses.parquet` | thesis | id, institution, year, programme (`"unknown"` for NA), title, title_alt, language (nob/nno/eng/other), authors (`"||"`-joined), n_authors, supervisors (`"||"`), department, keywords (`"||"`, without subject and course codes), url, handle, course, signals (from `evidence`), has_abstract, embargo (date from an embargo notice, which is not shown as an abstract) | first |
| `texts.parquet` | thesis | id, abstract, abstract_alt | in the background |
| `coverage.parquet` | institution × year | from `data/nva_coverage.csv` | with About/Trends |
| `map.parquet` | thesis | id, x, y, cluster (-1 = no abstract, placed by title) | Map lens (#51, #52) |
| `clusters.json` | cluster | id, words (top distinctive), size | Map lens (#51) |
| `neighbours.bin` + `neighbours.json` | thesis | 10 neighbours per thesis in `theses.parquet` order: Uint16 row numbers, then Uint8 scores (cosine × 255, in the language-centred space); layout in the json. Not a parquet file: 200 kB instead of several MB | thesis page (#53) |
| `vectors.bin` + `vectors.json` | thesis | raw (not language-centred) int8 vectors, ids hash, model name, scale | meaning search only (#53) |

The map, clusters and neighbours use vectors **centred by language** (each
language group's mean subtracted, the global mean added back), because the
model put the English theses on an island. `vectors.bin` keeps the raw
vectors so that a query embedded in the browser matches them directly. Only
theses with an abstract shape the map and clusters; the ones without are
placed by their 5 nearest neighbours with an abstract (cluster -1).

`data-raw/browser_data.R` follows the project's R style (plain tidyverse,
short commented functions) and is run after `data-raw/nva_masters.R`.

## Search (#44)

- **Fields and weights:** title 3, title_alt 2, keywords 2, abstract 1,
  abstract_alt 1.
- **Tokens:** lower case, letters and digits (æøå kept), Snowball Norwegian
  stem for matching inflections (bokmål; check the nynorsk forms -inga,
  -ane, -ar in tests). Without Snowball's last step, which cuts derivational
  endings and would make *kunstig* a form of *kunst*, *faglig* of *fag*
  (#44). Hyphens split words (*LK20-fag* is found by `LK20`).
- **Query syntax** (as close to the emneplan browser as makes sense):
  words AND by default, `OR`, `-word`, `"phrase"`, `word*`. Help text under
  the box.
- **Word forms panel:** for each term, the corpus word forms it matches, in
  two groups: inflections (same stem) and compounds (forms that contain the
  term, or its stem if that has 5 letters or more, for terms of 5 letters
  or more; they count 0.7 in the ranking). Each group shows counts, and each
  form can be unticked; the unticked forms go in the URL. A thesis matches a
  term if it contains any ticked form.
- **Ranking:** BM25 over the ticked forms, with field weights. Ties broken by
  year (newest first). The sort can be changed to year or title.
- **Snippets:** the best sentence or two from the abstract, with hits marked.
- Runs in a web worker; the index is built from `texts.parquet` on load
  (show "Bygger søkeindeks …" until it's ready; titles can be searched first).
- **Meaning search** (#53) is a switch, "Ord | Betydning". The text is
  embedded in the browser (the model is downloaded once, about 135 MB, after
  asking) and compared with the raw vectors. **The hits are the top N (50, 100
  or 200) among the theses under the filters**, so every lens works as usual;
  facet counts follow the same rule as in word search (under all *other*
  filters). Trends shows counts only in this mode. The scores are cosines,
  shown as similarity, not relevance.

## Lenses

- **Front (bare URL):** a big search box ("Hva skriver lærerstudentene
  om?"), one honest sentence about the data (N theses, years, institutions,
  "omtrent X % av kandidatene", link to About), example searches, a random
  thesis, a small map, and the voices wall (#56).
- **Workspace** (around every view): the search, the word forms and the
  filters in a panel at the side (on a phone: search on top, filters in a
  bottom sheet); tabs Liste, Trender, Kart, Sammenlign, Sjekk søket; the counts
  line "N av M oppgaver", the filters in use and "Last ned utvalget".
- **List (Liste):** cards (title, authors, institution, programme, year,
  snippet, supervisors) and sort.
- **Thesis (`?id=`):** everything about one thesis, both abstracts, links,
  signals in plain words, "more like this" (#53), permalink, "Siter",
  "Feil klassifisering?".
- **Trends:** the share of the selection per year (matching / all theses in
  the same filters), lines by programme or institution (at most 8), coverage
  bars below, last year marked incomplete. Clicking sets the filter and
  opens the List. A second mode, **Begrepslister** (#55), lives inside Trends:
  a heatmap of a term list (LK20 terms, or the visitor's own YAML list) by year
  or institution, with counts and denominators; the counts are word matches,
  not coding.
- **Map:** every thesis as a dot (canvas), coloured by cluster, programme,
  year or institution. The selection is lit up and the rest greyed. Hover
  shows the title, click opens the thesis, and a lasso sets the selection
  (the polygon goes in the URL). Cluster words sit at the centroids. Play the
  years.
- **Compare:** the selection A against B (B = the rest, or a second search):
  counts by year and programme, and distinctive words (a G-test on the number of theses with the word, with the denominators shown; description, not a finding).
- **Screening:** a seeded random sample of N hits (seed in the URL), tagged
  i/e/m (inkluder/ekskluder/kanskje) with the keyboard, giving the precision
  with a confidence interval; tags kept in localStorage, CSV export.
- **Help (Hjelp, #58):** a plain-Norwegian guide inside the app: what the
  site holds and lacks, search, word forms, Ord vs Betydning and the download,
  the lenses, export and `rebuild.R`, Sjekk søket, Begrepslister, the map's
  automatic clusters, how to cite, how to report an error. Reachable from the
  header and from "Søketips".
- **About:** what the data are, how they were found (signals), coverage per
  institution and year as a chart, what is missing, how to cite, the data
  version, a link to `methods.qmd` on GitHub.

## Export (#49)

A ZIP with `masteroppgaver.csv` (UTF-8 with BOM) or `.parquet`, `manifest.json`
(query, filters, ticked/unticked forms, data version, link to the view,
time), `variabler.csv` (column descriptions), and `rebuild.R`. `rebuild.R`
reads `data/nva_masters.RDS` from GitHub and keeps the exported ids; it also
contains the filters as a commented dplyr pipeline. Also RIS and BibTeX for
reference managers, and a QDA export (one .txt per thesis plus a
classification sheet).

## Design language

The palette and tokens are in `src/app.css`, with the light and the dark
theme side by side ("A friendlier look" above: board, chalk, ink). The theme
is `data-theme` on `<html>` (`lib/theme.svelte.js`). The i18n pattern and the
accessibility rules come from the emneplan browser (focus rings, a skip
link, 4.5:1 for text, 3:1 in graphics and edges of form fields, native
dialogs, a live counts line). Charts are hand-built SVG; the map uses canvas
and reads the theme from `theme.dark` (its colours are in `map/colours.js`,
checked against `--bg`). Calm and readable: generous line height for
abstracts, and no dashboard clutter.

## Tests and smoke test

`npm test` (vitest) tests logic. `npm run smoke` (#57) builds or reuses
`dist/`, opens it in a real Chromium, walks the main flows (search, word
forms, filters, thesis and Esc, Trends, Map, Compare, Sjekk søket, About, Hjelp,
export) and runs axe-core on every lens in the light and the dark theme. Both
must be green before a commit that touches the app.

## Working rules for helpers

- One chainlink issue at a time, on the branch `browser-v2`. Read this file
  and the issue. Run `npm test` (and the R tests if R changed) before
  committing. One commit per issue, with a message that names the issue.
- R changes follow `CLAUDE.md` (the pipeline rules, decision log in
  `methods.qmd`).
- Don't deploy, push, or install anything outside `app/browser/node_modules`.
  `npm run deploy` (gh-pages) publishes publicly and is run only by the owner.
- Report what you did, what you left out, and anything the user must decide.

## Open questions for the user

1. **Embargo notices in the dataset (chainlink #61).** The browser treats an
   embargo notice as "no abstract" and keeps the date. The dataset still holds
   the notice as the abstract. Should `data/nva_masters.RDS` change too?
2. **Supervisors before going public.** They are shown by name and can be
   filtered on ("OK while testing; revisit before going public"). Keep,
   remove, or show only for theses already public in NVA?
3. **English-language clustering is only partly fixed.** Language centring
   reduces the English island, but the clusters still partly follow language.
   Options: a separate map, a model tuned for it, or accept and say so.
4. **Word and meaning search together.** Today they are two modes. A hybrid
   (words first, meaning to re-rank or to add) is possible but not built.
5. **Links to the course plans (#59).** Linking theses to the course-plan
   browser is not done.
6. **Phase-two theme vocabulary (#60).** The map's clusters are only what the
   data suggest. A principled theme vocabulary belongs to the human-coded
   phase.
7. **Publishing.** The one-time GitHub Pages steps and `npm run deploy` are in
   `app/browser/README.md`; the owner decides when.
