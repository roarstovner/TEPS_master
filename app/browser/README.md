# Theses browser (app/browser)

A static web app for searching and exploring the ~7 000 master's theses in
`data/nva_masters.RDS`. Svelte 5 + Vite; it runs in the browser from files, so
it is hosted on GitHub Pages without a server. The interface is in Norwegian
bokmål. The design as built is `../DESIGN.md`; how the dataset itself is made
is in `../../methods.qmd`.

Two words are used throughout. The **selection** is the search plus the
filters; it is the whole state of the app and lives in the URL. A **lens** is
a page: Front, List (Liste), Trends, Map, Compare, Screening (Sjekk søket), About
(Om dataene) and Help (Hjelp). Switching lens keeps the selection. List,
Trends, Map, Compare and Screening are the **views** of the selection: they
are shown in the workspace (`lib/Workspace.svelte`), with the search and the
filters in a panel at the side whichever view is open, a tab for each view,
and one shared line with the count, the filters in use and "Last ned
utvalget". The header links to Forside, Søk (the workspace, at the view seen
last), Om dataene and Hjelp. The project's own words (programme, signal,
`"unknown"`) are in the root `README.md`.

## Run

```sh
cd app/browser
npm install      # once; installs only into app/browser/node_modules
npm run dev      # development server
npm test         # vitest: the logic (search, URL, filters, stats, export ...)
npm run smoke    # walk the main flows in a real browser and run axe (see "Accessibility and performance")
npm run build    # static site in dist/ (relative paths: works under /TEPS_master/)
npm run preview  # serve dist/ to check the build
```

Needs Node 22.12 or later. Run `npm test` and `npm run smoke` after every
change.

## Update after a new harvest

The whole yearly procedure is in the main `README.md`, "Yearly update"; this is its
last part.

In order, from the project root unless noted:

1. `Rscript data-raw/nva_masters.R` harvests and classifies; writes `data/`.
   Follow `CLAUDE.md` if a rule changed.
2. `Rscript data-raw/browser_data.R` turns `data/` into `app/browser/public/data/`
   (`meta.json`, `theses.parquet`, `texts.parquet`, `coverage.parquet`).
3. `cd app/browser`, then `npm run embed`: vectors, neighbours, map and
   clusters (see "Meaning search and embeddings"). First run about 15 minutes;
   later runs embed only new or changed theses and take about a minute.
4. `npm test`.
5. `npm run smoke`.
6. `npm run build`.
7. Look at it: `npm run preview`. Check the front page numbers, the map, one
   search, the data version on Om dataene.
8. Commit `public/data/` (it is committed, see "Data files").
9. `npm run deploy` publishes it (next section). Only the owner does this.

The app reads `meta.json` first; its `version` keys the browser cache, so
visitors get the new data at once.

## Publishing (GitHub Pages)

The repository is public, so **`npm run deploy` publishes to the world**.
Nothing here runs it by itself.

`npm run deploy` first runs `predeploy` (`npm test && npm run build`), then
`gh-pages -d dist --nojekyll`: it pushes the contents of `dist/` as a commit
on the `gh-pages` branch of `origin` (the branch is made if it is missing),
with an empty `.nojekyll` file so that GitHub serves files that start with `_`.
It needs push rights to the repository. A small plugin in `vite.config.js`
leaves the unused 27 MB `asyncify` wasm out of `dist/` (24 MB in all, well
under GitHub Pages' 1 GB limit).

One-time steps on GitHub, by the owner:

1. Push `main` (and the `browser-v2` work merged into it). `rebuild.R` in
   every export downloads `data/nva_masters.RDS` from the `main` branch on
   GitHub (`src/download/rebuild.js`), so it works only once `main` holds the
   data.
2. Run `npm run deploy` once, so the `gh-pages` branch exists.
3. In the repository: Settings, Pages, Build and deployment, Source: *Deploy
   from a branch*, Branch: `gh-pages`, folder `/ (root)`, Save.
4. The site is then at <https://roarstovner.github.io/TEPS_master/> (after a
   minute or two).

Each later `npm run deploy` replaces the published site.

## Where the data come from

`public/data/` is committed. The files are made by `data-raw/browser_data.R`
(helpers in `R/browser_data.R`) and `scripts/embed.mjs`:

| File | One row per | Made by | Loaded |
|---|---|---|---|
| `meta.json` | - | browser_data.R: `version` (harvest date + short hash of the data), years, institutions, programmes, signals, citation | first |
| `theses.parquet` | thesis | browser_data.R: id, institution, year, programme (`"unknown"` for NA), title, title_alt, language, authors, supervisors, department, keywords, url, handle, course, signals, has_abstract, embargo, has_pdf | first |
| `texts.parquet` | thesis | browser_data.R: id, abstract, abstract_alt | in the background |
| `coverage.parquet` | institution x year | browser_data.R, from `data/nva_coverage.csv` | About, Trends |
| `map.parquet`, `clusters.json` | thesis; cluster | embed.mjs: x, y (0-1), cluster (-1 = no abstract); cluster words and sizes | Map |
| `neighbours.bin`, `.json` | thesis | embed.mjs: 10 neighbours each (Uint16 rows, then Uint8 scores) | thesis page |
| `vectors.bin`, `.json` | thesis | embed.mjs: raw int8 vectors, model name, scale | meaning search |

Parquet is zstd, read with hyparquet. The seeded map and clusters give the same
result for the same data. The cluster words are automatic (distinctive words,
no generated text). Tests of the embedding helpers: `scripts/embed-helpers.test.js`.
`browser_data.R` shows keywords without subject and course codes; see
`methods.qmd`. `embargo` is the date NVA says an embargoed abstract will be
published, from the dataset.

## Folders

```
src/main.js, App.svelte, app.css   entry, shell (skip link, header, live region), styles
src/data/    i18n.js (all UI text), load.js (fetch, cache, parquet),
             data.svelte.js (what is loaded), state.svelte.js (selection, lens),
             url.js (state <-> URL), filters.js, stats.js, cite.js, ...
src/meaning/ meaning search (below): rank.js (pure, tested), client.svelte.js,
             worker.js (the model; the only place that imports transformers.js)
src/search/  the search (below): stopwords.js, compare.js (typical words), text.js, query.js, index.js, forms.js,
             rank.js, snippet.js (pure, tested in node), worker.js (holds the
             index), client.svelte.js (talks to the worker)
src/lenses/  one file per lens (Front, List, Thesis, Trends, Map, Compare,
             Screening, About, Help); index.js lists them
src/map/     pure helpers of the Map lens: geometry.js (lasso), colours.js,
             labels.js, grid.js (picking), bins.js (colour groups, draw order)
src/lib/     small shared components (Header, ThemeSwitch, Workspace, SearchBox, WordForms, Marked, ...)
             and theme.svelte.js (light or dark), media.svelte.js (wide or narrow)
src/download/ the export (bundle.js, csv.js, refs.js, rebuild.js, ...)
scripts/     embed.mjs (+ embed-helpers.mjs), smoke.mjs
public/      data/ (above) and termlists/ (LK20_terms.yml, a small example)
dist/        the built site (git-ignored)
```

## Conventions

- **One state, in the URL.** The selection (`q`, `filters`, unticked word
  forms `off`, `sort`), the lens and the open thesis live in `app`
  (`state.svelte.js`). `url.js` converts them to and from the query string
  (keys below). Any key it does not know is a filter
  (`inst=ntnu&inst=hvl`). A new filter needs no change in `url.js`: put a list
  of strings in `app.selection.filters.<key>`. Changing lens or opening a
  thesis adds a history entry; typing replaces. Never keep view state
  elsewhere unless it should not survive a reload.
- **Font:** Lexend, from the npm package `@fontsource-variable/lexend`,
  imported in `src/main.js` and served from the site (no font CDN); the
  token is `--font` in `app.css`.
- **Colours only from the tokens** at the top of `app.css` (light and dark
  side by side); the theme is `data-theme` on `<html>`, set by `index.html`
  before the page is drawn and kept by `lib/theme.svelte.js` (the header's
  Lys | Mørk, else the system setting). A canvas cannot read the tokens:
  use `theme.dark` and `map/colours.js`, whose `BACKGROUND` is `--bg`.
- **All text through `t('key')`** from `data/i18n.js` (Norwegian bokmål now;
  English can be added as a second language in that file).
- **Lenses** are `src/lenses/<Name>.svelte`. Register one in
  `src/lenses/index.js` and add its id to `LENSES` in `data/url.js`. Links to
  lenses are real `<a href>`s (use `hrefFor`), with a click handler.
- **Loading:** `data.status` is meta, theses, texts, done or error.
  `data.texts` is `null` until the abstracts are loaded in the background;
  code that uses it must cope with that.
- **Tests** sit next to the code as `*.test.js` and test logic, not looks.
- **Comments:** every file starts with a comment saying what it does; short
  functions with a comment on why.

URL keys (`data/url.js` has the full comments; only values that differ from
the defaults are written):

| Key | Meaning |
|---|---|
| `lens` | `list`, `trends`, `map`, `compare`, `screening`, `about`, `help` (none = Front) |
| `id` | opens one thesis (its permalink) |
| `q`, `sort` | the search; `sort=year\|title` (default relevance) |
| `mode=meaning`, `n=50\|200` | meaning search and how many most similar (default 100) |
| `off=term:form` | an unticked word form, repeated |
| `split=prog\|inst`, `measure=count` | Trends |
| `terms=lk20\|eks\|own`, `termsby=inst` | Trends, term lists |
| `colour=prog\|year\|inst` | Map colouring |
| `seed`, `sample=20\|50\|100` | Screening |
| `b=own\|all`, `b_q`, `b_<filter>` | Compare: group B and its own search and filters |
| any other key | a filter: `y`, `inst`, `prog`, `lang`, `authors2`, `abstract`, `signal`, `sup`, `cluster`, `lasso` (see next section) |

## Filters, list and thesis page

Filters (`data/filters.js`, panel in `lib/FilterPanel.svelte`) are keys in
`selection.filters`, so they are in the URL: `y=2022-2025` (`2023-` and
`-2024` leave one end open), `inst=ntnu`, `prog=MGLU 5-10` (`unknown` = Ukjent
program), `lang=nob|nno|eng|other`, `authors2=1`, `abstract=1`,
`signal=exam` (a thesis's `course+exam` counts for both), `sup=<name>`.
Several values of one key are OR, different keys AND. Each value's count is
the number of search hits that would remain given the *other* filters
(`facetCounts`, one pass). For later lenses:

- `view.hits`: the current hits (search and filters), in the chosen order.
- `view.ranked`: the search hits before filters; `view.facets`: the counts.
- `view.universe` = `filterTheses(data.theses, selection.filters)`: all
  theses under the filters without the search (the denominator for trends).
- `setFilter`, `toggleFilter`, `clearFilters`, `searchFor`, `filterSupervisor`
  in `state.svelte.js` change the selection.

The List shows 50 cards and "Vis flere" (`ui.shown`). Keyboard on the list:
`/` focuses the search box, `j`/`k` move between cards, Enter opens, and
on the thesis page Esc goes back (the scroll position is restored). The thesis
page (`lenses/Thesis.svelte`) works as a permalink; the citation is made by
`data/cite.js`. The search box, the word forms and the filters are not
the List's but the workspace's (`lib/Workspace.svelte`), so they stay when
the view changes: on wide screens (`lib/media.svelte.js`) a panel at the
side, on phones the search on top and the filters in a dialog. The word
forms are folded under "Ordformer" with the number of forms (and how many
are unticked).

## Search

The search box (Front and the workspace) sets `app.selection.q`. Syntax (help under
the box, `query.js`): words are ANDed; `motivasjon OR mestring` (OR binds
tighter than AND); `-barnehage` or `NOT barnehage`; `"tilpasset opplæring"`
(also «…»), an exact phrase; `"lesing"`, only that word; `digital*`, words
that begin with it. Odd input never fails: an unclosed quote runs to the end,
a stray OR is ignored, each with a warning under the box.

- **Words** (`text.js`): letters and digits, lower case, NFC. Hyphens split
  words, so *LK20-fag* is found by `LK20`; a query word with a hyphen is a
  phrase of its parts.
- **Word forms** (`forms.js`): the index is over the forms as written. A word
  matches its *inflections*, the forms with the same stem (Snowball
  Norwegian from `@orama/stemmers`, without Snowball's last step, which would
  make *kunstig* a form of *kunst*; plus *lærere*, *lærerne* for *lærer*), and,
  for words of 5 letters or more, its *compounds*, the forms that contain the
  word (or its stem, if that has 5 letters or more). `word*`: the forms that
  begin with it, and compounds that contain it. The word-forms panel
  (`lib/WordForms.svelte`) lists both groups with the number of theses; an
  unticked form goes in the URL as `off=term:form` and no longer matches.
  The counts are over all theses (not the filters).
- **Ranking** (`rank.js`): BM25 (k1 1.2, b 0.75) in each field, added with
  the weights title 3, title_alt 2, keywords 2, abstracts 1; compounds count
  0.7. Ties: newest first. Empty query: all theses, newest first. The sort
  (`sort=year|title`) is applied on the main thread (`state.svelte.js`).
- **Worker** (`worker.js`, `client.svelte.js`): builds the index from the
  titles and keywords at once and again with the abstracts (0.8 s, ~40 MB;
  until then the box says "Bygger søkeindeks …"). Each query returns the
  full ranked list: `{ hits` (Int32Array of positions in `data.theses`, best
  first)`, scores, terms` (per term: key, kind, words, negated, number of
  theses, and the groups of forms with counts and ticks)`, warnings, ms }`.
  Only the latest answer is applied. `view.result` holds it, `view.hits`
  turns it into thesis objects in the chosen order: **filters (#45) go
  there**, on the full list after the search, so the ranking is kept.
- **Highlighting** (`snippet.js`): `view.marker` (from the result's terms);
  `highlight(title, marker)` and `snippet(abstract, abstract_alt, marker)`
  give segments `[{ text, hit }]` that `lib/Marked.svelte` renders as text
  and `<mark>` (never as HTML). The snippet is the best one or two sentences
  (most terms hit, then the earliest), from the other abstract when that
  one hits more terms.
- **Speed** (`realdata.test.js` on the real data): typical queries take
  0.1–4 ms in the worker; the target is under 100 ms per keystroke.

## About and Trends

- **Coverage** (`coverage.parquet`, one row per institution and year) is
  loaded lazily: a lens calls `ensureCoverage()` (`data.svelte.js`) and reads
  `data.coverage` (`null` until loaded; rows `{ institution, year, theses,
  authors, graduates }`). Coverage = authors found / DBH graduates; it can
  exceed 100 %.
- **`data/stats.js`** (pure, tested): `trend({ hits, universe, years, split,
  programmeCodes, instCodes })` gives per year `{ n, d, share, small }` (hits,
  denominator, share, `d < SMALL_N` = 30), `pickInstitutions` (the 8 lines),
  `coverageByYear`, `coverageTable`, `signalCounts`, `fillRates`,
  `unknownProgramme`.
- **URL:** `split=prog|inst` and `measure=count` (only written on the Trends
  lens, as are `terms=` and `termsby=`, see Term lists; `app.split`, `app.measure`). Without a search Trends always shows
  counts. Clicking a point calls `showList(patch, keep)` (`state.svelte.js`),
  which shows the List with a year (and the line's institution or programme)
  added to the filters; `listState` is the same as a link target.

## Map

`lenses/Map.svelte` draws all theses on one canvas (HiDPI, drawn by hand).
The data (`map.parquet`, `clusters.json`) are loaded lazily by
`ensureMap()` in `data.svelte.js`: the Map lens calls it, and `App.svelte`
calls it when the URL has a `cluster` or `lasso` filter. It gives every thesis
object `x`, `y` (0-1), `cluster` (-1 = no abstract) and `row`, and sets
`data.map` (typed arrays in the order of `data.theses`, plus `clusters`).
`view.hits` reads `data.map`, so the selection is computed again when the map
has arrived.

- **Selection on the map:** `view.hits` in colour, the rest faded grey;
  theses without an abstract are hollow (placed by their title). The line
  "N av M oppgaver i utvalget" is also read out by the live region.
- **Colour by** (`colour=prog|year|inst`, default cluster; only written on the
  Map lens): `map/bins.js` makes one bin per cluster, programme, year or
  institution; `map/colours.js` makes the colours for the light and dark theme
  (clusters vary in lightness as well as hue; years are a sequential ramp).
- **Speed:** all per-frame work uses typed arrays that are rebuilt only when the
  selection, colouring or year changes (`orderPoints` sorts the dots into one
  group per style, drawn as one path each). The camera eases towards a target
  (no easing with `prefers-reduced-motion`). Picking under the mouse uses a
  64x64 grid (`map/grid.js`).
- **Labels:** the 2 (3 when zoomed in) most distinctive words of a cluster at
  its centre, largest clusters first, hidden when they would overlap one
  already shown (`map/labels.js`); more fit as you zoom in. The page says that
  clusters and words are automatic.
- **Without a mouse:** the cluster list (buttons with `aria-pressed`) sets
  `cluster=` and is the keyboard and screen-reader way in; arrow keys pan the
  map, `+` `-` zoom, `0` resets. Touch: drag, pinch, and a tap shows the title
  with an "Åpne oppgaven" button.
- **Filters** (like all others, in `selection.filters`): `cluster=<n>` (repeat
  for several; `-1` = no abstract) and `lasso=<text>`. The lasso is a polygon in
  map coordinates, thinned to at most 40 points and written with 4 characters
  per point (`map/geometry.js`: `encodeLasso`, `decodeLasso`,
  `pointInPolygon`); a damaged text is ignored. Chips "Klynge: ..." and
  "Område på kartet" remove them, in every lens.
- **Spill av årene:** shows theses up to and including a year, stepping
  once a second with a pause button and a slider; with reduced motion there is
  no autoplay, only the slider and the arrow buttons. Not in the URL.

## Meaning search and embeddings (#53)

- **Lignende oppgaver** (thesis page): the 10 nearest theses from
  `neighbours.bin` (200 kB, loaded by `ensureNeighbours()` when a thesis
  opens; `data.neighbours`). The scores are from the language-centred space
  and are not shown. A thesis without an abstract says its neighbours rest on
  the title only.
- **Søk på betydning** (`mode=meaning`, switch "Ord | Betydning" in
  `lib/SearchBox.svelte`; `app.selection.mode`, `setMode()`). The text (up to
  2 000 characters, in `q`; a long text makes a URL of up to about 6 000
  characters) is embedded in the browser with the same model as the theses
  (`query: ` prefix) and compared with `vectors.bin` (int8 x scale; the raw,
  not language-centred, vectors).
- **Workers:** keyword search keeps its own worker (`search/worker.js`); the
  model has `meaning/worker.js`. `@huggingface/transformers` is imported only
  there, with a dynamic `import()`, so it is a separate chunk (546 kB) that is
  fetched only when meaning search is switched on. The ONNX runtime's wasm
  (14 MB) is served from this site (`?url` imports in the worker), not from a
  CDN. transformers.js also refers to an unused 27 MB `asyncify` wasm; a
  small plugin in `vite.config.js` leaves it out of `dist/` (dist is 24 MB,
  not 49 MB).
- **Download:** the first time, the box shows what happens and asks (model
  118 MB + tokenizer 17 MB = about 135 MB, from Hugging Face, plus the 14 MB
  wasm from this site). The browser keeps it (Cache API; a flag in
  `localStorage` says "downloaded", so the visitor is not asked again). Start
  from cache about 1 s; the first time 15 s on a fast line.
- **Ranking:** `meaning/rank.js`: `scoreAll` (int8 dot products, 7 000 x 384
  in about 5 ms) gives the cosine to every thesis, `meaning.scores`. The
  filters come first, then the cut: the hits are the N (50, 100 or 200; `n=`)
  most similar among the theses *under the filters* (`meaningTop` in
  `data/filters.js`), in similarity order, so every lens works as usual. The
  facet counts follow the usual rule, "under all other filters, not its own":
  for each dimension `meaningFacets` takes the top N under all filters except
  that dimension's and counts its values (the scores are computed once per
  query, so this is a sort per dimension). The Map's cluster list does the
  same for the cluster filter (`view.hitsWithout('cluster')`). The counts line
  says "De 100 mest like blant N oppgaver" (N = theses under the filters). The
  keyword worker gets an empty query. The search runs 0.5 s after the last
  keystroke.
- **List:** no word-forms panel, no highlight; each card has a small bar and
  the cosine ("likhet 0,87") with a tooltip saying it is similarity, not
  relevance. The bar compares the hits with each other (the model's cosines
  are crowded between 0.7 and 0.9).
- **Trends** in meaning mode shows counts only (the share of a fixed-size
  top-N selection says nothing), with a note.
- **Map:** the hits are lit as usual; "Din tekst" is marked at the weighted
  mean position of its 5 most similar theses with an abstract
  (`markerPosition`) and the map centres on it.
- **Quality:** a short query is only as good as the small model. For
  "elever som ikke vil gå på skolen" two of the top 8 are skolevegring
  theses (and 8 more in the top 330); a query with the right word
  ("skolevegring") puts them on top. Say so when presenting it.

### Embeddings, the model and the neighbours (`scripts/embed.mjs`)

- **Model:** `Xenova/multilingual-e5-small` (q8, 384 numbers per thesis; handles
  bokmål, nynorsk and English), downloaded once from Hugging Face and cached in
  `scripts/.cache/` (git-ignored). It runs the same way in the browser for a
  query (`query: ` prefix; theses use `passage: `).
- **Text per thesis:** title, then the abstract (else the other-language
  abstract, else the other-language title), then the keywords; cut at 512
  tokens.
- **Centring:** the model puts texts of one language together, so English
  theses formed an island apart from Norwegian ones on the same topic. For the
  map, clusters and neighbours each language group (Norwegian = nob + nno, eng,
  other) has its mean vector subtracted and the global mean added back.
  `vectors.bin` keeps the raw vectors so that a query embedded in the browser
  matches them directly. `EMBED_CENTRE=off` turns centring off (to compare).
- **Neighbours:** the 10 most similar theses per thesis, in the centred space
  (`neighbours.bin`).
- **Map and clusters:** only theses with an abstract shape them. The 2D map is a
  seeded UMAP; the clusters are k-means (38, seeded) on a 10-dimensional UMAP of
  the same vectors, so they look like regions on the map. A thesis with only a
  title (466 in the data of 2026-12-09) is placed at the weighted mean position of its 5 nearest
  theses with an abstract and gets cluster -1 (drawn hollow). Cluster words:
  class-based TF-IDF on word stems, shown as the most frequent real word of each
  stem, with the stop words of `search/stopwords.js`.

## Term lists, "Begrepslister" (#55)

A mode of the Trends lens (switch "Visning: Søk | Begrepslister"; URL
`lens=trends&terms=lk20|eks|own`, and `termsby=inst` for institutions as
columns, years being the default). `lib/TermLists.svelte` shows a heatmap, a real
table: one row per term (grouped by `category`), one column per year or
institution (alphabetical, never ranked), plus "Alle". A cell is the share of
`view.universe` (theses under the filters; the search box is not used) whose
title, keywords or abstracts match the term, with count and denominator in the
tooltip and the label; "Vis som tabell med tall" prints `n / d`. Denominators
under 30 are hatched, the last year has a dashed edge, a row under the columns
gives the coverage (per year, or per institution over the years in the filter).
A cell opens the List with the term's query as the search and the year or
institution added to the filters; the term name opens it for all columns.
"Last ned tabellen (CSV)" writes one row per term and column (query, n, d,
share; BOM). The counts are word matches, not coding; the page says so.

- **Format** (`data/termlists.js`, pure, tested): the YAML of the course-plan
  browser (`emneplan_LK20/LK20_terms.yaml`): `terms` with `id`, `label`,
  `query` (this app's search syntax) or `variants`/`nynorsk`/`english` joined
  by OR, optional `category` named in `categories`. Other fields are kept and
  ignored; a term with only `regex` cannot be run (no regular expressions
  here) and is marked. `public/termlists/LK20_terms.yml` is the LK20 list with a
  `query:` added to each term; `tverrfaglige_temaer.yml` is a small example.
- **Running:** the worker gets all queries in one `findmany` message
  (`findMany` in `search/client.svelte.js`); 16 terms on 6 986 theses take about
  25 ms. Run again only when the list changes, not when filters do (the matrix
  is counted on the main thread from the positions).
- **Storage:** a pasted or opened list is parsed (the `yaml` package is a
  separate chunk, read only then), then kept as text in `localStorage`
  (`teps-termlist`) and used as `terms=own`; the URL never holds the list.

## Export, "Last ned utvalget" (#49)

A button above every view of the selection (`lib/DownloadButton.svelte`, in the workspace)
sets `ui.download`, which opens the native dialog in
`lib/DownloadDialog.svelte` (mounted once in `App.svelte`). The dialog shows
how many theses go in (`view.hits`, in the order on screen; in meaning mode
the N most similar) and the format: **Tabell (CSV, UTF-8 with BOM)**,
**Parquet**, **RIS**, **BibTeX**, **QDA**. If the abstracts are still loading
the click waits for them and says so.

Every download is one ZIP, `masteroppgaver_<date>_<n>.zip`, made in
`download/bundle.js`; fflate and hyparquet-writer are imported only then (own
chunks of 9 and 59 kB, not in the main bundle):

- the data file: `masteroppgaver.csv` / `.parquet` / `.ris` / `.bib`, or
  `tekster/<institusjon>_<år>_<id>.txt` (one per thesis) with
  `klassifisering.csv` for QDA programs;
- `manifest.json` (query, `mode` ord/betydning, filters, unticked word forms,
  sort, `n_theses`, `data_version`, `url` of the view, `created`, app name),
  `variabler.csv` (every column with a Norwegian description), `ider.csv`
  (the ids in order), `rebuild.R` and `LESMEG.txt` (the files, the citation
  from `meta.citation`, the link).

Columns are those of `theses.parquet` plus `abstract`, `abstract_alt`,
`rank` and, with a search, `score` (word search) or `similarity` (meaning
search); several values are joined with "; ". `rebuild.R` is plain tidyverse:
it reads `ider.csv`, takes `data/nva_masters.RDS` from GitHub (or a path given
as argument), keeps those ids in the exported order and warns if some are
missing (another data version). The filters are also written as a commented
dplyr pipeline; the text search is the browser's, so only the id list
reproduces the selection exactly.

Files: `download/csv.js` (CSV + reader), `columns.js` (columns and rows),
`refs.js` (RIS, BibTeX; names are read by `data/names.js`, shared with the
citation: a comma means "Etternavn, Fornavn", otherwise the last word, with
particles such as "van der", is the surname), `manifest.js`, `rebuild.js`,
`bundle.js`, `save.js` (the formats list and the browser download). The
thesis page has "Last ned referanse (RIS)" and "(BibTeX)" next to "Siter". Tests:
`download/download.test.js`.

## Screening, "Sjekk søket" (#50)

`lenses/Screening.svelte` (logic in `data/screening.js`, tests in
`screening.test.js`) draws a random sample of the current hits (`view.hits`)
to estimate how precise the search is.

- **Sample:** 20, 50 or 100 (`sample=`, default 50) drawn with a seeded
  generator (`seed=`, six digits; a new one is made when the URL has none,
  "Trekk nye oppgaver" makes another; both only written on this lens). The
  ids are sorted before the draw, so the same seed, selection and data
  version give the same sample whatever order the hits are in. Fewer hits
  than N: all are in.
- **Card:** one thesis at a time (title and abstract with the search hits
  marked by `highlight`), a progress list of numbered buttons (tag letter
  shown as text, not only colour). Keys `i` inkluder, `e` ekskluder, `m`
  kanskje (the same key again removes the tag; a tag moves on to the next
  thesis), left and right arrows move; buttons do the same; a note per thesis.
- **Storage:** `localStorage` under `teps-screening:<data version>:<seed>:<selection>`
  (`storeKey`: mode, query, meaning `n`, filters and unticked forms; not the
  sort). "Nullstill" asks first. If storage is blocked the page says so.
- **Result:** counts, precision = inkluder / (inkluder + ekskluder) with the
  95 % Wilson interval (`wilson`), and a sentence to copy ("Presisjon for
  søket «…» med filtrene …: 0,84 (95 % KI 0,71–0,92; n = 50 trukket, 45
  vurdert, frø 1234, dataversjon …)"). "Kanskje" is left out; the page says
  it estimates precision only, not recall.
- **Export:** a CSV (BOM; id, title, institution, year, tag, note, seed,
  query, data_version, in the drawn order) and a ZIP with the same
  manifest/rebuild.R files as the export (`ider.csv` holds the sample).

## Compare, "Sammenlign" (#54)

`lenses/Compare.svelte` (logic in `data/compare.js`, the words in
`search/compare.js`, bars in `lib/PairedBars.svelte`; tests next to them).
A is the current selection (`view.hits`). B is `app.compare`:

- `b=rest` (default, not written): `view.universe` minus A; `b=all`: every
  thesis; `b=own`: its own search and filters. The URL keys of B's own
  selection are A's with the prefix `b_`: `b_q`, `b_y=2025-2025`,
  `b_inst=ntnu`, `b_prog=...` (`url.js`; `filters.js` does the filtering, so a
  new filter key works for B too). B's search is word search only; the
  worker answers a `find` message with the positions of the matches.
- Presets (`presetProgrammes`, `presetYears`) set A's and B's filters
  and keep the search and the other filters; "Første mot siste hele år" uses
  the last year that is complete (`lastFullYear`). "Bytt A og B" works when
  B is own.
- Shown with denominators: shares of each group by year, programme,
  institution (alphabetical, no ranking) and, when the map has loaded, the 8
  automatic clusters whose share differs most.
- **Typical words** (`search/compare.js`, run by the worker on a `compare`
  message, about 30 ms for 7 000 theses): per word (forms with the same stem
  together, most frequent form shown) the number of theses with it in A and
  in B (title, keywords or abstracts). Kept: G2 >= 10.83 (p < 0.001) and df
  >= 5 in the group where the word is over-represented; sorted by G2; top 25
  per group; the ratio of the shares has 0.5 added to the counts. A word links
  to the List (A's search plus the word; for B, B's search or filters plus the
  word). The page says in plain words that this is description, not a finding.
- **Stop words** are in `search/stopwords.js`, shared with `scripts/embed.mjs`
  (cluster words). Rerunning `npm run embed` with the longer list can change
  the cluster words a little.

## Front page (#56)

`lenses/Front.svelte` needs only `meta.json` and `theses.parquet`. Example
searches (chips, each checked to give hits), "Tilfeldig oppgave", short ways
in to Trender, Kart, Sammenlign and Om dataene, and a map picture
(`lib/MapThumb.svelte`: loads the map data only when the picture is near the
screen and the browser idle; canvas, cluster colours, click opens the Map).
"Stemmer fra oppgavene" (`data/voices.js`): titles with a quotation of at
least three words in «…», “…”, „…“ or "…"; 12 are shown at random, "Vis flere
stemmer" adds 12; the page says how many there are (811 in the data of
2026-12-09).

## Help page (#58)

`lenses/Help.svelte` is a plain-Norwegian guide for visitors ("Hjelp" in the
header, and "Mer hjelp" under Søketips). The text is in `data/i18n.js`
(`help.*`); to add a section, add it to `SECTIONS` in the file and its strings
to i18n. It must stay true to the app: change it when a lens changes.

## Accessibility and performance (#57)

WCAG 2.1 AA is the target. Keep the skip link, focus rings, the live region in `App.svelte` (counts are said 0.8 s after they
  stop changing) and 3:1 contrast in graphics (tokens in `app.css`, map
colours in `map/colours.js`, which darken or lighten a colour until it has
3:1). A button's accessible name must contain its visible text (cells of the
heatmap, cluster rows). A new lens: focus moves to its `h2` (in a view of
the selection the `h2` is for screen readers only, as the tab names the view;
a click on a tab leaves the focus on the tab, and the live region says the
view and the count), a thesis moves
it to its title, Esc gives it back to the card; the page title names the
lens. One-key shortcuts (`/ j k`, `i e m`) can be switched off
(`lib/ShortcutsToggle.svelte`). Wide tables scroll inside a focusable
`.scroll` region with a hint on small screens. On touch or under 48 rem,
targets are at least 44 px (end of `app.css`).

### Smoke test, `npm run smoke`

`scripts/smoke.mjs` checks the built site in a real browser. It is not CI: it
needs a Chromium on the machine, looked for in `$CHROME`, then `chromium`,
`chromium-browser`, `google-chrome(-stable)`, `chrome`, `microsoft-edge` on the
PATH, then the usual macOS and Windows places. It uses `dist/` (builds it if
missing, or with `--build`), starts a preview server on a free port and a
headless Chromium with a temporary profile, and removes both at the end.

It walks: Front, search "lesing", untick a word form, filter on an
institution, open a thesis and Esc back (focus must return to the card),
Trends split by programme, Map cluster, Compare preset, Sjekk søket tag,
About, Hjelp (from the header and from Søketips), and a CSV export (the ZIP's file list is checked); no console errors may appear.
Then it runs axe-core (devDependency) on Front, List, Trends, Begrepslister,
Map, Compare, Sjekk søket, About and Hjelp in the light and the dark theme and fails on
serious or critical violations (`--axe-all` also lists the minor ones).
Exit code 0 = green. About 1 minute.

### Speed

Measured with Chrome DevTools throttling (Fast 4G: 9 Mbit/s, 150 ms, CPU 4x,
phone width), first visit with empty caches: first paint 0.9 s, the List shows
results after 1.8 s, the full search index (abstracts) is ready after 7.4 s
(5.6 MB, mostly `texts.parquet`); a cached revisit: first paint 0.6 s, list
2.7 s (parsing, not network), 2 kB transferred. `index.html` preloads
`data/theses.parquet`, which made the List appear 0.5 s sooner.
