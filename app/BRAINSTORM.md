# Brainstorm: a better browser for teacher-education master's theses

Chainlink #38 (under #37). Written before looking at the emneplan browser in
`../TEPS_course_content_harvest/` (#39), so the two can be compared honestly.

## What we have to work with

- 6 986 theses, 2022–2026, 16 institutions, programmes MGLU 1-7 (2 725),
  MGLU 5-10 (2 511), Lektor 8-13 (1 289), unknown (461, mostly 2024).
- Title (English title for 18 %), abstract (94 %, ~2 000 characters each),
  English abstract (49 %), language, authors (18 % have two), NVA link,
  Brage handle, course code (47 %), and the **signals** that found the thesis.
- Already in the harvest cache, but dropped from the output so far:
  **supervisors** (69 %), **department** (97 %, e.g. "Institutt for
  matematikk og naturfag"), **keywords** (20 %), a second description (25 %).
- No full texts (PDFs are out of scope). Everything below works from titles
  and abstracts. Total text is ~18 MB, small enough to search fully in the
  browser.
- Coverage against DBH graduates varies from 14 % to 90 % per institution and
  year, and 2026 is not complete. Any comparison has to show this.

## Two users (and a third who turns up anyway)

1. **The topic seeker:** a teacher, school leader, teacher educator,
   journalist or someone at Udir. *"What do teacher students' theses say about
   reading difficulties / AI / outdoor teaching?"* They don't know the
   words the theses use, they won't read 40 abstracts, and they want to read
   the good ones in full.
2. **The corpus researcher:** *"What do teacher students write about, how do
   they do it, and how has that changed? Do 1-7 and 5-10 differ? Who gets
   studied, teachers or pupils?"* They need counts they can trust, with
   denominators, ways to compare, reproducible selections, and a way to build
   and code a sub-corpus, as in `reports/samisk/`.
3. **The student choosing a thesis topic** (and their supervisor): *"Has this
   been done? Where are the gaps? Who supervises this kind of thing?"*

## One idea that organises everything: a selection, seen through lenses

There is always one **selection**: a search plus filters, encoded in the URL.
Each view is a **lens** on that selection:

| Lens | Shows | Mainly for |
|---|---|---|
| **List** | Thesis cards with highlighted hits and one-line gist | 1, 3 |
| **Map** | Every thesis as a dot in a "topic landscape"; the selection lights up | all |
| **Trends** | Share of theses per year, by programme and institution, with coverage | 2 |
| **Compare** | Selection A vs B (or 1-7 vs 5-10): themes, methods, words | 2 |
| **Evidence grid** | Theme × method, or theme × school level: where the work is, where the gaps are | 1, 2, 3 |
| **Synthesis** | "What do these theses say?" with a citation to every claim | 1 |
| **Table / export** | All columns; CSV, RIS/BibTeX, R code that rebuilds the selection | 2 |
| **Coding bench** | Include/exclude/category per thesis, saved and exported | 2 |

Searching once and switching lenses beats separate pages that each have
their own filters.

## Non-negotiables

1. **Search that finds what you mean.** Ranked results (BM25), not plain
   substring matching. Norwegian stemming for bokmål *and* nynorsk
   ("lesing", "leser", "lesinga"), compound-friendly ("matematikkundervisning"
   should match "matematikk"), phrases ("tilpasset opplæring"), exclusion
   (`-barnehage`), and a hit in the English abstract counts as well. Results
   update on every keystroke in well under 100 ms.
2. **Every thesis leads to its source.** Link to NVA (and the Brage handle),
   with the authors' own title and abstract shown exactly as written.
3. **Provenance on every record.** Which **signal** found it (course, exam,
   Brage, tags, files) and why the programme is what it is, or `"unknown"`.
   A "wrong classification?" link that opens a prefilled issue.
4. **Honest numbers.** Every count comes with its denominator. Comparisons
   across institutions or years show coverage against DBH graduates beside
   them, 2026 is marked as incomplete, and unknown programme is shown, not
   hidden. No rankings of institutions.
5. **Machine-made content is always marked** (an icon plus "generated from
   the abstract by a language model; checked on a sample of N, X % correct")
   and never mixed into the authors' own text.
6. **Shareable and citable.** The URL holds the whole state (search, filters,
   lens, open thesis). Each thesis has a permalink. A "cite this dataset"
   box gives the harvest date and version.
7. **Export the selection:** CSV, RIS/BibTeX for Zotero/EndNote, and a short R
   snippet (`masters |> filter(...)`) that rebuilds it from the published
   dataset.
8. **No install, works on a phone, keyboard and screen-reader friendly.**
   Norwegian interface (English as an option).
9. **One build step from the dataset.** `Rscript data-raw/browser.R` (name
   to be decided) rebuilds the browser from `data/` after each pipeline run;
   the harvest date is shown in the footer.
10. **Respect for the students.** Theses are public, but no per-student
    pages, no "best/worst" lists and no plagiarism-style "twins".

## Ideas: finding (user 1, 3)

- **Hybrid search:** keyword ranking plus meaning (embeddings), so "mobbing"
  also finds "krenkelser", "utestenging" and "bullying", and an English
  query finds Norwegian theses. Meaning search can be a precomputed vector
  per thesis plus a small multilingual model that loads in the browser only
  when needed (transformers.js, ~30 MB, no server). Or skip query-time
  embeddings and use LLM-made synonym lists for common terms.
- **"Did you also mean…"**: words that occur near the query in the corpus
  ("skolemiljø, krenkende atferd, §9A").
- **More like this** on every thesis (precomputed nearest neighbours).
- **Paste your idea:** a student pastes a draft research question or abstract
  and sees where it lands on the map and the 10 closest existing theses.
  "Has this been done?" in one step.

## Ideas: understanding a thesis at a glance (user 1)

Extract a **structured profile** from each abstract with a language model, in
one batch offline (~7 000 calls, roughly $10 with a cheap model and the batch
API), checked by hand on a random sample and logged in `methods.qmd`:

- research question (one sentence)
- **design/method:** interviews, survey, observation, document/textbook
  analysis, intervention, action research, literature review, mixed
- **participants:** teachers, pupils, student teachers, school leaders,
  parents; number of informants
- **school level:** 1–4, 5–7, 8–10, upper secondary, kindergarten
- **school subject(s):** norsk, matematikk, engelsk, naturfag, …,
  plus "general pedagogy"
- **themes** from a controlled list of ~40–60 (designed together with you)
- **LK20 links:** the interdisciplinary topics (folkehelse og livsmestring,
  demokrati og medborgerskap, bærekraftig utvikling), core elements
- **theory/theorists named** (Vygotsky, Biesta, Bandura, Hattie …)
- **main finding** in one plain sentence, and "what this means for teachers"

These become **filters**: "interview studies with maths teachers in grades
5–7 since 2024" takes three clicks. The department name gives a cheap,
non-LLM hint about subject (Institutt for matematikk og naturfag).

## Ideas: synthesis (user 1's question, answered directly)

- **"What do the theses say about X?"** For a selection, a synthesis
  written by a language model in which every sentence cites theses [3, 7, 12]
  you can open, plus an **evidence table** (thesis × method × participants ×
  finding). With the caveat stated up front: abstracts only, student work, not
  peer reviewed.
  - *Static version:* precomputed **topic pages** for the 40–60 themes, for
    everyone.
  - *Live version:* "bring your own API key" (kept only in the browser and
    sent straight to Anthropic), or a local R/Shiny research mode.
- **Evidence & gap map** (in the style of the EPPI-Centre): theme × school
  level or theme × method, with bubble size = number of theses. Empty cells
  are the gaps. Good for students choosing a topic and for researchers.

## Ideas: the corpus as an object of research (user 2)

- **The map (topic landscape):** every thesis as a dot, placed by meaning
  (embeddings → 2D), clustered and labelled. Colour by year, programme,
  institution or method; lasso a region to make it the selection; replay it
  year by year to see themes appear (AI from 2023). This is the "wow" view,
  and also a real tool for exploring.
- **Word trends ("Ngram viewer" for teacher theses):** type words and see the
  share of theses that use them per year, split by programme or institution,
  normalised and with coverage shown alongside.
- **Distinctive words (keyness):** what is typical of 1-7 vs 5-10, of one
  institution vs the rest, of 2022 vs 2026.
- **Compare lens:** two selections side by side: themes, methods,
  participants, subjects, distinctive words.
- **Who is studied?** Teachers vs pupils vs others, by programme and year.
  (Hypothesis worth testing: pupils' voices are rarer than teachers'.)
- **Methods profile:** designs, number of informants (median?), qualitative
  vs quantitative over time.
- **Theory trends:** which theorists are named, and their rise and fall.
- **Language and form:** English-language and nynorsk theses, two-author
  theses, by institution.
- **Supervision:** theses per supervisor and department, a
  supervisor–theme network, and for students "who has supervised theses on
  X?" (names as in NVA, counts only, no ranking).
- **Coverage and data quality lens:** `nva_coverage.csv` as a chart, the mix
  of signals per institution and year, and unknown programme. It belongs in
  the app, not only in `methods.qmd`.

## Ideas: the research workflow (generalising `reports/samisk/`)

- **Coding bench:** load candidates (a search or a term list with core and wide
  terms), then code each one with the keyboard (include / partly / mentioned
  / exclude, category, note). Machine pre-codes are shown as suggestions,
  marked "not reviewed" until a person accepts them. The coding is saved in the
  browser, exported/imported as `coding.csv`, and shows progress and agreement
  between two coders.
- **Publish an overview:** from a coded set, one command makes a standalone
  HTML overview like `samiske_masteroppgaver.html`.
  `reports/samisk/` becomes the first example of a general recipe.
- **Annual digest:** "Teacher students' theses in 2025": an automatic yearly
  report (themes, methods, new topics, examples) for outreach.

## Delight

- **Voices:** many titles are quotes from informants
  («Jeg føler meg ikke som en ekte lærer»). A wall of quoted titles, each
  leading to its thesis, is a striking way in.
- "Random thesis" / thesis of the day.
- "New since the last harvest" list (and an RSS feed of all new theses).
- The map, animated through the years.

## Not doing

- PDF harvesting (out of scope, decided 2026-12-09).
- Accounts, a database server, comments.
- Per-student pages, institution "league tables", similarity checks between
  students.

## Technical sketch (to settle in #40)

- **Static site** (no server): HTML + plain JavaScript modules, without a
  build step or framework, and each file commented for a non-programmer.
  It can live on GitHub Pages and works for everyone. An R script writes
  the data files.
- **Data:** a small index (titles, filters, ~1 MB) loads first; abstracts and
  profiles load in the background; vectors (~5–10 MB) load only for the map
  and meaning search. JSON with gzip, or parquet if a parquet reader in the
  browser proves worth it. 7 000 rows don't need DuckDB.
- **Search:** MiniSearch or Orama in a web worker with a Norwegian Snowball
  stemmer.
- **Precomputing (R + one-time scripts):** supervisors, department and
  keywords carried into the output; LLM profiles (batch API, cached per
  thesis so reruns only do new theses); embeddings (API or a local
  model via node); 2D layout and clusters; topic syntheses.
- **Alternative:** Shiny + bslib is all R, but it needs a server to share
  and is slower per keystroke. Could remain as the "research mode" with live
  synthesis.

## Questions for you

1. Public static site, or a tool for the research group (Shiny)?
2. Language model profiles as data: OK, and via API key or subagents?
3. Interface language: Norwegian, English, both?
4. Should the theme list (controlled vocabulary) be one you define, one
   from existing research, or one the data suggest (clusters) that you
   then edit?
5. Supervisors in the browser: OK to show names and counts?

## After studying the emneplan browser (#39)

`../TEPS_course_content_harvest/app/browser/` is a static Svelte 5 + Vite app
(Parquet via hyparquet, search in a web worker, URL state, Norwegian/English,
WCAG 2.1 AA, vitest). It confirms the non-negotiables above and adds the
following, which we should take:

- **Word forms panel:** under the search box, each term's matched word
  forms with counts, each of which can be unticked. Compounds become visible and
  a query becomes reportable. Combined with stemming and BM25 ranking (which it
  lacks), this gives search that is both "finds what I mean" and transparent.
- **Seeded screening sample:** a random sample of N hits (seed in the URL),
  tagged include/exclude/maybe with the keys i/e/m, which gives a citable
  precision for a query. This is the first step of the coding bench.
- **Download as ZIP:** data plus `manifest.json` (query, filters, data
  version, link), `variables.csv`, and `rebuild.R` that rebuilds the selection
  from the published dataset. Also a QDA export (one text file per thesis plus a
  classification sheet for NVivo/MAXQDA/ATLAS.ti).
- **Term lists in YAML**, shared with R, giving a term × year / institution
  heatmap. The same LK20 list could run on plans and theses.
- **Every chart cell is a click-through** to the list with that filter.
- **The bare URL opens "About the data"** (coverage, what is missing), and
  "no data" is always kept apart from "no match".
- **Plain labels for pipeline codes** (signals), with the code in a tooltip.
- **Data version in the header**, and files cached by version.

Where it falls short, and where we should do better: substring search
without ranking or stemming, a dense expert interface with a 19 KB guide, no
synthesis, no map, no thesis profiles.

**Linking theses ↔ course plans:** joining on (institution, normalised
course code) links 2 729 theses (83 % of those with a course code, ~39 % of
all) to the plan of their master's thesis course (for example OsloMet
MGMO5900). Each thesis can show "written in course X, plan in force that
year" with a link. Later research: method terms in plans vs methods in the
theses, and LK20 terms in both. The plan text may not be published yet, so
for now this is a link-out only.
