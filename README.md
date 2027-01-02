# Master's theses from Norway's five-year teacher education

The dataset lists master's theses written 2022 onwards in the five-year
teacher education programmes (MGLU 1-7, MGLU 5-10, Lektor 8-13, LUPE).
The theses are found in NVA (Nasjonalt vitenarkiv). How they are
identified, and the decisions behind it, are in `methods.qmd`.

## Run

```
Rscript data-raw/nva_masters.R                       # the pipeline
Rscript -e 'testthat::test_dir("tests/testthat")'    # the tests
```

The pipeline takes about a minute when the NVA harvest and the DBH
extracts are cached (`data/nva/<date>/` and `data/dbh/<date>/`, both
git-ignored). Set `nva_date` and `dbh_date` at the top of the script. A
new date harvests NVA again (about an hour); to harvest one institution
again, delete its file in `data/nva/<date>/`.

Some scripts are run only now and then:

- `data-raw/dbh_extracts.R` fetches the DBH tables into
  `data/dbh/<today>/` (about 1 100 requests).
- `data-raw/brage_programmes.R` rebuilds `data/brage_programmes.csv` from
  the Brage exports, if the exports or `data-raw/brage_collections.csv`
  change. It needs the `openxlsx2` package (Nord's export is `.xlsx`).
- `data-raw/nva_frontpages.R` reads the front pages of theses nothing else
  identifies or gives a level, in the institutions and units listed in
  `data-raw/nva_frontpage_units.csv`, and writes `data/nva_frontpages.csv`.
  Run it after the pipeline on a new harvest or after a change in that list,
  then run the pipeline again. It downloads the PDFs (2-3 seconds each) and
  deletes them at once; it needs `pdftotext`. The text it reads stays in
  `data/frontpages/` on your machine (names and phone numbers: not in git,
  not in the archive).
- `data-raw/check_two_year_masters.R` reads the front pages of the included theses
  that only a Brage collection or their exam says are teacher education, and lists those
  that point to another programme, such as a two-year master. It changes
  nothing: look at each one, and give those that should go a row with `"other"` in
  `data-raw/nva_checked_by_hand.csv`. The list also goes to
  `data/frontpages/two_year_check.csv`, on your machine only.
- `data-raw/compare_data.R` lists what changed in the dataset since the last commit.

`data-raw/browser_data.R` turns `data/nva_masters.RDS` into the files of the
theses browser (`app/browser/public/data/`). It is run after the pipeline; see
`app/browser/README.md` for the rest of the update.

## How the code is organised

`data-raw/nva_masters.R` runs the steps in order. Each step is one file
in `R/`, and each file starts with a comment saying what it does and
which section of `methods.qmd` describes it.

```
inputs                               step (file in R/)                      output
──────                               ─────────────────                      ──────
NVA API                         ──▶  1 nva_harvest.R  harvest the records
DBH tables 208, 347             ──▶  2 dbh_codes.R    which course codes
                                                      are teacher education
course aliases, Brage table,    ──▶  3 signals.R      seven kinds of evidence
front pages
                                     4 classify.R     combine the evidence
                                     5 deduplicate.R  merge group theses
                                     6 output.R       final table, checks  ──▶  data/nva_masters.RDS
DBH table 104                   ──▶  7 coverage.R     theses vs graduates  ──▶  data/nva_coverage.csv
```

| File | What it does | Main functions |
|---|---|---|
| `programmes.R` | The four programmes and the words the code uses for them | `combine_programmes()` |
| `nva_harvest.R` | Harvests `DegreeMaster` records from NVA, one row per record | `nva_harvest()`, `nva_slim_record()` |
| `dbh_codes.R` | Which course and programme codes are teacher education, per year; shared courses; names of thesis courses | `dbh_keys()`, `mark_shared_courses()`, `programme_from_code()` |
| `signals.R` | One function per kind of evidence | `signal_course()`, `signal_files()`, `signal_tags()`, `signal_description()`, `signal_brage()`, `signal_frontpage()`, `signal_exam()` |
| `frontpages.R` | For `data-raw/nva_frontpages.R`, outside the pipeline: which front pages to read, reading them, and the programme they name | `frontpage_candidates()`, `read_frontpages()`, `programme_from_frontpage()`, `two_year_candidates()`, `other_programme_quote()` |
| `classify.R` | Gives each record to one institution, runs the signals, combines them | `nva_prepare()`, `classify_nva()` |
| `deduplicate.R` | Merges the one-record-per-student copies of a group thesis | `nva_deduplicate()` |
| `output.R` | The columns of the finished table and its checks | `nva_masters_table()`, `validate_nva_masters()` |
| `coverage.R` | Theses found against DBH graduates; Brage theses found without Brage; is the MGLU level plausible; exams to look at by hand | `nva_coverage()`, `nva_brage_agreement()`, `nva_level_check()`, `nva_exam_check()` |
| `browser_data.R` | Helpers for `data-raw/browser_data.R`, outside the pipeline: what the browser shows (programme, language, keywords, abstract, signals in plain words) | `browser_programme()`, `browser_keywords()`, `browser_abstract()` |

### The theses browser

`app/browser/` is a static web app (Svelte + Vite, the one part of the project
that is not R) for searching and exploring the theses: ranked search with
Norwegian word forms, filters, trends, a map, comparison of two selections,
random samples for checking precision, and export with R code that rebuilds
the selection. It reads files made from `data/nva_masters.RDS` by
`data-raw/browser_data.R` (helpers in `R/browser_data.R`) and by
`npm run embed` (meaning vectors, map, clusters), and is meant for GitHub
Pages. How to run, update and publish it, and how it is built, is in
`app/browser/README.md`; the design is `app/DESIGN.md`. The old Shiny app is
gone (it is in git history).

`tests/testthat/` has one test file per file in `R/`. The tests use small
made-up records, so they double as examples of what each rule does.

### Words

- **programme**: one of `"MGLU 1-7"`, `"MGLU 5-10"`, `"Lektor 8-13"`,
  `"LUPE"`.
- **signal**: one kind of evidence that a record is a teacher-education
  thesis. A signal answers with a programme, several joined with `"|"`,
  `"unknown"` (teacher education, but the programme is not known), or
  `NA` (no evidence).
- **other**: the DBH lookup's answer for a code it knows that belongs to
  another programme. Such a code counts against the exam signal. A front page
  that names a two-year master, or a preface that ends further education for
  teachers, also gives `"other"`, and the thesis is then not
  teacher education whatever the other signals say.
- **front page**: the first ten pages of the thesis PDF, read as text. Most
  rules only look at the first one or two; the rest is for the preface.
- **level**: MGLU 1-7 or 5-10.
- **key**: a course or programme code from DBH, without spaces and
  version suffix, used for the lookup.

### Yearly update

The whole procedure, in order. Do it on a branch, in December: the year's theses are
then in NVA (the harvests of December 2026 had 85 % of that year's graduates), and
the scripts take the year of the harvest as the last year.

1. **DBH.** `Rscript data-raw/dbh_extracts.R` fetches the tables into
   `data/dbh/<today>/` (about 15 minutes).
2. **Dates.** Set `nva_date` (today) and `dbh_date` (the folder from step 1) in
   `data-raw/nva_masters.R`, `data-raw/nva_frontpages.R` and
   `data-raw/check_two_year_masters.R`. The years follow `nva_date`.
3. **Harvest.** `Rscript data-raw/nva_masters.R` (up to an hour the first time).
   If it stops, run it again: the institutions already fetched are kept.
4. **Front pages.** `Rscript data-raw/nva_frontpages.R` reads the theses not read
   before. Then run `data-raw/nva_masters.R` again.
5. **Two-year masters.** `Rscript data-raw/check_two_year_masters.R` reads the front
   pages of the included theses that only a Brage collection or their exam says are
   teacher education, and lists those that point to another programme. Only
   theses not read before are read, so there are few after the first year. The
   cover is a reason to look, not to remove: MGLU students in arts and crafts at USN use the
   cover and the course code of a two-year master. (There the unit helps: the two-year
   theses are under Institutt for estetiske fag in NVA, the MGLU theses under the
   faculty, see the decision log, 2026-12-30.) Open the new ones and search the
   *whole* text for what the author says ("grunnskolelærer", "lektor", "fem år",
   "videreutdanning", "deltid"):
    - *A two-year master* (the author says so, or both the course code and the
      other theses in the exam do): a row with `"other"` and a quote in
      `data-raw/nva_checked_by_hand.csv`. If the same name will come back, add
      it to `data-raw/nva_frontpage_names.csv` too, for the theses that step 4 reads.
    - *Five-year teacher education* (the author says so): a row with the programme, or
      `"unknown"` if the level is not given (Brage's level still counts), and a quote.
      Then it is not listed again.
    - *Unclear*: leave it in, and note it under the known limitations.

   After new rows, run step 4 again.
6. **Look at what changed.** `Rscript data-raw/compare_data.R` lists the theses that
   are new, gone or have another programme since the last commit. Open some of the new
   ones, and find out why each of the gone ones is gone.
7. **Look at what the pipeline prints.** Each check says what to look for:
    - *Coverage.* Compare with last year: `git diff data/nva_coverage.csv`. Far
      above 1: something is included that should not be. Much lower than before:
      a new course code, or a department whose front pages should be read
      (`data-raw/nva_frontpage_units.csv`).
    - *Level.* A split between MGLU 1-7 and 5-10 far from the graduates': a shared
      thesis course may be missing in `data-raw/nva_shared_courses.csv`.
    - *Exams close to the limit.* Theses that only their exam says are teacher
      education, in an exam that is 80-90 % so. The newest year comes first, and
      only that year is new to you. Open the links. If several are from another
      programme, the exam is a mixed one: add the name of a two-year master to
      `data-raw/nva_frontpage_names.csv`, or change the limit in `signal_exam()`.
8. **Tests.** `Rscript -e 'testthat::test_dir("tests/testthat")'`.
9. **Write it down.** In `methods.qmd`: the numbers it quotes, the known
   limitations and their date, and an entry in the decision log for the harvest
   and for each rule that changed.
10. **The theses browser.** The steps in `app/browser/README.md`, "Update after a
   new harvest", from step 2.
11. **Commit, merge and push.** Archive the harvest and the DBH extracts with the
   published dataset.

### Where to change what

- A rule for finding theses: its function in `R/signals.R`. Add an example
  to `tests/testthat/test-signals.R`, rerun the pipeline, and record the
  decision in the log in `methods.qmd`.
- A new institution: a row in `data-raw/nva_institutions.csv`.
- A course code NVA gives that DBH does not know:
  `data-raw/nva_course_aliases.csv`.
- A thesis course that MGLU 1-7 and 5-10 share:
  `data-raw/nva_shared_courses.csv`, with the years. The pipeline prints the
  institutions and years where the levels look wrong.
- A Brage collection: `data-raw/brage_collections.csv`, then
  `data-raw/brage_programmes.R`.
- Where front pages are read: `data-raw/nva_frontpage_units.csv`, then
  `data-raw/nva_frontpages.R`. What counts on a front page:
  `programme_from_frontpage()` in `R/frontpages.R`. A name on the front page
  that means a programme at one institution only (a two-year master, or NIH's
  name for LUPE): `data-raw/nva_frontpage_names.csv`. A single thesis that no
  general rule catches: `data-raw/nva_checked_by_hand.csv`, after reading it.

## Inputs

- `data-raw/nva_institutions.csv`: institutions with display name,
  Cristin organisation, NVA publisher ids and DBH institution codes.
- `data-raw/nva_course_aliases.csv`: course codes that are not DBH codes, and
  codes where DBH is wrong (UiS `MGLINT`, under MGLU 5-10 in DBH, is `"other"`).
- `data-raw/nva_shared_courses.csv`: thesis courses that MGLU 1-7 and 5-10
  share, with the years. They give teacher education, level unknown.
- `data-raw/nva_frontpage_units.csv`: the institutions and units whose
  front pages are read (no unit = the whole institution), from `from_year`
  (empty = 2022). `courses` limits a row to theses with these course codes, which
  are then read whatever DBH says about the course (UiB; `HIS4095L` at UiO).
- `data-raw/nva_frontpage_names.csv`: names on the front page and the programme
  they mean at one institution; `"other"` for a two-year master. `pages` = `all`
  makes a name count on all ten pages read, `credits` only together with that number
  of credits, and `to_year` only up to that year.
- `data-raw/nva_checked_by_hand.csv`: theses whose front pages were read by a person,
  because they name the programme in a way that no general rule catches (a damaged
  font, an unusual sentence): NVA id, programme, evidence (a short quote) and date.
  It outweighs the rule. `"other"` keeps a thesis out. An empty programme means
  that the person found the thesis uncertain, or that the record is a copy. Keep it short: a wording that
  returns belongs in the rule.
- `data-raw/nva_exam_held_back.csv`: seven theses that only their exam says are
  teacher education, where the exam is weak evidence, and two copies of theses that are
  in the data (`methods.qmd`, decision log 2027-01-01 and 2027-01-02). The exam does not count for them.
  Delete a row to let the exam count again.
- `data-raw/2025-03_*`: Brage exports from nine institutions (March 2025).
  They are used only to tell which handle belongs to which programme.
- `data-raw/brage_collections.csv`: the Brage collections and their
  programmes (hand-maintained). `collection_description` is what the library wrote
  about the collection in Brage, copied in spring 2025: at some institutions it
  says which grades were published.
- `data-raw/library_requests.R`: the script that e-mailed the libraries
  for the Brage exports (Windows only; not part of the pipeline).

## Outputs

- `data/nva_masters.RDS`: one row per thesis (per student for group
  theses). Columns: id, institution, year, programme, title, title_alt,
  abstract, abstract_alt, embargo, language, authors, n_authors,
  supervisors, department, keywords, url, has_pdf, handle, course, evidence.
  `embargo` is the date NVA says an embargoed abstract will be published
  (the abstract is then NA). `has_pdf` is TRUE when the thesis can be read
  as a PDF on its page in NVA (`url`). `programme` is NA when the thesis is teacher education
  but the programme is unknown; `evidence` lists the signals that
  identified it.
- `data/nva_coverage.csv`: authors against DBH graduates per institution
  and year, and how many of the Brage theses of 2022-24 are found without
  using Brage.
- `data/brage_programmes.csv`: institution, year, handle, collection,
  programme for each Brage record.
- `data/nva_frontpages.csv`: NVA id and programme for each thesis whose front
  page was read. No programme: teacher education is not named there.

## Notes on the Brage exports

- **INN:** collection `11250/3055796` is MGLU 1-7 (samlingsbasert).
- **USN:** `11250/2732886` is 1-7 and `11250/2732887` is 5-10.
- **Nord:** all theses are in one collection; the level is read from
  `dc.description[en_US]`. Three rows of the export have shifted columns
  and are dropped.
- **OsloMet 2024:** one collection mixes 1-7 and 5-10, so the programme
  is NA.
- **Volda:** the export is corrupt (junk `;;;;;;` at the end of each line,
  stray quotes in abstracts). It is repaired in memory; the level comes
  from the local code, which only 11 of 42 records have.
- **HVL:** the level comes from the local code (MGB = 1-7, MGU = 5-10);
  other records are not teacher education.
- **UiA:** the lektor collection `11250/2990558` also holds lektor
  students' bachelor theses. Use the table only for `DegreeMaster` records,
  as the pipeline does.
- **UiT:** from 2022 `10037/8170` (5-10) holds MGLU theses of both levels,
  since the 1-7 collection is no longer used, so the programme is NA from 2022.
  It also holds a thesis of the two-year master's in subject didactics. In the
  export 200 records lack year (the date is in
  `dc.date.issued[en]`) and many lack authors.
