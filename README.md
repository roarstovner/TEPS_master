# Master's theses from Norway's five-year teacher education

The dataset lists master's theses written 2022 onwards in the five-year
teacher education programmes (MGLU 1-7, MGLU 5-10, Lektor 8-13, LUPE).
The theses are found in NVA (Nasjonalt vitenarkiv). How they are
identified, and the decisions behind it, are in `methods.qmd`.

## Run

```
Rscript data-raw/nva_masters.R
```

`data-raw/dbh_extracts.R` fetches the DBH tables into
`data/dbh/<today>/` first (about 1 100 requests).

The script harvests `DegreeMaster` records from NVA (cached in
`data/nva/<date>/`, git-ignored), looks up course codes in the DBH
extracts in `data/dbh/<date>/` (git-ignored), classifies and deduplicates
the records, and writes the outputs. Set `nva_date` and `dbh_date` at the
top of the script. The functions are in `R/`, one file per step.

`data-raw/brage_programmes.R` rebuilds `data/brage_programmes.csv` from the
Brage exports. It needs to be run only if the exports or
`data-raw/brage_collections.csv` change. It needs the `openxlsx2` package
(Nord's export is `.xlsx`).

## Inputs

- `data-raw/nva_institutions.csv`: institutions with display name, Cristin organisation,
  NVA publisher ids and DBH institution codes.
- `data-raw/nva_course_aliases.csv`: course codes that are not DBH codes.
- `data-raw/2025-03_*`: Brage exports from nine institutions (March 2025).
  They are used only to tell which handle belongs to which programme.
- `data-raw/brage_collections.csv`: the Brage collections and their
  programmes (hand-maintained).

## Outputs

- `data/nva_masters.RDS`: one row per thesis (per student for group
  theses). Columns: id, institution, year, programme, title, title_alt,
  abstract, abstract_alt, language, authors, n_authors, url, handle,
  course, evidence. `programme` is NA when the thesis is teacher education
  but the level is unknown; `evidence` lists the signals that identified it.
- `data/nva_coverage.csv`: authors against DBH graduates per institution
  and year, and how many of the Brage theses of 2022-24 are found without
  using Brage.
- `data/brage_programmes.csv`: institution, year, handle, collection,
  programme for each Brage record.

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
- **UiT:** `10037/8170` also holds the two-year master's in subject
  didactics. In the export 200 records lack year (the date is in
  `dc.date.issued[en]`) and many lack authors.
