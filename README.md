------------------------------------------------------------------------

# Cleaning Master’s Theses in Teacher Education

We collect metadata dumps of all teacher education master’s theses from local Brage repositories at each institution. These `.csv` files are stored in `data-raw/`.

The cleaning script `data-raw/masters.R` runs all institution-specific processing functions from `R/process_masters.R`, merges the results, and writes the final combined dataset to:

`data/masters.RDS`

The output structure is validated with `validate_masters()`.

How the dataset is defined and produced, and the decisions behind it, are documented in `methods.qmd`.

------------------------------------------------------------------------

## How the processing works

Each institution has its own processing function, for example:

-   `process_hiof()`
-   `process_hivolda()`
-   `process_hvl()`
-   `process_inn()`
-   `process_nord()`
-   `process_oslomet_old()` / `process_oslomet_new()`
-   `process_uia()`
-   `process_uit()`
-   `process_usn()`

Nord ships its dump as `.xlsx` (read with `openxlsx2`); all other institutions are CSV.

Since Brage metadata formats differ between institutions, each function:

-   standardizes column names and variable formats\
-   extracts GLU categories from collection codes or filenames\
-   cleans authors, titles, and abstracts\
-   ensures that the final set of variables is consistent across all institutions

The goal is a single, unified tibble with identical columns despite different raw formats.

------------------------------------------------------------------------

## Data quality notes (source issues)

### UiT — missing year *and* authors for the same 207 theses

The UiT exports (`10037/8169` and `10037/8170`) are incomplete.\
Exactly **207 theses** have both `year` and `authors` missing in the CSV, even though the information *is visible on the UiT webpage*.

Checks:

sum(is.na(year)) = 207\
sum(is.na(authors)) = 207\
sum(is.na(year) & is.na(authors)) = 207\
sum(is.na(year) & !is.na(authors)) = 0\
sum(!is.na(year) & is.na(authors)) = 0

Breakdown by file:

| file | complete | missing_both |
|------|----------|--------------|
| 8169 | 131      | 11           |
| 8170 | 275      | 196          |

This is a **metadata export problem in UiT’s Brage system**, not a problem with our pipeline.

------------------------------------------------------------------------

### INN — third collection is 1-7 samlingsbasert

INN provided three files, one per collection:

-   `11250/2980782` → MGLU 1-7\
-   `11250/2980784` → MGLU 5-10\
-   `11250/3055796` → MGLU 1-7: the collection is "Master i
    grunnskolelærerutdanning for trinn 1-7 samlingsbasert heltid MGL217S"
    (`.local/investigating_nva/library.xlsm`). Until December 2026 these
    72 theses had `GLU = NA`.

------------------------------------------------------------------------

### USN — 1-7 and 5-10 were swapped (fixed December 2026)

`11250/2732886` is the 1-7 collection ("Master i grunnskolelærerutdanning
1-7 [245]") and `11250/2732887` the 5-10 one ("… 5-10 [292]"). Until
December 2026 `process_usn()` coded them the other way round, so all 535
USN theses had the wrong level. Confirmed by the collection names, by the
course codes the same theses carry in NVA (MG1\* vs MG2\*), and by the
grade levels named in titles and abstracts.

------------------------------------------------------------------------

### Hivolda — corrupt CSV export

The Hivolda Brage export `2025-03_hivolda_11250-3012619 (4).csv` arrived
in a triply broken state:

1.  Norwegian and typographic characters were stored as multi-byte
    mojibake (e.g. `å` is the byte pair `0xC7 0xBE`; smart quotes are
    3-byte placeholders ending in literal `??`).
2.  Every physical line had `;;;;;;` appended as junk.
3.  Multi-line abstract fields had spurious `"` wrappers added at every
    line break, which broke standard CSV parsing.

`process_hivolda()` undoes all three layers in memory before parsing
(see `R/process_masters.R`). After cleaning, all 43 thesis rows parse
to the expected 34-column schema. One additional source-level error
(a stray `"` inside a citation in the Norhagen 2024 thesis) is patched
explicitly.

A few residual data-quality limitations:

-   The single-byte mojibake `0xC7 ?` is ambiguous between `Ø`, `Å`,
    and `Ö`. We resolve it heuristically (`Å` when followed by a
    space, `Ø` otherwise), which is correct for the common Norwegian
    cases but produces `Ø` instead of `Ö` for the Turkish surname
    *Özerk* (cited twice in one abstract).
-   `dc.description.localcode` is populated for only 5 of 43 theses, so
    `GLU = NA` for the remaining 38. This mirrors the missing-GLU
    pattern at INN.

------------------------------------------------------------------------

### Nord — malformed export rows + sparse fields

The Nord `.xlsx` export contains 212 rows, but 3 have shifted columns
(values bled across columns at export time) and are dropped during
processing. The remaining 209 rows are kept.

Within those 209:

-   1 thesis has no `dc.description[en_US]`, so `GLU = NA`.
-   1 thesis has no author.
-   3 theses have no title.
-   All abstracts are `NA` — Nord's Brage export does not include the
    abstract column.

GLU (1-7 vs 5-10) is inferred from `dc.description[en_US]` rather than
from `collection`, because all Nord MGLU theses share the same
collection code (`11250/2721983`).

------------------------------------------------------------------------

### Oslomet — three exports, 2024 without GLU

Oslomet delivered three files. The two older ones
(`Masteroppgaver_1-7_trinn`, `Masteroppgaver_GFU_5-10trinn`) come from
the old repository (handles `10642/…`) and cover 2022–2023, plus 7
stray theses from 2010–2014. The third (`Masteroppgaver_GFU_2024`)
comes from the new Brage (handles `11250/…`) and has different column
names. `process_oslomet_new()` locates columns by name prefix, so it
handles both the 1-7 file and the 2024 file. (Before November 2026
the 2024 file was not matched by the file pattern in
`data-raw/masters.R` and was silently left out.)

-   The 2024 file has 339 rows → 336 after deduplication.
-   All 2024 theses sit in one collection (`11250/3161460`) that mixes
    1-7 and 5-10, so `GLU = NA` for 2024.
-   Every 2024 abstract ends with an empty `||`; there are no
    alternative-language abstracts (`abstract_alt = NA`).
-   `full_text_available` is derived from `dc.description`
    ("Full text not available" → `"Nei"`, empty → `"Ja"`), as for INN.
    85 of the 336 have no full text available.
-   One Oslomet thesis is missing a year: `year = NA`.

------------------------------------------------------------------------

## Summary of data quality findings

-   **All missing values come from the source data.**
-   **UiT:** 207 theses have missing authors *and* year in the original CSV export.
-   **INN:** the 72 theses in collection `11250/3055796` are MGLU 1-7 (samlingsbasert).
-   **USN:** 1-7 and 5-10 were swapped until December 2026; fixed in `process_usn()`.
-   **Nord:** 3 malformed export rows dropped; abstracts not provided in source; small numbers of missing GLU/title/author within the kept 209 rows.
-   **Hivolda:** 43 theses recovered from a corrupt export; 38 have `GLU = NA` because `dc.description.localcode` is empty in the source.
-   **Oslomet:** 2024 theses (336) have `GLU = NA`; 1 missing year.
-   The final dataset `masters.RDS` is complete. Missing values are kept as `NA` where metadata was absent in the source files.

------------------------------------------------------------------------
