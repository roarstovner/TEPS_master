# Read the front pages of the theses no other signal finds, and write
# data/nva_frontpages.csv: which NVA record names which programme there.
#
# Which institutions and units are read is listed in
# data-raw/nva_frontpage_units.csv. Run it after data-raw/nva_masters.R (which
# makes the harvest), then run nva_masters.R again. It takes 2-3 seconds per
# thesis; a stopped run goes on where it was. Needs pdftotext (poppler).
#
# The PDFs are deleted at once. The text of the first two pages is kept in
# data/frontpages/, on this machine only: it holds names and sometimes phone
# numbers, so it is neither in git nor in the archive.

library(dplyr)
library(purrr)
library(readr)
library(stringr)

for (file in list.files("R", full.names = TRUE)) source(file)

# The same dates as in nva_masters.R
nva_date <- "2026-12-09"
dbh_date <- "2026-12-09"

institutions <- read_csv("data-raw/nva_institutions.csv", col_types = cols(.default = "c"))
aliases <- read_csv("data-raw/nva_course_aliases.csv", col_types = cols(.default = "c"))
brage <- read_csv("data/brage_programmes.csv", col_types = cols(.default = "c", year = "i"))
units <- read_csv("data-raw/nva_frontpage_units.csv", col_types = cols(.default = "c"))
keys <- dbh_keys_by_institution(institutions, file.path("data/dbh", dbh_date), years = 2021:2026)

# Candidates: what the other signals leave -----------------------------------

no_frontpages <- tibble::tibble(nva_id = character(), programme = character())
candidates <- nva_read_or_harvest(institutions, file.path("data/nva", nva_date)) |>
  nva_prepare(institutions) |>
  classify_nva(keys, aliases, brage, no_frontpages) |>
  frontpage_candidates(units)
count(candidates, institution_short, year) |> print(n = Inf)

# Read and find the programme --------------------------------------------------

dir.create("data/frontpages", showWarnings = FALSE)
texts <- read_frontpages(candidates$nva_id, "data/frontpages/frontpages.rds")
print(count(texts, status = str_trunc(status, 60)))

found <- candidates |>
  inner_join(texts, by = "nva_id") |>
  mutate(programme = per_institution(text, institution_short, year, keys, programme_from_frontpage))
cat("\nTheses read, and the programme named on the front page:\n")
count(found, institution_short, year, programme) |> print(n = Inf)

found |>
  filter(!is.na(programme)) |>
  select(nva_id, programme) |>
  arrange(nva_id) |>
  write_csv("data/nva_frontpages.csv")
