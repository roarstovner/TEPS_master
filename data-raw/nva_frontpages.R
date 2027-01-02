# Read the front pages of the theses no other signal finds, or finds without a
# level, and write
# data/nva_frontpages.csv: which NVA record names which programme there. A record
# without a programme was read, but teacher education is not named; "other"
# means that it names a two-year master.
#
# A few front pages name the programme in a way that no rule catches (a damaged
# font, an unusual sentence). They were read by a person, and their programme is
# in data-raw/nva_checked_by_hand.csv, which outweighs the rule. A row without a
# programme there means that the person did not find teacher education certain, or
# that the record is a copy.
#
# Which institutions and units are read is listed in
# data-raw/nva_frontpage_units.csv. Run it after data-raw/nva_masters.R (which
# makes the harvest), then run nva_masters.R again. It takes 2-3 seconds per
# thesis; a stopped run goes on where it was. Needs pdftotext (poppler).
#
# The PDFs are deleted at once. The text of the first ten pages is kept in
# data/frontpages/, on this machine only: it holds names and sometimes phone
# numbers, so it is neither in git nor in the archive.

library(dplyr)
library(purrr)
library(readr)
library(stringr)

for (file in list.files("R", full.names = TRUE)) source(file)

# The same dates as in nva_masters.R
nva_date <- "2026-12-29"
dbh_date <- "2026-12-29"
last_year <- as.integer(substr(nva_date, 1, 4)) # the years follow the harvest

institutions <- read_csv("data-raw/nva_institutions.csv", col_types = cols(.default = "c"))
aliases <- read_csv("data-raw/nva_course_aliases.csv", col_types = cols(.default = "c"))
brage <- read_csv("data/brage_programmes.csv", col_types = cols(.default = "c", year = "i"))
units <- read_csv("data-raw/nva_frontpage_units.csv", col_types = cols(.default = "c"))
listed <- read_csv("data-raw/nva_frontpage_names.csv", col_types = cols(.default = "c"))
listed <- split(listed, listed$institution_short)
by_hand <- read_csv("data-raw/nva_checked_by_hand.csv", col_types = cols(.default = "c"))
shared <- read_csv("data-raw/nva_shared_courses.csv", col_types = cols(.default = "c"))
keys <- dbh_keys_by_institution(institutions, file.path("data/dbh", dbh_date), years = 2021:last_year, shared)
names <- dbh_thesis_names_by_institution(institutions, file.path("data/dbh", dbh_date), keys)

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
  inner_join(texts |> filter(status == "ok") |> select(nva_id, text), by = "nva_id") |>
  mutate(
    programme = programme_from_frontpage(
      text, year, keys[[first(institution_short)]], names[[first(institution_short)]], teacher_ed,
      listed[[first(institution_short)]] %||% no_listed_names
    ),
    .by = institution_short
  ) |>
  mutate(programme = if_else(nva_id %in% by_hand$nva_id, by_hand$programme[match(nva_id, by_hand$nva_id)], programme))
cat("\nTheses read, and the programme named on the front page:\n")
count(found, institution_short, year, programme) |> print(n = Inf)

# The theses checked by hand count also when they are not among the candidates, such as
# a two-year master in a Brage collection (data-raw/check_two_year_masters.R).
found |>
  select(nva_id, programme) |>
  bind_rows(by_hand |> filter(!nva_id %in% found$nva_id) |> select(nva_id, programme)) |>
  arrange(nva_id) |>
  write_csv("data/nva_frontpages.csv", na = "")
