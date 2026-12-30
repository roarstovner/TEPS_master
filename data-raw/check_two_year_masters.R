# Are two-year masters wrongly included? Many theses are in the dataset only because
# a Brage collection or their exam says so. This script reads the front pages of
# those and lists the ones that name no five-year programme but point to another
# one (a two-year master, or a course that DBH has under another programme).
#
# It changes nothing in the data: a person must read each thesis, because lektor
# students also write in courses that DBH has under other programmes, and MGLU
# students can use the cover of a two-year master (arts and crafts at USN). A thesis that
# should go gets a row with "other" and a quote in
# data-raw/nva_checked_by_hand.csv; then run data-raw/nva_frontpages.R and
# data-raw/nva_masters.R again.
#
# Run it after data-raw/nva_masters.R (README, "Yearly update"). It takes 2-3 seconds per thesis not read
# before, and a stopped run goes on where it was. Needs pdftotext (poppler). The
# list goes to data/frontpages/two_year_check.csv, on this machine only, like
# the text of the pages: the quotes can hold names.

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
listed <- read_csv("data-raw/nva_frontpage_names.csv", col_types = cols(.default = "c"))
listed <- split(listed, listed$institution_short)
by_hand <- read_csv("data-raw/nva_checked_by_hand.csv", col_types = cols(.default = "c"))
shared <- read_csv("data-raw/nva_shared_courses.csv", col_types = cols(.default = "c"))
keys <- dbh_keys_by_institution(institutions, file.path("data/dbh", dbh_date), years = 2021:last_year, shared)
names <- dbh_thesis_names_by_institution(institutions, file.path("data/dbh", dbh_date), keys)

# Read the front pages ---------------------------------------------------------

candidates <- readRDS("data/nva_masters.RDS") |>
  two_year_candidates() |>
  filter(!id %in% by_hand$nva_id)
texts <- read_frontpages(candidates$id, "data/frontpages/frontpages.rds")

# What do they name? -----------------------------------------------------------

checked <- candidates |>
  left_join(texts |> select(nva_id, text, status), by = c(id = "nva_id")) |>
  mutate(
    named = programme_from_frontpage(
      text, year, keys[[first(institution)]], names[[first(institution)]],
      listed = listed[[first(institution)]] %||% no_listed_names
    ),
    quote = other_programme_quote(text, year, keys[[first(institution)]]),
    .by = institution
  ) |>
  mutate(answer = case_when(
    status != "ok" | str_squish(coalesce(text, "")) == "" ~ "no text to read",
    named %in% other_programme ~ "a two-year master",
    !is.na(named) ~ "a five-year programme",
    !is.na(quote) ~ "points to another programme",
    .default = "neither"
  ))

cat("\nWhat the front pages of theses with only Brage or exam evidence name:\n")
count(checked, institution, answer) |>
  tidyr::pivot_wider(names_from = answer, values_from = n, values_fill = 0) |>
  print(n = Inf, width = Inf)

flagged <- checked |>
  filter(answer %in% c("a two-year master", "points to another programme")) |>
  arrange(institution, answer, year) |>
  select(institution, year, answer, programme, evidence, title, quote, url, id)
write_csv(flagged, "data/frontpages/two_year_check.csv", na = "")

cat("\nLook at these", nrow(flagged), "theses by hand:\n")
with(flagged, cat(paste0(
  "  ", institution, " ", year, " [", answer, "; from ", evidence, "] ", str_trunc(str_squish(title), 80),
  "\n    ", str_trunc(coalesce(quote, "listed name, or a preface that ends further education"), 200), "\n    ", url, "\n"
), sep = ""))
