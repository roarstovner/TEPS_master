# Find five-year teacher-education master's theses in NVA.
#
# Steps: read the institution table, read (or harvest) each institution's
# DegreeMaster records, build the DBH code lookup per institution, classify.
# Harvests and DBH extracts are cached in data/nva/<date>/ and data/dbh/<date>/
# (git-ignored); set the dates below to the extracts to use.

library(dplyr)
library(purrr)
library(readr)
library(stringr)

# The functions, one file per step: programmes.R, dbh_codes.R, nva_harvest.R,
# signals.R, classify.R, deduplicate.R, output.R, coverage.R (see README).
for (file in list.files("R", full.names = TRUE)) source(file)

nva_date <- "2026-12-09"
dbh_date <- "2026-12-09"

institutions <- read_csv("data-raw/nva_institutions.csv", col_types = cols(.default = "c"))

# NVA records -------------------------------------------------------------

nva_dir <- file.path("data/nva", nva_date)
dir.create(nva_dir, recursive = TRUE, showWarnings = FALSE)

# Delete a file in data/nva/<date>/ to harvest that institution again.
read_or_harvest <- function(inst_row) {
  file <- file.path(nva_dir, paste0(inst_row$institution_short, ".rds"))
  if (!file.exists(file)) saveRDS(nva_harvest(inst_row), file)
  readRDS(file) |> mutate(institution_short = inst_row$institution_short, .before = 1)
}

nva <- institutions |>
  split(~institution_short) |>
  map(read_or_harvest) |>
  list_rbind()

# DBH codes -----------------------------------------------------------------

dbh_dir <- file.path("data/dbh", dbh_date)
dbh_courses <- readRDS(file.path(dbh_dir, "dbh_208.rds"))
dbh_programmes <- readRDS(file.path(dbh_dir, "dbh_347.rds"))

dbh_keys <- institutions |>
  split(~institution_short) |>
  map(\(i) dbh_teacher_ed_codes(str_split_1(i$dbh_codes, ";"), dbh_courses, dbh_programmes, years = 2021:2026))

# Classification --------------------------------------------------------------

aliases <- read_csv("data-raw/nva_course_aliases.csv", col_types = cols(.default = "c"))
brage <- read_csv("data/brage_programmes.csv", col_types = cols(.default = "c", year = "i")) # from data-raw/brage_programmes.R

nva <- nva_prepare(nva, institutions)
classified <- classify_nva(nva, dbh_keys, aliases, brage)

# Deduplication ---------------------------------------------------------------

cat("Records from 2022:", sum(classified$year >= 2022), " teacher education:", sum(classified$year >= 2022 & classified$teacher_ed), "\n")
deduplicated <- classified |> filter(year >= 2022) |> nva_deduplicate()
cat("After deduplication:", nrow(deduplicated), " teacher education:", sum(deduplicated$teacher_ed), "\n")

# Output -----------------------------------------------------------------------

nva_masters <- nva_masters_table(deduplicated)
validate_nva_masters(nva_masters)
saveRDS(nva_masters, "data/nva_masters.RDS")

# Coverage ----------------------------------------------------------------------

# Authors per graduate (DBH table 104), and how many of the Brage theses of
# 2022-24 the pipeline finds without the Brage signal.
coverage <- nva_coverage(nva_masters, readRDS(file.path(dbh_dir, "dbh_104.rds")), institutions)
agreement <- nva |>
  classify_nva(dbh_keys, aliases, brage[0, ]) |>
  nva_brage_agreement(brage)

coverage |>
  left_join(agreement, by = c("institution", "year")) |>
  write_csv("data/nva_coverage.csv")

cat("\nCoverage (authors / DBH graduates):\n")
coverage |>
  select(institution, year, coverage) |>
  tidyr::pivot_wider(names_from = year, values_from = coverage) |>
  print(n = Inf)

cat("\nBrage theses found without the Brage signal (share of those in NVA):\n")
print(agreement, n = Inf)
