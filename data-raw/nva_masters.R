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

source("R/nva.R")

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
  map(\(i) dbh_teacher_ed_codes(str_split_1(i$dbh_codes, ";"), dbh_courses, dbh_programmes))

# Classification --------------------------------------------------------------

aliases <- read_csv("data-raw/nva_course_aliases.csv", col_types = cols(.default = "c"))
masters <- readRDS("data/masters.RDS") # the Brage exports

nva <- nva |>
  nva_prepare(institutions) |>
  classify_nva(dbh_keys, aliases, masters)

# Deduplication ---------------------------------------------------------------

cat("Records from 2022:", sum(nva$year >= 2022), " teacher education:", sum(nva$year >= 2022 & nva$teacher_ed), "\n")
nva <- nva |> filter(year >= 2022) |> nva_deduplicate()
cat("After deduplication:", nrow(nva), " teacher education:", sum(nva$teacher_ed), "\n")

# Output -----------------------------------------------------------------------

nva_masters <- nva_masters_table(nva)
validate_nva_masters(nva_masters)
saveRDS(nva_masters, "data/nva_masters.RDS")
