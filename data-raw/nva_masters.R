# Find five-year teacher-education master's theses in NVA.
#
# Steps, each a section below and a file in R/ (see README): harvest the NVA
# records (nva_harvest.R), build the DBH code lookup (dbh_codes.R), classify
# (signals.R, classify.R), merge group theses (deduplicate.R), write the table
# (output.R) and the coverage checks (coverage.R).
# Harvests and DBH extracts are cached in data/nva/<date>/ and data/dbh/<date>/
# (git-ignored); set the dates below to the extracts to use.

library(dplyr)
library(purrr)
library(readr)
library(stringr)

for (file in list.files("R", full.names = TRUE)) source(file)

nva_date <- "2026-12-29"
dbh_date <- "2026-12-29"
last_year <- as.integer(substr(nva_date, 1, 4)) # the years follow the harvest

institutions <- read_csv("data-raw/nva_institutions.csv", col_types = cols(.default = "c"))

# NVA records -------------------------------------------------------------

nva_dir <- file.path("data/nva", nva_date)
dir.create(nva_dir, recursive = TRUE, showWarnings = FALSE)

# Delete a file in data/nva/<date>/ to harvest that institution again.
nva <- nva_read_or_harvest(institutions, nva_dir)

# DBH codes -----------------------------------------------------------------

dbh_dir <- file.path("data/dbh", dbh_date)
shared <- read_csv("data-raw/nva_shared_courses.csv", col_types = cols(.default = "c"))
keys <- dbh_keys_by_institution(institutions, dbh_dir, years = 2021:last_year, shared)

# Classification --------------------------------------------------------------

aliases <- read_csv("data-raw/nva_course_aliases.csv", col_types = cols(.default = "c"))
brage <- read_csv("data/brage_programmes.csv", col_types = cols(.default = "c", year = "i")) # from data-raw/brage_programmes.R
frontpages <- read_csv("data/nva_frontpages.csv", col_types = cols(.default = "c")) # from data-raw/nva_frontpages.R
held_back <- read_csv("data-raw/nva_exam_held_back.csv", col_types = cols(.default = "c"))$nva_id # only their exam says teacher education, and it is weak evidence

nva <- nva_prepare(nva, institutions)
classified <- classify_nva(nva, keys, aliases, brage, frontpages, held_back)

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
coverage <- nva_coverage(nva_masters, readRDS(file.path(dbh_dir, "dbh_104.rds")), institutions, years = 2022:last_year)
agreement <- nva |>
  classify_nva(keys, aliases, brage[0, ], frontpages, held_back) |>
  nva_brage_agreement(brage)

coverage |>
  left_join(agreement, by = c("institution", "year")) |>
  write_csv("data/nva_coverage.csv")

cat("\nCoverage (authors / DBH graduates):\n")
coverage |>
  select(institution, year, coverage) |>
  tidyr::pivot_wider(names_from = year, values_from = coverage) |>
  print(n = Inf)

cat("\nCheck the level: the split between MGLU 1-7 and 5-10 is far from the graduates'.\n")
cat("A shared thesis course may be missing in data-raw/nva_shared_courses.csv.\n")
nva_level_check(nva_masters, readRDS(file.path(dbh_dir, "dbh_104.rds")), institutions, years = 2022:last_year) |>
  filter(suspicious) |>
  print(n = Inf)

cat("\nCheck these theses by hand: only their exam says teacher education, and the exam is\n")
cat("close to the limit (share below 0.9). See README, \"Yearly update\".\n")
nva_exam_check(classified) |>
  mutate(line = paste0("  ", str_trunc(title, 90), "\n    ", url)) |>
  summarise(lines = paste(line, collapse = "\n"), .by = c(institution, year, exam, share)) |>
  with(cat(paste0(institution, " ", year, ", exam ", exam, ", share ", share, "\n", lines), sep = "\n"))

cat("\nBrage theses found without the Brage signal (share of those in NVA):\n")
print(agreement, n = Inf)
