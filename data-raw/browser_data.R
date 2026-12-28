# Write the data files of the theses browser to app/browser/public/data/ from
# data/nva_masters.RDS and data/nva_coverage.csv (run data-raw/nva_masters.R
# first). The files and their columns are described in app/DESIGN.md, "Data
# files"; the helpers are in R/browser_data.R.

library(dplyr)
library(purrr)
library(readr)
library(stringr)
library(jsonlite)

for (file in list.files("R", full.names = TRUE)) source(file)

out_dir <- "app/browser/public/data"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# The harvest date the pipeline used: the nva_date line of nva_masters.R.
nva_date <- str_match(read_lines("data-raw/nva_masters.R"), '^nva_date <- "([0-9-]+)"')[, 2] |>
  na.omit() |> first()

nva_masters <- readRDS("data/nva_masters.RDS")
validate_nva_masters(nva_masters)
institutions <- read_csv("data-raw/nva_institutions.csv", col_types = cols(.default = "c"))
coverage <- read_csv("data/nva_coverage.csv", col_types = cols(institution = "c", year = "i", .default = "d")) |>
  mutate(across(c(theses, authors, graduates, brage, in_nva, found, same_level), as.integer))

# Parquet files ------------------------------------------------------------

# zstd at level 19 through arrow: about a quarter of the size nanoparquet's
# default gives for the abstracts (4.6 MB against 18.5 MB).
write_zstd <- function(x, name) {
  arrow::write_parquet(x, file.path(out_dir, name),
                       compression = "zstd", compression_level = 19)
}

theses <- browser_theses(nva_masters)
write_zstd(theses, "theses.parquet")
write_zstd(browser_texts(nva_masters), "texts.parquet")
write_zstd(arrange(coverage, institution, year), "coverage.parquet")

# meta.json ----------------------------------------------------------------

version <- paste0(nva_date, "-", data_hash(file.path(out_dir, c("theses.parquet", "texts.parquet"))))

used <- institutions |>
  filter(institution_short %in% theses$institution) |>
  transmute(
    code = institution_short, label,
    name = coalesce(unname(browser_institution_names[institution_short]), label)
  ) |>
  arrange(code)

# The last year is still being registered, so its counts are incomplete.
meta <- list(
  version = version,
  built = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
  n_theses = nrow(theses),
  years = range(theses$year),
  last_year_incomplete = TRUE,
  institutions = used,
  programmes = browser_programmes,
  signals = browser_signals,
  citation = paste0(
    "Stovner, R. (", str_sub(nva_date, 1, 4), "). Masteroppgaver fra lærerutdanningene i NVA, ",
    min(theses$year), "–", max(theses$year), " [datasett]. Versjon ",
    version, "."
  ),
  repo = "https://github.com/roarstovner/TEPS_master"
)
write_json(meta, file.path(out_dir, "meta.json"), auto_unbox = TRUE, pretty = TRUE, dataframe = "rows")

# Summary ------------------------------------------------------------------

files <- list.files(out_dir, full.names = TRUE)
cat("Version", version, " theses:", nrow(theses), "\n")
print(tibble::tibble(file = basename(files), kB = round(file.size(files) / 1024, 1)))
cat("Then run `npm run embed` in app/browser (vectors, map, clusters).\n")
