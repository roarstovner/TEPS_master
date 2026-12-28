# Fetch the DBH tables the pipeline uses into data/dbh/<today>/ (git-ignored):
#
#   dbh_208.rds  courses and the study programmes they belong to (table 208)
#   dbh_347.rds  study programmes and their studiumkode (table 347)
#   dbh_104.rds  graduates of the five-year programmes (table 104)
#
# Tables 208 and 347 are fetched for each DBH institution code in
# data-raw/nva_institutions.csv and each year, one request at a time: a
# request for several years is refused (HTTP 400). That is about 1 100
# requests. Afterwards, set dbh_date in data-raw/nva_masters.R.
#
# The extract of 2026-12-09 was made this way. A check on 2026-12-10 gave the
# same rows for Volda (0236) and a code without data (8230) in 2023-24
# (tables 208 and 347), and for all of table 104.

library(dplyr)
library(purrr)

source("R/programmes.R") # programme_of_studium

years <- 2015:as.integer(format(Sys.Date(), "%Y"))
out_dir <- file.path("data/dbh", Sys.Date())
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

institutions <- readr::read_csv("data-raw/nva_institutions.csv", col_types = readr::cols(.default = "c"))
codes <- unique(unlist(strsplit(institutions$dbh_codes, ";")))

# One request. DBH answers a request without data with an empty file, which
# rdbhapi fails to read: that gives NULL. A failed request stops the script.
fetch <- function(table, code, year) {
  tryCatch(
    suppressMessages(rdbhapi::dbh_data(table, filters = list(Institusjonskode = code, Årstall = as.character(year)))),
    error = \(e) if (grepl("DBH-API request failed", conditionMessage(e))) stop(e) else NULL
  )
}

fetch_per_code_and_year <- function(table) {
  tidyr::expand_grid(code = codes, year = years) |>
    pmap(\(code, year) fetch(table, code, year)) |>
    list_rbind()
}

saveRDS(fetch_per_code_and_year(208), file.path(out_dir, "dbh_208.rds"))
saveRDS(fetch_per_code_and_year(347), file.path(out_dir, "dbh_347.rds"))

graduates <- rdbhapi::dbh_data(
  104,
  filters = list(Studiumkode = names(programme_of_studium)),
  group_by = c("Institusjonskode", "Årstall", "Studiumkode")
)
saveRDS(graduates, file.path(out_dir, "dbh_104.rds"))
