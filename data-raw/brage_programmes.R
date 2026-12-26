# Read the Brage exports of March 2025 (data-raw/2025-03_*) into
# data/brage_programmes.csv: which handle belongs to which programme.
# NVA gives titles, abstracts and authors, so nothing else is kept.
#
# Collections and their programmes are listed in data-raw/brage_collections.csv.
# Where the collection does not decide the programme (blank there), it is
# set below. A record in no listed collection is dropped. The column
# collection_description is not used here: it is what the library wrote about the
# collection in Brage, with the grades it published (methods.qmd, "Known limitations").

library(dplyr)
library(readr)
library(stringr)

collections <- read_csv("data-raw/brage_collections.csv", col_types = cols(.default = "c"))

# Handle, collection, year and the one field that sometimes decides the level.
# Different exports name the columns differently; take the first that exists.
first_col <- function(df, pattern) {
  col <- grep(pattern, names(df), value = TRUE)
  if (length(col) == 0) rep(NA_character_, nrow(df)) else do.call(coalesce, lapply(df[col], as.character))
}

read_export <- function(df) {
  tibble(
    handle = str_extract(first_col(df, "^dc\\.identifier\\.uri$"), "\\d+/\\d+$"),
    collection = as.character(df$collection),
    year = as.integer(str_sub(first_col(df, "^dc\\.date\\.issued"), 1, 4)),
    # HVL, Volda
    localcode = first_col(df, "^dc\\.description\\.localcode"),
    # Nord
    description = first_col(df, "^dc\\.description\\[en_US\\]$")
  )
}

# Volda's export is corrupt, so it cannot be read as CSV. Every line ends in
# junk ";;;;;;", and each abstract is split over several lines with a stray
# quote at each break. Each record starts with `"<uuid>,`: cut there, clean
# each record, and parse. The mojibake in titles does not matter here (only
# the handle and localcode are used), so it is not decoded.
read_hivolda <- function(file) {
  text <- stringi::stri_encode(read_file_raw(file), from = "macintosh", to = "UTF-8")
  text <- str_replace(text, fixed("s. 111\"; Grims"), "s. 111; Grims") # stray quote in a citation
  starts <- str_locate_all(text, "\"[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12},")[[1]][, "start"]
  header <- str_trim(str_remove(substr(text, 1, starts[1] - 1), ";;;;;;\\s*$"))
  records <- substring(text, starts, c(starts[-1] - 1, nchar(text))) |>
    str_remove(";;;;;+\\s*$") |>
    str_replace_all('";;;+\\n"|";;;+\\n|;;;+\\n"|;;;+\\n|;;;+|\\n', " ") |>
    str_trim()
  inner <- gsub('""', '"', substr(records, 2, nchar(records) - 1), fixed = TRUE)
  read_csv(I(paste0(header, "\n", paste(inner, collapse = "\n"))), col_types = cols(.default = "c"))
}

files <- list.files("data-raw", pattern = "^2025-03_.*\\.(csv|xlsx)$", full.names = TRUE)

exports <- lapply(files, function(file) {
  if (str_detect(file, "hivolda")) df <- read_hivolda(file)
  else if (str_detect(file, "\\.xlsx$")) df <- openxlsx2::read_xlsx(file)
  else df <- read_csv(file, col_types = cols(.default = "c"))
  read_export(df)
}) |> bind_rows()

# Nord has one collection for all levels, and the level is in the description
# ("Master i grunnskolelærerutdanning 1-7. Matematikk 4 - 2023"). Three rows of
# the export have shifted columns and no listed collection, so they drop out.
# HVL and Volda have the level in the local code (HVL: MGB = 1-7, MGU = 5-10;
# HVL records with other codes are not teacher education and are dropped).
# OsloMet's 2024 collection mixes 1-7 and 5-10 with nothing to tell them
# apart, so its programme stays NA. So does UiT's 5-10 collection from 2022: the
# 1-7 collection is no longer used (3 theses in 2022-24), and 1-7 theses go into
# the 5-10 one (chainlink #75). UiA's lektor collection also holds lektor
# students' bachelor theses; use the table only for DegreeMaster records.
brage <- exports |>
  inner_join(collections, by = "collection", relationship = "many-to-one") |>
  mutate(programme = case_when(
    institution == "nord" & str_detect(description, "1-7") ~ "MGLU 1-7",
    institution == "nord" & str_detect(description, "5-10") ~ "MGLU 5-10",
    institution == "hvl" & str_detect(localcode, regex("^mgb", ignore_case = TRUE)) ~ "MGLU 1-7",
    institution == "hvl" & str_detect(localcode, regex("^mgu", ignore_case = TRUE)) ~ "MGLU 5-10",
    institution == "hivolda" & str_detect(localcode, "5-10") ~ "MGLU 5-10",
    institution == "hivolda" & str_detect(localcode, "1-7") ~ "MGLU 1-7",
    institution == "uit" & collection == "10037/8170" & year >= 2022 ~ NA_character_,
    .default = programme
  )) |>
  filter(institution != "hvl" | str_detect(localcode, regex("^mg[bu]", ignore_case = TRUE))) |>
  filter(!is.na(handle)) |>
  distinct(institution, year, handle, collection, programme) |>
  arrange(institution, year, handle)

stopifnot(!anyDuplicated(brage$handle))
write_csv(brage, "data/brage_programmes.csv")
count(brage, institution, programme) |> print(n = Inf)
