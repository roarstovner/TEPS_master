# Load the packages and the pipeline's functions (R/*.R) for the tests.
suppressMessages({
  library(dplyr)
  library(purrr)
  library(stringr)
})
for (file in list.files(test_path("..", "..", "R"), full.names = TRUE)) source(file)

# Made-up records in the columns the signals read (as nva_prepare() returns them).
records <- function(...) {
  tibble::tibble(nva_id = NA_character_, institution_short = "x", year = 2024L, ...) |>
    mutate(nva_id = paste0("r", row_number()))
}
