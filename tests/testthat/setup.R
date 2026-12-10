# Load the packages and the pipeline's functions (R/*.R) for the tests.
suppressMessages({
  library(dplyr)
  library(purrr)
  library(stringr)
})
for (file in list.files(test_path("..", "..", "R"), full.names = TRUE)) source(file)
