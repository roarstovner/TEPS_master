valid <- tibble::tibble(
  id = c("r1", "r2"), institution = "x", year = 2024L,
  programme = c("MGLU 1-7", NA), title = c("A", "B"), title_alt = NA_character_,
  abstract = NA_character_, abstract_alt = NA_character_, language = "nob",
  authors = "Ola Nordmann", n_authors = 1L, supervisors = c("Kari Hansen", NA), department = "Institutt for matematikk og naturfag",
  keywords = NA_character_, url = "https://nva.sikt.no/registration/r1",
  handle = NA_character_, course = NA_character_, evidence = c("course", "brage")
)

test_that("validate_nva_masters() accepts a valid table", {
  expect_silent(validate_nva_masters(valid))
})

test_that("validate_nva_masters() stops on duplicate ids, unknown programmes, missing evidence and wrong types", {
  expect_error(validate_nva_masters(mutate(valid, id = "r1")), "Duplicate ids")
  expect_error(validate_nva_masters(mutate(valid, programme = "unknown")), "Unknown programme")
  expect_error(validate_nva_masters(mutate(valid, evidence = NA_character_)), "without evidence")
  expect_error(validate_nva_masters(mutate(valid, year = as.character(year))), "Wrong type: year")
})

test_that("supervisors, department and keywords come from the NVA fields", {
  nva <- tibble::tibble(
    nva_id = c("r1", "r2"), institution_short = "x", year = 2024L, teacher_ed = TRUE,
    programme = NA_character_, title = c("A", "B"), alt_titles = NA_character_,
    abstract = NA_character_, alt_abstracts = NA_character_, language = "nob",
    authors = c("Ola Nordmann", "Per Hansen"), n_authors = 1L, handle = NA_character_,
    course = NA_character_, evidence = "course",
    contributors = c("Ola Nordmann [Creator]||Kari Hansen [Supervisor]||Jon Berg [Supervisor]", "Per Hansen [Creator]"),
    creator_affiliations = c("1.2.3.0=Institutt for matematikk og naturfag||1.2.3.0=Institutt for matematikk og naturfag", NA),
    tags = c("lesing||||tall||lesing", NA)
  )
  out <- nva_masters_table(nva)
  expect_equal(out$supervisors, c("Kari Hansen||Jon Berg", NA))
  expect_equal(out$department, c("Institutt for matematikk og naturfag", NA))
  expect_equal(out$keywords, c("lesing||tall", NA))
})
