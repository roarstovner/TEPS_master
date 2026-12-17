valid <- tibble::tibble(
  id = c("r1", "r2"), institution = "x", year = 2024L,
  programme = c("MGLU 1-7", NA), title = c("A", "B"), title_alt = NA_character_,
  abstract = NA_character_, abstract_alt = NA_character_, embargo = as.Date(NA), language = "nob",
  authors = "Ola Nordmann", n_authors = 1L, supervisors = c("Kari Hansen", NA), department = "Institutt for matematikk og naturfag",
  keywords = NA_character_, url = "https://nva.sikt.no/registration/r1", has_pdf = TRUE,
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
    course = NA_character_, evidence = "course", files = NA_character_,
    contributors = c("Ola Nordmann [Creator]||Kari Hansen [Supervisor]||Jon Berg [Supervisor]", "Per Hansen [Creator]"),
    creator_affiliations = c("1.2.3.0=Institutt for matematikk og naturfag||1.2.3.0=Institutt for matematikk og naturfag", NA),
    tags = c("lesing||||tall||lesing", NA)
  )
  out <- nva_masters_table(nva)
  expect_equal(out$supervisors, c("Kari Hansen||Jon Berg", NA))
  expect_equal(out$department, c("Institutt for matematikk og naturfag", NA))
  expect_equal(out$keywords, c("lesing||tall", NA))
})

test_that("an embargo notice is not an abstract, but its date is kept", {
  notices <- c("--- Sammendrag vil publiseres: 2030-05-15",
               "--- Abstract and files will be published: 2027-05-15",
               "Oppgaven undersøker lesing. Den vil publiseres: 2027-05-15 i et tidsskrift.",
               NA)
  expect_equal(embargo_date(notices), as.Date(c("2030-05-15", "2027-05-15", NA, NA)))
  expect_equal(without_embargo_notice(notices), c(NA, NA, notices[3], NA))
})

test_that("the table has the embargo date instead of the notice, also when only the second abstract has one", {
  nva <- tibble::tibble(
    nva_id = c("r1", "r2", "r3"), institution_short = "x", year = 2026L, teacher_ed = TRUE,
    programme = NA_character_, title = c("A", "B", "C"), alt_titles = NA_character_,
    abstract = c("--- Sammendrag vil publiseres: 2030-05-15", NA, "Om lesing."),
    alt_abstracts = c("--- Abstract will be published: 2030-05-15", "--- Abstract will be published: 2028-01-03", "About reading."),
    language = "nob", authors = "Ola Nordmann", n_authors = 1L, handle = NA_character_,
    course = NA_character_, evidence = "course", files = NA_character_, contributors = NA_character_,
    creator_affiliations = NA_character_, tags = NA_character_
  )
  out <- nva_masters_table(nva)
  expect_equal(out$abstract, c(NA, NA, "Om lesing."))
  expect_equal(out$abstract_alt, c(NA, NA, "About reading."))
  expect_equal(out$embargo, as.Date(c("2030-05-15", "2028-01-03", NA)))
  expect_silent(validate_nva_masters(out))
})

test_that("has_open_pdf() is TRUE only for a PDF that is open", {
  expect_equal(
    has_open_pdf(c("Oppgave.pdf <OpenFile>||dublin_core.xml <HiddenFile>", "Oppgave.PDF <OpenFile>",
                   "Oppgave.pdf <HiddenFile>", "Oppgave.pdf <PendingOpenFile>", "Vedlegg.zip <OpenFile>", NA)),
    c(TRUE, TRUE, FALSE, FALSE, FALSE, FALSE)
  )
})

test_that("a thesis under embargo has no PDF to read", {
  nva <- tibble::tibble(
    nva_id = c("r1", "r2"), institution_short = "x", year = 2026L, teacher_ed = TRUE,
    programme = NA_character_, title = c("A", "B"), alt_titles = NA_character_,
    abstract = c("--- Sammendrag vil publiseres: 2030-05-15", "Om lesing."), alt_abstracts = NA_character_,
    language = "nob", authors = "Ola Nordmann", n_authors = 1L, handle = NA_character_,
    course = NA_character_, evidence = "course", files = "Oppgave.pdf <OpenFile>", contributors = NA_character_,
    creator_affiliations = NA_character_, tags = NA_character_
  )
  expect_equal(nva_masters_table(nva)$has_pdf, c(FALSE, TRUE))
})

test_that("a unit name with broken characters gets the whole name of the same unit", {
  expect_equal(
    repair_unit_names(c(
      "1.2=Institutt for lærerutdanning", "1.2=Institutt for l\u00c3\u00a6rerutdanning",
      "1.2=Institutt for l\uFFFDrerutdanning||3.4=Historie", "5.6=H\uFFFDgskolen", NA
    )),
    c(
      "1.2=Institutt for lærerutdanning", "1.2=Institutt for lærerutdanning",
      "1.2=Institutt for lærerutdanning||3.4=Historie", "5.6=H\uFFFDgskolen", NA # no whole name to take
    )
  )
})
