test_that("records of a group thesis merge into one, with every author once", {
  nva <- tibble::tibble(
    nva_id = c("r1", "r2", "r3"),
    institution_short = "x", year = 2024L,
    title = c("Lesing i 5. klasse", "Lesing i 5. klasse.", "LESING I 5 KLASSE"),
    authors = c("Nordmann, Ola", "Ola Nordmann||Kari Hansen", NA),
    n_authors = c(1L, 2L, NA),
    teacher_ed = c(FALSE, TRUE, FALSE), programme = NA_character_,
    created = c("2024-06-01", "2024-06-02", "2024-06-03")
  )
  out <- nva_deduplicate(nva)
  expect_equal(nrow(out), 1)
  expect_equal(out$nva_id, "r2") # a teacher-education record first, then the oldest
  expect_equal(out$authors, "Ola Nordmann||Kari Hansen")
  expect_equal(out$n_authors, 2L)
})

test_that("records with a placeholder title, another year or another institution do not merge", {
  nva <- tibble::tibble(
    nva_id = paste0("r", 1:5),
    institution_short = c("x", "x", "x", "x", "y"),
    year = c(2024L, 2024L, 2024L, 2025L, 2024L),
    title = c("Masteroppgave", "Masteroppgave", "Lesing", "Lesing", "Lesing"),
    authors = paste("Author", 1:5),
    n_authors = 1L, teacher_ed = TRUE, programme = NA_character_, created = "2024-06-01"
  )
  expect_equal(nrow(nva_deduplicate(nva)), 5)
})

test_that("author_key() sees 'First Last' and 'Last, First' as one person", {
  expect_equal(author_key("Ola Nordmann"), author_key("Nordmann, Ola"))
  expect_false(author_key("Ola Nordmann") == author_key("Kari Nordmann"))
})

test_that("a group thesis keeps the supervisors, units and keywords of all its records once", {
  nva <- tibble::tibble(
    nva_id = c("r1", "r2"), institution_short = "x", year = 2024L,
    title = "Lesing", authors = c("Ola Nordmann", "Kari Hansen"), n_authors = 1L,
    teacher_ed = TRUE, programme = NA_character_, created = c("2024-06-01", "2024-06-02"),
    contributors = c("Ola Nordmann [Creator]||Eva Berg [Supervisor]", "Kari Hansen [Creator]||Eva Berg [Supervisor]"),
    creator_affiliations = c("1=Institutt A", "2=Institutt B"),
    tags = c("lesing", NA)
  )
  out <- nva_deduplicate(nva)
  expect_equal(out$contributors, "Ola Nordmann [Creator]||Eva Berg [Supervisor]||Kari Hansen [Creator]")
  expect_equal(out$creator_affiliations, "1=Institutt A||2=Institutt B")
  expect_equal(out$tags, "lesing")
})

test_that("a record with a known programme comes before an older copy without one", {
  nva <- tibble::tibble(
    nva_id = c("old copy", "with level", "newer copy"), institution_short = "x", year = 2025L,
    title = "Lesing", authors = "Ola Nordmann", n_authors = 1L, teacher_ed = TRUE,
    programme = c(NA, "MGLU 5-10", NA), created = c("2025-06-01", "2025-06-02", "2025-06-03")
  )
  out <- nva_deduplicate(nva)
  expect_equal(out$nva_id, "with level")
  expect_equal(out$programme, "MGLU 5-10")
})
