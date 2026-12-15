# Made-up keys, as dbh_keys() returns them.
keys <- tibble::tribble(
  ~key, ~year, ~programme,
  "AVH5055", 2024L, "Lektor 8-13",
  "AVH5050", 2024L, "other"
)
programme <- function(text) programme_from_frontpage(text, rep(2024L, length(text)), keys)

test_that("a course code of teacher education decides, a code of another programme does not", {
  expect_equal(programme(c("AVH5055: Masteroppgave (45 stp)", "AVH5050: Masteroppgave")), c("Lektor 8-13", NA))
})

test_that("primary teacher education with a level gives the level, also on the second page", {
  expect_equal(
    programme(c(
      "Masteroppgave i GLU 5-10 med fordypning i matematikk",
      "Grunnskolelærerutdanning for trinn 1-7",
      "MAGLU1-7",
      "Master’s thesis in Primary and Lower Secondary Teacher Education for Years 1-7",
      "Elevers lesing\fMasteroppgave i grunnskolelærerutdanning 5.-10. trinn",
      "Grunnskulelærarutdanning 5.–10. trinn"
    )),
    c("MGLU 5-10", "MGLU 1-7", "MGLU 1-7", "MGLU 1-7", "MGLU 5-10", "MGLU 5-10")
  )
})

test_that("lektor education counts on the first page, not in a preface", {
  expect_equal(
    programme(c(
      "Masteroppgave i Lektorutdanning i geografi for trinn 8 - 13",
      "Masteroppgave i nordisk for lektorstudenter",
      "Integrated Teacher Programme in Science and Mathematics",
      "Masteroppgave i historie\fTakk til alle på lektorprogrammet"
    )),
    c("Lektor 8-13", "Lektor 8-13", "Lektor 8-13", NA)
  )
})

test_that("primary teacher education without a level is \"unknown\"", {
  expect_equal(programme("Masteroppgave i grunnskolelærerutdanningen"), "unknown")
})

test_that("a subject or a department is not enough", {
  expect_equal(
    programme(c(
      "Masteroppgave i matematikkdidaktikk 1.-7. trinn. Institutt for lærerutdanning",
      "Institutt for grunnskolelærerutdanning, idrett og spesialpedagogikk",
      "Master i spesialpedagogikk. Fakultet for lærerutdanninger og språk",
      NA
    )),
    c(NA_character_, NA, NA, NA)
  )
})
