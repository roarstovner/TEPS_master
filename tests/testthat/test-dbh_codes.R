# A made-up institution "9999" in DBH. Programmes (table 347): two MGLU
# programmes and a two-year master (studiumkode MASTER, not teacher education).
dbh_programmes <- tibble::tribble(
  ~Institusjonskode, ~Årstall, ~Studieprogramkode, ~Studiumkode,
  "9999", 2021L, "MGLU1-7", "IMALU1-7",
  "9999", 2021L, "MGLU5-10", "IMALU5-10",
  "9999", 2021L, "MPED", "MASTER",
  "9999", 2023L, "MGLU1-7", "IMALU1-7",
  "9999", 2023L, "MGLU5-10", "IMALU5-10",
  "9999", 2023L, "MPED", "MASTER"
)

# Courses (table 208) and the programmes they belong to.
dbh_courses <- tibble::tribble(
  ~Institusjonskode, ~Årstall, ~Emnekode, ~Studieprogramkode,
  "9999", 2023L, "MGLU4100-1", "MGLU1-7",
  "9999", 2023L, "MGLU5204-A", "MGLU5-10",
  "9999", 2023L, "PED4000-1", "MGLU1-7", # under both MGLU programmes
  "9999", 2023L, "PED4000-1", "MGLU5-10",
  "9999", 2023L, "PED4900-1", "MGLU1-7", # under MGLU and a two-year master
  "9999", 2023L, "PED4900-1", "MPED",
  "9999", 2023L, "XYZ100-1", "GONE", # programme missing from table 347
  "9999", 2021L, "LER-3901-1", "MPED", # moved between programmes
  "9999", 2023L, "LER-3901-1", "MGLU5-10"
)

keys <- dbh_keys("9999", dbh_courses, dbh_programmes, years = 2021:2026)
lookup <- function(code, year = 2023L) programme_from_code(code, year, keys)

test_that("a course is the programme(s) it belongs to, or 'other' if one of them is not teacher education", {
  expect_equal(lookup("MGLU4100"), "MGLU 1-7")
  expect_equal(lookup("PED4000"), "MGLU 1-7|MGLU 5-10")
  expect_equal(lookup("PED4900"), "other")
  expect_equal(lookup("XYZ100"), "other")
  expect_equal(lookup("MPED"), "other") # a programme code
})

test_that("codes match without spaces, case or a version suffix, but never by prefix", {
  expect_equal(lookup("MGLU4100-1"), "MGLU 1-7")
  expect_equal(lookup("mglu 4100"), "MGLU 1-7")
  expect_equal(lookup("MGLU5204-A"), "MGLU 5-10")
  expect_equal(lookup("MGLU5204"), "MGLU 5-10")
  expect_equal(lookup("MGLU1-7"), "MGLU 1-7") # exact first: not cut to "MGLU1"
  expect_equal(lookup("MGLU41"), NA_character_)
  expect_equal(lookup("UNKNOWN123"), NA_character_)
})

test_that("a code is judged by the programmes of the thesis's year, or the nearest year with data", {
  expect_equal(lookup("LER-3901", 2021L), "other")
  expect_equal(lookup("LER-3901", 2023L), "MGLU 5-10")
  expect_equal(lookup("LER-3901", 2026L), "MGLU 5-10") # no DBH data for 2026: 2023 is used
  expect_equal(lookup("LER-3901", 2022L), "other") # a tie between 2021 and 2023: the earlier
})

test_that("nearest_year() takes the earlier year on a tie and keeps NA", {
  expect_equal(nearest_year(c(2020L, 2022L, 2025L, NA), c(2021L, 2023L)), c(2021L, 2021L, 2023L, NA))
  expect_equal(nearest_year(2022L, integer()), NA_integer_)
})

test_that("an institution without DBH data gets no keys", {
  expect_equal(nrow(dbh_keys("0000", dbh_courses, dbh_programmes, years = 2021:2026)), 0)
})

test_that("a shared thesis course is teacher education of unknown level, in its years", {
  shared <- tibble::tibble(institution_short = "x", code = "MGLU5204", from_year = "2023", to_year = NA_character_)
  marked <- mark_shared_courses(list(x = keys), shared)$x
  year <- c(2021L, 2023L, 2026L)
  expect_equal(programme_from_code(rep("MGLU4100", 3), year, marked), programme_from_code(rep("MGLU4100", 3), year, keys))
  expect_equal(programme_from_code("MGLU5204-A", 2023L, marked), "unknown")
  expect_equal(programme_from_code("MGLU5204-A", 2026L, marked), "unknown")
})

test_that("dbh_thesis_names() gives the programme of a course name, \"other\" if two-year masters have it too", {
  courses <- tibble::tribble(
    ~Institusjonskode, ~Årstall, ~Emnekode, ~Emnenavn,
    "9999", 2023L, "A1-1", "Masteroppgave i KRLE",
    "9999", 2023L, "A2-1", "Masteroppgave i kunst og håndverk - skriftlig",
    "9999", 2023L, "A3-1", "Masteroppgave i norskdidaktikk",
    "9999", 2023L, "B3-1", "Masteroppgave i norskdidaktikk",
    "9999", 2023L, "A4-1", "Masteroppgave i kjemi, Lektorprogrammet", # says nothing about "kjemi" alone
    "9999", 2023L, "A5-1", "Vitenskapsteori og metode"
  )
  keys <- tibble::tibble(key = c("A1", "A2", "A3", "B3", "A4", "A5"), year = 2023L,
    programme = c("MGLU 1-7", "unknown", "MGLU 1-7", "other", "Lektor 8-13", "MGLU 1-7"))
  expect_equal(
    dbh_thesis_names("9999", courses, keys) |> arrange(name) |> select(name, programme),
    tibble::tibble(name = c("krle", "kunst og håndverk", "norskdidaktikk"), programme = c("MGLU 1-7", "unknown", "other"))
  )
})
