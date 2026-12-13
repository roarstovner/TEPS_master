test_that("browser_programme() calls an unknown programme \"unknown\"", {
  expect_equal(browser_programme(c("MGLU 1-7", NA)), c("MGLU 1-7", "unknown"))
})

test_that("browser_language() keeps nob, nno and eng and calls the rest \"other\"", {
  expect_equal(browser_language(c("nob", "nno", "eng", "swe", "und", NA)), c("nob", "nno", "eng", rep("other", 3)))
})

test_that("has_text() is FALSE for NA, empty and blank text", {
  expect_equal(has_text(c("a", "", "  ", NA)), c(TRUE, FALSE, FALSE, FALSE))
})

test_that("browser_keywords() drops subject and course codes", {
  expect_equal(
    browser_keywords(c("lesing||LER-3903||VDP::Samfunnsvitenskap: 200", "KH501", NA)),
    c("lesing", NA, NA)
  )
})

test_that("an embargo notice is not an abstract, but its date is kept", {
  notices <- c("--- Sammendrag vil publiseres: 2030-05-15",
               "--- Abstract and files will be published: 2027-05-15",
               "Oppgaven undersøker lesing. Den vil publiseres: 2027-05-15 i et tidsskrift.")
  expect_equal(embargo_date(notices), c("2030-05-15", "2027-05-15", NA))
  expect_equal(browser_abstract(notices), c(NA, NA, notices[3]))
})
