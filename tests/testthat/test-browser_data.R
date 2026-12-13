test_that("browser_programme() calls an unknown programme \"unknown\"", {
  expect_equal(browser_programme(c("MGLU 1-7", NA)), c("MGLU 1-7", "unknown"))
})

test_that("browser_language() keeps nob, nno and eng and calls the rest \"other\"", {
  expect_equal(browser_language(c("nob", "nno", "eng", "swe", "und", NA)), c("nob", "nno", "eng", rep("other", 3)))
})

test_that("has_text() is FALSE for NA, empty and blank text", {
  expect_equal(has_text(c("a", "", "  ", NA)), c(TRUE, FALSE, FALSE, FALSE))
})
