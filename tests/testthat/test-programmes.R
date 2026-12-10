test_that("combine_programmes() sorts, removes repeats and drops 'unknown' next to a programme", {
  expect_equal(combine_programmes(c("MGLU 5-10", "MGLU 1-7", "MGLU 5-10")), "MGLU 1-7|MGLU 5-10")
  expect_equal(combine_programmes(c("MGLU 1-7|MGLU 5-10", "MGLU 1-7")), "MGLU 1-7|MGLU 5-10")
  expect_equal(combine_programmes(c("unknown", "Lektor 8-13")), "Lektor 8-13")
  expect_equal(combine_programmes(c("unknown", NA)), "unknown")
  expect_equal(combine_programmes(c(NA, "")), "")
})
