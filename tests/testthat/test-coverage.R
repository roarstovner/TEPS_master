test_that("nva_exam_check() lists theses that only an exam close to the limit identifies", {
  classified <- records(
    flow = c("1", "1", "2", "3"),
    evidence = c("exam", "course+exam", "exam", NA),
    exam_share = c(0.83, 0.83, 0.95, 0.5),
    programme = "MGLU 1-7", title = "A title"
  )
  # r2 has a code of its own, r3's exam is far from the limit, r4 is not included
  expect_equal(nva_exam_check(classified)$url, "https://nva.sikt.no/registration/r1")
})

test_that("exam_share() counts what is known about the exam", {
  # 3 teacher education, 1 silent front page, 1 with another programme's code, 1 not known
  nva <- records(flow = c(rep("1", 6), NA))
  direct <- c(rep("MGLU 1-7", 3), rep(NA, 4))
  not_named <- c(rep(FALSE, 3), TRUE, rep(FALSE, 3))
  other <- c(rep(FALSE, 4), TRUE, FALSE, FALSE)
  expect_equal(exam_share(nva, direct, other, not_named), c(rep(0.6, 6), NA))
})
