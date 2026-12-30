test_that("nva_prepare() gives a co-affiliated record to its publisher and finds the exam flow", {
  institutions <- tibble::tibble(institution_short = c("a", "b"), publisher_ids = c("PUB-A", "PUB-B;PUB-B2"))
  nva <- tibble::tibble(
    institution_short = c("a", "b", "b"),
    nva_id = c("r1", "r1", "r2"), # r1 was found under both a and b
    publisher_id = c("PUB-B2", "PUB-B2", NA),
    exam_id = c(NA, NA, "no.x:wiseflow:7111458:59124710"),
    files = c(rep("dublin_core.xml <HiddenFile>||Masteroppgave GLU.pdf <OpenFile>", 2), NA)
  )
  out <- nva_prepare(nva, institutions)
  expect_equal(out$institution_short, c("b", "b"))
  expect_equal(out$flow, c(NA, "7111458"))
  expect_equal(out$file_names, c("Masteroppgave GLU.pdf ", NA))
})

test_that("classify_nva() combines the signals: any hit is teacher education, the course decides first", {
  keys <- list(x = tibble::tibble(key = c("MGLU4100", "MPED4000"), year = 2024L, programme = c("MGLU 1-7", "other")))
  aliases <- tibble::tibble(institution_short = character(), code = character(), programme = character())
  brage <- tibble::tibble(handle = c("11250/1", "11250/2"), programme = c("MGLU 5-10", NA))
  nva <- tibble::tibble(
    nva_id = paste0("r", 1:5), institution_short = "x", year = 2024L,
    course = c("MGLU4100", NA, NA, "MPED4000", "MPED4000"),
    handle = c("11250/1", "11250/2", NA, NA, NA),
    file_names = NA_character_, tags = NA_character_, description = NA_character_, flow = NA_character_
  )
  # r5: the code is of another programme, but the front page names the programme
  frontpages <- tibble::tibble(nva_id = "r5", programme = "Lektor 8-13")
  out <- classify_nva(nva, keys, aliases, brage, frontpages)
  expect_equal(out$teacher_ed, c(TRUE, TRUE, FALSE, FALSE, TRUE))
  expect_equal(out$programme, c("MGLU 1-7", NA, NA, NA, "Lektor 8-13")) # r2: teacher education, programme unknown
  expect_equal(out$evidence, c("course+brage", "brage", NA, NA, "frontpage"))
})

test_that("a front page that names a two-year master outweighs the other signals", {
  no_keys <- list(x = tibble::tibble(key = character(), year = integer(), programme = character()))
  aliases <- tibble::tibble(institution_short = "x", code = "GLU", programme = "unknown")
  brage <- tibble::tibble(handle = c("11250/1", "11250/2"), programme = c(NA, "MGLU 1-7"))
  nva <- tibble::tibble(
    nva_id = paste0("r", 1:3), institution_short = "x", year = 2024L,
    course = c(NA, NA, "GLU"), handle = c("11250/1", "11250/2", NA),
    file_names = NA_character_, tags = NA_character_, description = NA_character_, flow = c("1", "1", "2")
  )
  # r1: the Brage collection also holds two-year masters
  frontpages <- tibble::tibble(nva_id = c("r1", "r3"), programme = c("other", "other"))
  out <- classify_nva(nva, no_keys, aliases, brage, frontpages)
  expect_equal(out$teacher_ed, c(FALSE, TRUE, FALSE))
  expect_equal(out$programme, c(NA, "MGLU 1-7", NA))
  expect_equal(out$evidence, c(NA, "brage", NA)) # r2 gets nothing from the exam it shares with r1
})

test_that("an exam where the front pages name only two-year masters outweighs the Brage collection", {
  no_keys <- list(x = tibble::tibble(key = character(), year = integer(), programme = character()))
  aliases <- tibble::tibble(institution_short = "x", code = "GLU", programme = "unknown")
  brage <- tibble::tibble(handle = "11250/1", programme = NA_character_)
  # Exam 1: five front pages name a two-year master, r6 is only in the Brage
  # collection. Exam 2: the same, but r13 has a code of teacher education.
  # Exam 3: only four such front pages.
  nva <- tibble::tibble(
    nva_id = paste0("r", 1:18), institution_short = "x", year = 2024L,
    course = if_else(nva_id == "r13", "GLU", NA), handle = if_else(nva_id %in% c("r6", "r12", "r18"), "11250/1", NA),
    file_names = NA_character_, tags = NA_character_, description = NA_character_, flow = rep(c("1", "2", "3"), c(6, 7, 5))
  )
  frontpages <- tibble::tibble(nva_id = paste0("r", c(1:5, 7:11, 14:17)), programme = "other")
  out <- classify_nva(nva, no_keys, aliases, brage, frontpages)
  expect_equal(out$nva_id[out$teacher_ed], c("r12", "r13", "r18"))
})

test_that("the exam does not count for a thesis that is held back, but other evidence does", {
  keys <- list(x = tibble::tibble(key = "MGLU4100", year = 2024L, programme = "MGLU 1-7"))
  aliases <- tibble::tibble(institution_short = character(), code = character(), programme = character())
  brage <- tibble::tibble(handle = character(), programme = character())
  nva <- tibble::tibble(
    nva_id = paste0("r", 1:4), institution_short = "x", year = 2024L, course = c("MGLU4100", NA, NA, "MGLU4100"),
    handle = NA_character_, file_names = NA_character_, tags = NA_character_, description = NA_character_, flow = "1"
  )
  frontpages <- tibble::tibble(nva_id = character(), programme = character())
  out <- classify_nva(nva, keys, aliases, brage, frontpages, held_back = c("r3", "r4"))
  expect_equal(out$evidence, c("course+exam", "exam", NA, "course"))
})
