# Made-up keys for an institution "x" (as dbh_keys() returns them). records() is in setup.R.
keys <- list(x = tibble::tribble(
  ~key, ~year, ~programme,
  "UTLED4090", 2024L, "Lektor 8-13",
  "SDID4009", 2024L, "MGLU 5-10",
  "GEO3900", 2024L, "Lektor 8-13",
  "MPED4000", 2024L, "other"
))



test_that("signal_course() looks the code up in DBH, then in the alias table", {
  aliases <- tibble::tibble(institution_short = "x", code = "GLU", programme = "unknown")
  nva <- records(course = c("SDID4009", "MPED4000", "GLU", "NOPE123", NA))
  expect_equal(signal_course(nva, keys, aliases), c("MGLU 5-10", "other", "unknown", NA, NA))
})

test_that("signal_course() finds a misspelt code in the alias table, with or without spaces", {
  # HVL: MGUK550 is MGUKØ550 without the Ø, "203 MGUMA550 1" the exam's WISEflow code
  aliases <- tibble::tibble(
    institution_short = "x", code = c("MGUK550", "203 MGUMA550 1"), programme = "MGLU 5-10"
  )
  nva <- records(course = c("MGUK550", "203 MGUMA550 1 "))
  expect_equal(signal_course(nva, keys, aliases), c("MGLU 5-10", "MGLU 5-10"))
})

test_that("signal_brage() gives the programme of the record's handle; NA never matches NA", {
  brage <- tibble::tibble(
    handle = c("11250/1", "11250/2", NA),
    programme = c("MGLU 1-7", NA, "MGLU 5-10")
  )
  nva <- records(handle = c(
    "https://hdl.handle.net/11250/1",
    "https://hdl.handle.net/11250/9||https://hdl.handle.net/11250/2", # several handles
    NA
  ))
  expect_equal(signal_brage(nva, brage), c("MGLU 1-7", "unknown", NA))
})

test_that("programme_from_codes_in_text() finds course codes among the words", {
  text <- c(
    "UTLED4090-25V Masteroppgave.pdf", # a code with a semester
    "SDID4009-Masteroppgave.pdf", # a code at the start of a word
    "Nordmann--MA-thesis--2024--SDID4009.pdf", # and after a hyphen (UiO)
    "MPED4000.pdf", # a code of another programme counts as nothing
    "Bilde 2024.jpg",
    NA
  )
  expect_equal(
    programme_from_codes_in_text(text, rep(2024L, 6), keys$x),
    c("Lektor 8-13", "MGLU 5-10", "MGLU 5-10", NA, NA, NA)
  )
})

test_that("signal_files() reads codes, else programme words, in the file names", {
  nva <- records(file_names = c(
    "SDID4009 Masteroppgave lektor.pdf", # the code beats the word
    "Masteroppgave MGLU 1-7.pdf",
    "Masteroppgave_GLU.pdf",
    "lektor_master.pdf",
    "GLUTEN.pdf"
  ))
  expect_equal(signal_files(nva, keys), c("MGLU 5-10", "MGLU 1-7", "unknown", "Lektor 8-13", NA))
})

test_that("signal_tags() reads codes, else programme names, in the tags", {
  nva <- records(tags = c(
    "GEO 3900||geografi",
    "GEO3900||070||kart", # UiT: the course and the exam number are two tags
    "Lektorutdanning i realfag for trinn 8-13",
    "Grunnskolelærerutdanning 1.-7. trinn",
    "matematikk"
  ))
  expect_equal(signal_tags(nva, keys), c("Lektor 8-13", "Lektor 8-13", "Lektor 8-13", "MGLU 1-7", NA))
})

test_that("signal_description() reads the programme, not a faculty or a supervisor", {
  nva <- records(description = c(
    "Master i grunnskolelærerutdanning 5. - 10. trinn, engelsk. Høgskulen på Vestlandet",
    "Grunnskulelærarutdanning 1-7. Fakultet for lærarutdanning, kultur og idrett",
    "MGBSP550 Institutt for pedagogikk GLU5-10, HVL campus Stord",
    "Masteroppgave for lektorutdanning i samfunnsfag - Nord universitet 2022",
    "Masteroppgave - Lektor i kroppsøving og idrettsfag - 2024",
    "Master i grunnskolelærerutdanning, norskfaget",
    "Master i didaktiske praksiser. Fakultet for lærerutdanning, kultur og idrett",
    "Masteroppgave i teologi. Veileder: Førstelektor i etikk",
    NA
  ))
  expect_equal(signal_description(nva), c("MGLU 5-10", "MGLU 1-7", "MGLU 5-10", "Lektor 8-13", "Lektor 8-13", "unknown", NA, NA, NA))
})

test_that("signal_exam() gives an exam flow the most common answer of the other signals", {
  nva <- records(flow = c("1", "1", "1", "2", "2", "2", "3", "3", NA))
  direct <- c(
    "MGLU 1-7", "MGLU 1-7", NA, # flow 1: the third record gets MGLU 1-7
    "MGLU 1-7", NA, NA, # flow 2: two records have codes of other programmes
    "unknown", "MGLU 5-10", # flow 3: a tie, the known programme wins
    "MGLU 1-7" # no flow
  )
  course_other <- c(FALSE, FALSE, FALSE, FALSE, TRUE, TRUE, FALSE, FALSE, FALSE)
  expect_equal(
    signal_exam(nva, direct, course_other),
    c("MGLU 1-7", "MGLU 1-7", "MGLU 1-7", NA, NA, NA, "MGLU 5-10", "MGLU 5-10", NA)
  )
})

test_that("signal_exam() never overrides a record's own code of another programme", {
  nva <- records(flow = rep("1", 10))
  direct <- c(rep("MGLU 1-7", 9), NA)
  course_other <- c(rep(FALSE, 9), TRUE)
  expect_equal(signal_exam(nva, direct, course_other), c(rep("MGLU 1-7", 9), NA))
})

test_that("signal_exam() does not use an exam that also holds other programmes", {
  nva <- records(flow = rep(c("1", "2"), each = 11))
  direct <- c(rep("MGLU 1-7", 8), NA, NA, NA, rep("MGLU 1-7", 9), NA, NA)
  # Front pages read without finding teacher education: 2 against 8, and 1 against 9
  not_named <- c(rep(FALSE, 8), TRUE, TRUE, FALSE, rep(FALSE, 9), TRUE, FALSE)
  expect_equal(signal_exam(nva, direct, rep(FALSE, 22), not_named)[c(11, 22)], c(NA, "MGLU 1-7"))
})

test_that("signal_exam() accepts 80 % when a thesis in the exam has a teacher-education code", {
  # Three exams of 10 with front pages that do not name teacher education: 2, 2
  # and 3. In the last two, one thesis has the course code (UiA's IDR509).
  nva <- records(flow = rep(c("1", "2", "3"), each = 10))
  direct <- c(rep(c(rep("MGLU 1-7", 8), NA, NA), 2), rep("MGLU 1-7", 7), NA, NA, NA)
  not_named <- is.na(direct)
  coded <- rep(FALSE, 30)
  coded[c(11, 21)] <- TRUE
  other <- rep(FALSE, 30)
  expect_equal(signal_exam(nva, direct, other, not_named, coded)[c(10, 20, 30)], c(NA, "MGLU 1-7", NA))
  # The course code of another programme counts as before: 90 % is needed
  other[20] <- TRUE
  expect_equal(signal_exam(nva, direct, other, not_named, coded)[19], NA_character_)
})

test_that("signal_exam() gives a mixed exam no level", {
  nva <- records(flow = rep(c("1", "2"), each = 11))
  direct <- c(rep("MGLU 1-7", 6), rep("MGLU 5-10", 4), NA, rep("MGLU 1-7", 9), "MGLU 5-10", NA) # 60 %, 90 %
  expect_equal(signal_exam(nva, direct, rep(FALSE, 22))[c(11, 22)], c("unknown", "MGLU 1-7"))
})
