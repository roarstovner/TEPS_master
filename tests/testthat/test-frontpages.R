# Made-up keys, as dbh_keys() returns them.
keys <- tibble::tribble(
  ~key, ~year, ~programme,
  "AVH5055", 2024L, "Lektor 8-13",
  "AVH5050", 2024L, "other",
  "MLREAL", 2024L, "Lektor 8-13"
)
# Made-up names of thesis courses, as dbh_thesis_names() returns them.
names <- tibble::tribble(
  ~name, ~year, ~programme,
  "krle", 2024L, "MGLU 1-7",
  "samfunnsfag", 2024L, "unknown",
  "norskdidaktikk", 2024L, "other", # two-year masters have it too
  "matematikkdidaktikk", 2024L, "Lektor 8-13"
)
programme <- function(text, ...) programme_from_frontpage(text, rep(2024L, length(text)), keys, names, ...)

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
      "Grunnskulelærarutdanning 5.–10. trinn",
      "Studieprogram: Grunnskoleutdanning 1-7",
      "MA-thesis in English. Teacher Education 1-7. Department of Education",
      "MASTEROPPGAVE M1GLU21H Mai 2026", # OsloMet's class code
      "MASTEROPPGAVE M5GLU Mai 2024"
    )),
    c("MGLU 5-10", "MGLU 1-7", "MGLU 1-7", "MGLU 1-7", "MGLU 5-10", "MGLU 5-10", "MGLU 1-7", "MGLU 1-7", "MGLU 1-7", "MGLU 5-10")
  )
})

test_that("lektor education counts on the first page, not where a later page only mentions it", {
  expect_equal(
    programme(c(
      "Masteroppgave i Lektorutdanning i geografi for trinn 8 - 13",
      "Masteroppgave i nordisk for lektorstudenter",
      "Integrated Teacher Programme in Science and Mathematics",
      "Masteroppgave i historie\fStudenter på lektorprogrammet ble intervjuet",
      "Master Thesis, 2026. Advanced Teacher Education for levels 8-13 – English",
      "Lektor Degree in Education for Grades 8-13 – History",
      "5-year Lecturer Education in Language and Literature (English)", # INN
      "Master’s thesis in History with Teacher Education Supervisor: A", # NTNU
      "Lector program: Chemistry and Mathematics 30 credits" # UiO
    )),
    c("Lektor 8-13", "Lektor 8-13", "Lektor 8-13", NA, "Lektor 8-13", "Lektor 8-13", "Lektor 8-13", "Lektor 8-13", "Lektor 8-13")
  )
})

test_that("\"Lektor\" alone counts where the page gives the programme", {
  expect_equal(
    programme(c(
      "Masteroppgave i Lektor i nordisk Veileder: A", # NTNU
      "Masteroppgave i Lektor historie Veileder: A",
      "Masteroppgave i Idrettsvitenskap, Lektor i kroppsøving og idrettsfag Veileder: A",
      "Master’s thesis in Lektor i Statsvitenskap Supervisor: A",
      "Masteroppgave i sosiologi, Lektorutanning i samfunnsfag", # a typing error
      "MASTEROPPGAVE Studieprogram/spesialisering: Lektor i Realfag med fordypning i Vårsemesteret, 2022", # UiS
      "Studieprogram: Høstsemesteret, 2022 Lektor 8.-13. humanistiske fag, Nordisk",
      "Studieprogram: Historie Lektor Vårsemesteret, 2023",
      "Study programme / specialisation: The spring semester, 2023 Lektor realfag, 8. -13."
    )),
    rep("Lektor 8-13", 9)
  )
})

test_that("a supervisor, a title or a preface with the word \"lektor\" does not count", {
  expect_equal(
    programme(c(
      "Masteroppgave i teologi Veileder: lektor A",
      "Masteroppgave i teologi Veileder: Førstelektor i praktisk teologi",
      "Studieprogram: Teologi Forfatter: A Veileder: Universitetslektor i sjelesorg",
      "Å være lektor i videregående skole Masteroppgave i pedagogikk",
      "Masteroppgave i pedagogikk\fNå skal det bli godt å få være lektor med opprykk"
    )),
    rep(NA_character_, 5)
  )
})

test_that("LUPE is named in full", {
  expect_equal(programme("Masteroppgave i lærerutdanning i praktiske og estetiske fag for trinn 1-13, kroppsøving og idrettsfag"), "LUPE")
})

test_that("a name listed for the institution gives its programme, \"other\" for a two-year master", {
  listed <- tibble::tibble(name = c("skolerettet utdanningsvitenskap", "Masteroppgave i kroppsøving og idrettsfag"), programme = c("other", "LUPE"))
  expect_equal(
    programme(c(
      "MASTEROPPGAVE Masterstudium i skolerettet utdanningsvitenskap",
      "MASTEROPPGAVE M1GLU Masterstudium i skolerettet utdanningsvitenskap", # the five-year programme is named too
      "Masteroppgave i kroppsøving og idrettsfag Institutt for lærerutdanning",
      "Elevers lesing\fHun tok en master i skolerettet utdanningsvitenskap" # only a later page mentions it
    ), listed = listed),
    c("other", "MGLU 1-7", "LUPE", NA)
  )
  expect_equal(programme("Masteroppgave i kroppsøving og idrettsfag"), NA_character_) # not listed for other institutions
})

test_that("a listed two-year master on the first page outweighs a code and the second page", {
  listed <- tibble::tibble(name = c("Master i tilpasset opplæring", "Erfaringsbasert master"), programme = "other")
  expect_equal(
    programme(c(
      "Masteroppgave Master i tilpasset opplæring\fForord Våren 2020 var jeg ferdig utdannet grunnskolelærer for 1.-7.trinn", # INN: a teacher who went on to the two-year master
      "AVH5055: Masteroppgave Erfaringsbasert master i kirkelig undervisning", # MF
      "AVH5055: Masteroppgave"
    ), listed = listed),
    c("other", "other", "Lektor 8-13")
  )
})

test_that("a shared thesis course gives \"unknown\", and the page can give the level", {
  uit_keys <- tibble::tibble(key = "LER-3911", year = 2024L, programme = "unknown") # UiT: used by 1-7 and 5-10
  expect_equal(
    programme_from_frontpage(c(
      "Masteroppgave i norskdidaktikk, LER-3911, mai 2024",
      "Masteroppgave i grunnskolelærerutdanningen 1-7, LER-3911-1, mai 2024",
      "Masteroppgave i norskdidaktikk 5. – 10. trinn mai 2024 Ler-3911"
    ), rep(2024L, 3), uit_keys, no_thesis_names),
    c("unknown", "MGLU 1-7", "MGLU 5-10")
  )
})

test_that("primary teacher education without a level is \"unknown\"", {
  expect_equal(programme("Masteroppgave i grunnskolelærerutdanningen"), "unknown")
})

test_that("a subject or a department is not enough", {
  expect_equal(
    programme(c(
      "Masteroppgave i norskdidaktikk 1.-7. trinn. Institutt for lærerutdanning",
      "Institutt for grunnskolelærerutdanning, idrett og spesialpedagogikk",
      "Master i spesialpedagogikk. Fakultet for lærerutdanninger og språk",
      "Masteroppgave i historie. Profesjonsrettet master med integrert praktisk-pedagogisk utdanning", # two years
      NA
    )),
    c(NA_character_, NA, NA, NA, NA)
  )
})

test_that("front pages are read for theses without a known level and with an open PDF, in the listed units", {
  units <- tibble::tibble(institution_short = c("a", "b", "d"), unit = c(NA, "194.67.80", NA), from_year = c(NA, NA, "2024"), courses = NA_character_)
  classified <- tibble::tribble(
    ~nva_id, ~institution_short, ~year, ~signal_course, ~files, ~creator_affiliations,
    "r1", "a", 2023L, NA, "Oppgave.pdf <OpenFile>", NA, # the whole institution is listed
    "r2", "a", 2023L, "MGLU 1-7", "Oppgave.pdf <OpenFile>", NA, # the level is known
    "r3", "a", 2023L, NA, "Oppgave.pdf <HiddenFile>", NA, # no open PDF
    "r4", "a", 2021L, NA, "Oppgave.pdf <OpenFile>", NA, # before the period
    "r5", "b", 2023L, "unknown", "Oppgave.pdf <OpenFile>", "194.1.0.0=Andre||194.67.80.0=Lærerutdanning",
    "r6", "b", 2023L, NA, "Oppgave.pdf <OpenFile>", "194.67.8.0=En annen enhet",
    "r7", "c", 2023L, NA, "Oppgave.pdf <OpenFile>", NA, # the institution is not listed
    "r8", "a", 2023L, NA, "Oppgave.pdf <OpenFile>", NA, # has the code of another programme
    "r9", "d", 2023L, NA, "Oppgave.pdf <OpenFile>", NA, # this institution is read from 2024
    "r10", "d", 2024L, NA, "Oppgave.pdf <OpenFile>", NA
  ) |>
    mutate(course_other = nva_id == "r8", course = NA_character_, abstract = NA_character_, signal_files = NA_character_, signal_tags = NA_character_, signal_description = NA_character_, signal_brage = NA_character_)
  expect_equal(frontpage_candidates(classified, units)$nva_id, c("r1", "r5", "r10"))
})

test_that("where courses are listed, only their theses are read, although DBH has them under another programme", {
  units <- tibble::tibble(institution_short = "uib", unit = NA, from_year = NA, courses = "NOLISP350;RELV350")
  classified <- tibble::tibble(
    nva_id = paste0("r", 1:4), institution_short = "uib", year = 2023L, files = "Oppgave.pdf <OpenFile>",
    course = c("NOLISP350", "RELV350", "JUS399", NA), course_other = c(TRUE, TRUE, TRUE, FALSE),
    creator_affiliations = NA_character_, abstract = NA_character_, signal_course = NA_character_, signal_files = NA_character_,
    signal_tags = NA_character_, signal_description = NA_character_, signal_brage = NA_character_
  )
  expect_equal(frontpage_candidates(classified, units)$nva_id, c("r1", "r2"))
})

test_that("a listed course is read also when its code gives the level (HIS4095L at UiO)", {
  units <- tibble::tibble(institution_short = "uio", unit = c(NA, "185.14.31"), from_year = NA, courses = c("HIS4095L", NA))
  classified <- tibble::tibble(
    nva_id = paste0("r", 1:2), institution_short = "uio", year = 2026L, files = "Oppgave.pdf <OpenFile>",
    course = c("HIS4095L", "HIS4090L"), course_other = FALSE, creator_affiliations = "185.14.31.20=Historie",
    abstract = NA_character_, signal_course = "Lektor 8-13", signal_files = NA_character_,
    signal_tags = NA_character_, signal_description = NA_character_, signal_brage = NA_character_
  )
  expect_equal(frontpage_candidates(classified, units)$nva_id, "r1")
})

test_that("the two-year master with PPU on the cover counts more than a lektor course code", {
  keys <- tibble::tibble(key = "HIS4095L", year = 2026L, programme = "Lektor 8-13")
  listed <- tibble::tibble(name = "Profesjonsrettet master med integrert praktisk", programme = "other")
  cover <- c(
    "HIS4095L – Masteroppgave i historie for lektorprogrammet Profesjonsrettet master med integrert praktisk-pedagogisk utdanning",
    "HIS4095L – Masteroppgave i historie for lektorprogrammet"
  )
  expect_equal(programme_from_frontpage(cover, 2026, keys, listed = listed), c("other", "Lektor 8-13"))
})

test_that("a programme code without digits counts in capitals, as a word of its own", {
  expect_equal(programme(c("Master’s thesis in MLREAL Supervisor: A", "MLREALFAG", "mlreal")), c("Lektor 8-13", NA, NA))
})

test_that("the name of a thesis course counts if only teacher education has it", {
  expect_equal(
    programme(c(
      "Masteroppgave i KRLE Veileder: A",
      "Masteroppgave i samfunnsfag NTNU", # a shared course: the level is not known
      "Masteroppgave i samfunnsfagdidaktikk", # another course
      "Masteroppgave i samfunnsfag og historie", # another course
      "Masteroppgave i norskdidaktikk Veileder: A",
      "Elevers holdninger Matematikkdidaktikk 30 studiepoeng",
      "Elevers holdninger til matematikkdidaktikk"
    )),
    c("MGLU 1-7", "unknown", NA, NA, NA, "Lektor 8-13", NA)
  )
})

test_that("a preface that ends five years of teacher education counts", {
  cover <- "Masteroppgave i norskdidaktikk\f"
  expect_equal(
    programme(paste0(cover, c(
      "Denne masteroppgaven avslutter fem år ved lærerutdanningen.",
      "slutten på vårt femårige masterstudium ved grunnskolelærerutdanningen på NTNU",
      "slutten på fem år i Trondheim og på lektorutdanninga ved NTNU",
      "Takk for fem fine år i Trondheim. Lærerutdanningen har mange studenter.", # not the same sentence
      "Etter fem år på barnehagelærerutdanningen",
      "Fem lærere på lærerutdanningen ble intervjuet",
      "Etter fem fantastiske og lærerike år i grunnskolelærerutdanningen 5-10 ved NTNU"
    ))),
    c("unknown", "unknown", "Lektor 8-13", NA, NA, NA, "MGLU 5-10")
  )
})

test_that("a preface where the author belongs to the lektor programme counts", {
  expect_equal(
    programme(paste0("Masteroppgave\f", c(
      "Oppgaven er levert inn som en del av programspesialiseringen Matematikk under Lektorprogrammet",
      "Jeg vil takke mine medstudenter på lektorstudiet",
      "Jeg følte meg ikke hjemme i emner med lektorstudenter", # not the author's own programme
      "En rent faglig grad heller enn et lektorprogram"
    ))),
    c("Lektor 8-13", "Lektor 8-13", NA, NA)
  )
})

test_that("the preface can add a level to \"unknown\", but not make it lektor", {
  cover <- "Masteroppgave i samfunnsfag Veileder: A\fForord. " # a thesis course of MGLU only
  expect_equal(programme(paste0(cover, "Fem år på grunnskolelærerutdanningen 5.-10. trinn er over.")), "MGLU 5-10")
  expect_equal(programme(paste0(cover, "Fem år på lektorutdanningen er over.")), "unknown") # some MGLU students say so
})

test_that("a subject with a level gives the level of a thesis known to be teacher education", {
  text <- "Masteroppgave i norskdidaktikk 1.-7. trinn Veileder: A"
  expect_equal(programme(text), NA_character_)
  expect_equal(programme(text, teacher_ed = TRUE), "MGLU 1-7")
  expect_equal(programme(paste0(text, "\fEtter fem år på lærerutdanningen")), "MGLU 1-7")
  expect_equal(programme(paste0(text, "\fEtter fem år på lektorutdanningen")), "MGLU 1-7")
})

test_that("English names of lektor education count, also at UiO", {
  expect_equal(
    programme(c(
      "MA Thesis in English literature, Secondary Teacher Training, 30 credits",
      "Secondary Teacher Programme Department of Literature",
      "Department of Teacher Education and School Research"
    )),
    c("Lektor 8-13", "Lektor 8-13", NA)
  )
})

test_that("a later title page counts like the first page, but not an ordinary page", {
  expect_equal(
    programme(c(
      "Elevers lesing Kari Nordmann\f\fMASTER'S THESIS Study programme: Advanced Teacher Education for levels 8-13", # UiS
      "Bitch\f\fLanguage studies with teacher education Submission date: May 2022", # NTNU
      "Elevers lesing\f\fInformantene har gått på en lektorutdanning"
    )),
    c("Lektor 8-13", "Lektor 8-13", NA)
  )
})

test_that("the semester in the middle of the programme (UiS's form) does not hide it", {
  expect_equal(
    programme(c(
      "Study programme: Advanced teacher Spring term, 2022 education for levels 8-13",
      "Studieprogram: Grunnskolelærer for trinn 5 - Vårsemesteret, 2022 10"
    )),
    c("Lektor 8-13", "MGLU 5-10")
  )
})

test_that("a level in brackets counts, but not a form that is not filled in", {
  expect_equal(programme(c("Teacher Education [1-7]", "Teacher Education [1-7/ 5-10]", "Thesis in Teacher Education Year 1.-7")), c("MGLU 1-7", NA, "MGLU 1-7"))
})

test_that("codes with a space, a stray hyphen or mathematical letters are read", {
  expect_equal(
    programme(c("AVH 5055 Masteroppgave", "Course code: AVH- 5055", "Master i historie...AVH5055...Mai 2024", "\U0001D434\U0001D449\U0001D43B5055")),
    rep("Lektor 8-13", 4)
  )
})

test_that("a lektor code without digits counts on later pages too", {
  expect_equal(programme("Master's thesis in Biology\fPreface. A part of my teacher education (MLREAL) at NTNU"), "Lektor 8-13")
})

test_that("a preface that ends primary teacher education now counts without \"fem år\"", {
  expect_equal(
    programme(paste0("Masteroppgave i norskdidaktikk\f", c(
      "Denne masteroppgaven markerer slutten på grunnskolelærerutdanningen ved NTNU",
      "markerer slutten på mitt studieløp som grunnskolelærer 1.-7. trinn",
      "Denne masteroppgåva markerer slutten på mi tid ved Grunnskulelærarutdanninga",
      "slutten på mine fem år på grunnskolelærer-\n utdanningen", # divided at the end of the line
      "jeg avslutter med dette grunnskoleutdanningen for 5.-10. trinn",
      "Jeg avsluttet grunnskolelærerutdanningen i 2018", # an earlier degree
      "Utvalget er studenter ved grunnskolelærerutdanningen"
    ))),
    c("unknown", "MGLU 1-7", "unknown", "unknown", "MGLU 5-10", NA, NA)
  )
})

test_that("a preface where the author writes as a lektor student counts", {
  expect_equal(
    programme(paste0("Masteroppgave\f", c(
      "slutten på et femårig lektorløp ved NTNU",
      "Nå som jeg skriver mine siste ord som lektorstudent",
      "Oppgaven er skrevet under lektorutdanning i realfag",
      "This thesis concludes my Master's degree in Natural Science with Teacher Education",
      "Informantene var lektorstudenter"
    ))),
    c(rep("Lektor 8-13", 4), NA)
  )
})

test_that("a preface that ends further education for teachers gives \"other\"", {
  uit_keys <- tibble::tibble(key = "LER-3903", year = 2024L, programme = "unknown")
  expect_equal(
    programme_from_frontpage(paste0("Masteroppgave i matematikkdidaktikk, LER-3903\f", c(
      "markerer avslutningen på vår videreutdanning som lærere ved UiT",
      "setter punktum for min videreutdanning",
      "markerer slutten på fem år. Mange lærere tar videreutdanning" # not the same sentence
    )), rep(2024L, 3), uit_keys, no_thesis_names),
    c("other", "other", "unknown")
  )
})

test_that("only theses that rest on Brage or their exam, with an open PDF, are checked for two-year masters", {
  masters <- tibble::tibble(
    id = paste0("r", 1:5), has_pdf = c(TRUE, TRUE, TRUE, FALSE, TRUE),
    evidence = c("brage", "exam", "brage+exam", "brage", "course+brage")
  )
  expect_equal(two_year_candidates(masters)$id, c("r1", "r2", "r3"))
})

test_that("a front page that points to another programme is quoted", {
  quote <- \(text) other_programme_quote(text, rep(2024L, length(text)), keys)
  expect_match(quote("Studieprogram: Master i Design, kunst og håndverk"), "Master i Design, kunst og håndverk")
  expect_match(quote("Master thesis 2024 Master in English and Literacy Studies"), "Master in English and Literacy Studies")
  expect_match(quote("Tiltaksarbeid\f\fDenne oppgaven markerer avslutningen på masterstudie i tilpasset opplæring"), "masterstudie i tilpasset opplæring")
  expect_equal(quote("AVH5050: Tekst og tolkning"), "code AVH5050") # DBH has it under another programme
})

test_that("a subject, or a code of teacher education, does not point to another programme", {
  quote <- \(text) other_programme_quote(text, rep(2024L, length(text)), keys)
  expect_equal(
    quote(c("Masteroppgave i nordisk Veileder: A", "Master’s thesis in English Literature", "Master thesis in History", "AVH5055: Masteroppgave", "")),
    rep(NA_character_, 5)
  )
})

test_that("a break from further education, or to educate teachers further, does not end further education", {
  cover <- "Masteroppgave i norskdidaktikk\f"
  expect_equal(
    programme(paste0(cover, c(
      "Denne masteroppgaven markerer slutten på min videreutdanning som lærer",
      "Etter to år med videreutdanning har jeg nå fullført min masteroppgave",
      "Det blir noen år med pause fra videreutdanning og andre studier",
      "Hun avslutter studien med at det å videreutdanne lærere kan være viktig"
    ))),
    c("other", "other", NA, NA)
  )
})

test_that("a title page that names MGLU with a level outweighs a sentence about further education", {
  expect_equal(
    programme(c(
      "MASTEROPPGAVE M1GLU18H Mai 2023\fForord Oppgaven markerer slutten på min videreutdanning",
      "Masteroppgave i norskdidaktikk\fForord Oppgaven markerer slutten på min videreutdanning"
    )),
    c("MGLU 1-7", "other")
  )
})

test_that("five years and the end of the time as a teacher student count in two sentences", {
  year_2023 <- \(text) programme_from_frontpage(text, 2023, no_keys)
  expect_equal(year_2023("Forord Denne masteroppgaven markerer avslutningen på min tid som lærerstudent. De fem årene ved NTNU har vært fine."), "unknown")
  expect_equal(year_2023("Forord Fem år har gått fort. Da var masteren levert og vi avslutter det siste kapittelet i lærerutdanninga."), "unknown")
  expect_equal(year_2023("Forord Da var fem år på lærerskolen tilbakelagt."), "unknown")
  # the name of the department, other kinds of teachers, and no five years
  expect_equal(year_2023("Institutt for lærerutdanning Forord Denne masteroppgaven markerer slutten på fem år som student i Trondheim."), NA_character_)
  expect_equal(year_2023("Forord Masteroppgaven markerer slutten på en reise som startet for fem år siden, da jeg startet på yrkesfaglærerutdanningen."), NA_character_)
  expect_equal(year_2023("Forord Etter fem år er vi ferdig med barnehagelærerutdanningen og masterstudiet."), NA_character_)
  expect_equal(year_2023("Forord Oppgaven markerer slutten på min tid som lærerstudent."), NA_character_)
})

test_that("an author who writes as a lektor student or future lektor counts, but not one who thanks them", {
  year_2024 <- \(text) programme_from_frontpage(text, 2024, no_keys)
  expect_equal(year_2024("Forord Som en kommende lektor med et stort hjerte for lingvistikk, har dette vært lærerikt."), "Lektor 8-13")
  expect_equal(year_2024("Innledning Som lektorstudent med religionsvitenskap som masterfag møter jeg feltet gjennom egne erfaringer."), "Lektor 8-13")
  expect_equal(year_2024("Forord Av lektorstudentene må jeg gi en takk til Lisa og John."), NA_character_)
  expect_equal(year_2024("Forord Etter mange år som lektor i skolen ville jeg lære mer."), NA_character_)
})

test_that("a listed name can count on all pages, with a number of credits, or up to a year", {
  listed <- tibble(
    name = c("Relevans for lektoryrket", "PRANO", "English didactics"),
    programme = c("Lektor 8-13", "unknown", "Lektor 8-13"),
    pages = c("all", "all", NA), credits = c(NA, NA, "30"), to_year = c(NA, NA, "2024")
  )
  from_list <- \(text, year = 2024) programme_from_frontpage(text, year, no_keys, listed = listed)
  expect_equal(from_list("Masteroppgave i nordisk\fSammendrag\fInnhold 5 Relevans for lektoryrket ..... 56"), "Lektor 8-13")
  # the level from the first page is added to "unknown"
  expect_equal(from_list("Masteroppgave i norskdidaktikk 5.-10. trinn\fForord Takk til PRANO-gruppa."), "MGLU 5-10")
  expect_equal(from_list("Master's thesis in English\fSeries such as The Sopranos"), NA_character_)
  expect_equal(from_list("English didactics Credits: 30"), "Lektor 8-13")
  expect_equal(from_list("English didactics 30 credits"), "Lektor 8-13")
  expect_equal(from_list("English didactics 60 credits"), NA_character_)
  expect_equal(from_list("English didactics Credits: 30", year = 2025), NA_character_)
})
