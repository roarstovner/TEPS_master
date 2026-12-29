# The front page of a thesis PDF often names the programme ("Masteroppgave i
# GLU 5-10 med fordypning i matematikk", "Lektorprogram i KRLE") or the course.
# Here: read the first pages from NVA, and find the programme in their text.
# data-raw/nva_frontpages.R uses these and writes data/nva_frontpages.csv,
# which signal_frontpage() (R/signals.R) reads. methods.qmd, "Identifying the
# theses in NVA".

# The text of the first ten pages of the thesis PDF of one NVA record. The PDF
# is deleted at once. Returns one row: nva_id, file, text, status ("ok",
# "no pdf" or "error: ...").
read_frontpage <- function(id, pages = 10) {
  row <- function(status, file = NA_character_, text = NA_character_) {
    tibble::tibble(nva_id = id, file = file, text = text, status = status)
  }
  tryCatch({
    files <- nva::nva_publication_files(id) |>
      filter(str_detect(mime_type, "pdf"), downloadable) |>
      arrange(desc(size)) # the largest is the thesis, not an attachment
    if (nrow(files) == 0) return(row("no pdf"))
    pdf <- tempfile(fileext = ".pdf")
    on.exit(unlink(pdf))
    nva::nva_download_file(id, files$id[1], pdf, overwrite = TRUE)
    text <- system2("pdftotext", c("-l", pages, "-layout", shQuote(pdf), "-"), stdout = TRUE, stderr = FALSE)
    row("ok", files$name[1], paste(text, collapse = "\n"))
  }, error = \(e) row(paste("error:", conditionMessage(e))))
}

# The records whose front page is worth reading: from 2022, not identified by the
# other signals or without a level from them (a shared course, or only the
# exam), without the course code of another programme, with an open PDF, and
# from a unit in units
# (data-raw/nva_frontpage_units.csv: institution_short, unit, from_year; an
# empty unit is the whole institution, "194.67.80" also covers the units below
# it; an empty from_year is 2022).
# classified comes from classify_nva() without front pages.
frontpage_candidates <- function(classified, units) {
  units <- units |> mutate(from_year = coalesce(as.integer(from_year), 2022L))
  affiliations <- coalesce(classified$creator_affiliations, "")
  in_units <- pmap_lgl(list(classified$institution_short, classified$year, affiliations), \(i, year, affiliations) {
    unit <- units$unit[units$institution_short == i & units$from_year <= year]
    any(is.na(unit)) || any(str_detect(paste0("||", affiliations), fixed(paste0("||", unit, "."))))
  })
  has_level <- \(x) x %in% programme_labels
  level_known <- has_level(classified$signal_course) | has_level(classified$signal_files) |
    has_level(classified$signal_tags) | has_level(classified$signal_brage)
  classified |>
    filter(in_units, !level_known, !course_other, year >= 2022, has_open_pdf(files), is.na(embargo_date(abstract)))
}

# Read the records in ids that are not in the cache file yet, and those that
# gave an error last time. The cache is saved for every 25 records, so a
# stopped run can go on where it was.
read_frontpages <- function(ids, cache, wait = 0.5) {
  done <- if (file.exists(cache)) readRDS(cache) |> filter(!str_starts(status, "error"))
  todo <- setdiff(ids, done$nva_id)
  message(length(todo), " front pages to read, ", length(ids) - length(todo), " in the cache")
  for (batch in split(todo, ceiling(seq_along(todo) / 25))) {
    new <- map(batch, \(id) {
      Sys.sleep(wait) # be gentle with NVA
      read_frontpage(id)
    })
    done <- bind_rows(done, new)
    saveRDS(done, cache)
    message(format(Sys.time(), "%H:%M"), " ", sum(todo %in% done$nva_id), "/", length(todo))
  }
  done |> filter(nva_id %in% ids)
}

# The programme a front page names, or NA. text is the first pages, with a form
# feed between them; year, keys (R/dbh_codes.R) and names (dbh_thesis_names())
# are for the course codes and course names. teacher_ed is TRUE for a thesis
# another signal has identified, where only the level is missing. listed is the
# institution's rows in data-raw/nva_frontpage_names.csv (name, programme). In
# this order:
#   1. primary teacher education with a level ("Grunnskolelærerutdanning
#      5.-10. trinn", "GLU 1-7", OsloMet's class codes "M1GLU21H", "M5GLU");
#   2. a course or programme code of teacher education ("AVH5055", "MLREAL");
#   3. on the first page: lektor education, also in English ("Natural Science
#      with Teacher Education" at NTNU), or only "Lektor" where the page gives
#      the programme ("Masteroppgave i Lektor i nordisk", "Studieprogram: Lektor
#      i realfag"), or "lærerutdanning i praktiske og estetiske fag" (LUPE);
#   4. on the first page: a name listed for the institution. It can be a
#      two-year master ("skolerettet utdanningsvitenskap" at OsloMet), which
#      gives "other": the thesis is then not five-year teacher education,
#      whatever the other signals say. Such a name comes before all of the
#      above, unless the first page itself has the level (1): the preface of a
#      two-year master may tell of an earlier teacher education;
#   5. on the first page: the name of a thesis course that only teacher
#      education has ("Masteroppgave i KRLE" at NTNU);
#   6. on the first page: primary teacher education without a level ("unknown");
#   7. a preface that says the author ends five years of teacher education, or
#      belongs to the lektor programme.
# If that gives "unknown", the preface or the subject can add the level.
# Later pages often only talk about a programme, so 3 to 6 are not read
# there. A subject that two-year masters use too ("Masteroppgave i
# norskdidaktikk" at NTNU) or a department is not enough. "Master med integrert
# praktisk-pedagogisk utdanning" is a two-year programme and counts as nothing.
programme_from_frontpage <- function(text, year, keys, names = no_thesis_names, teacher_ed = FALSE, listed = no_listed_names) {
  first_page <- str_squish(str_extract(text, "^[^\\f]*"))
  two_pages <- str_extract(text, "^[^\\f]*(\\f[^\\f]*)?")
  one_line <- str_squish(str_replace_all(two_pages, "\\f", " "))

  glu <- "(g?runnsk[ou]le(l(æ|ae)r[ea]r?)?\\w*|(?<![A-Za-z])M?A?GLU|primary (school |and lower secondary )?(school )?teacher education|(masteroppg\\w+|master) i l(æ|ae)r[ea]rutdanning)[^0-9]{0,30}"
  teacher_education <- "teacher education,? ?(for )?(years |grades |levels )?" # "Teacher Education 1-7": the level must follow at once
  level_patterns <- c(
    "MGLU 1-7" = paste0("(?i)(", glu, "|", teacher_education, ")", one_to_seven, "|(?<![A-Za-z])M1GLU"),
    "MGLU 5-10" = paste0("(?i)(", glu, "|", teacher_education, ")", five_to_ten, "|(?<![A-Za-z])M5GLU")
  )
  with_level <- programme_from_keywords(one_line, level_patterns)

  words <- str_replace_all(two_pages, "[\\f:/\"]|\\.(?=\\s|$)", " ") # "AVH5055: Masteroppgave", "LER-3903."
  from_code <- coalesce(
    programme_from_codes_in_text(words, year, keys),
    programme_from_letter_codes(first_page, keys)
  )
  # "Lektor" as a word of its own, close after "Masteroppgave i" or "Studieprogram:".
  # No colon between them, so that "Veileder: lektor A" does not count.
  lektor_as_programme <- paste0(
    "((master|hoved)oppg\\w+ i|thesis in|(studieprogram|study program)[^:]{0,20}:)",
    "[^:]{0,45}(?<![\\w-])lektor(?![\\w-])"
  )
  lektor <- programme_from_keywords(first_page, c(
    "Lektor 8-13" = paste0(
      "(?i)lektor ?(program|utd?ann?ing|degree)|for lektorstudent|(integrated|advanced) teacher (education|training|programme?)",
      "|lecturer education|lector program|with teacher education|", lektor_as_programme
    ),
    "LUPE" = "(?i)l(æ|ae)r[ea]?r?utdann?ing i praktiske og estetiske fag"
  ))
  from_list <- programme_from_listed_name(first_page, listed)
  two_year <- from_list %in% other_programme & is.na(programme_from_keywords(first_page, level_patterns))
  from_name <- programme_from_thesis_name(first_page, year, names)
  without_level <- programme_from_keywords(first_page, c(
    "unknown" = "(?i)(?<!(institutt|avdeling|fakultet|seksjon) for )grunnsk[ou]lel(æ|ae)r[ea]rutdanning|(?<![A-Za-z])M?A?GLU(?![A-Za-z])"
  ))

  preface <- programme_from_preface(text)
  first_pages <- if_else(two_year, other_programme, coalesce(with_level, from_code, lektor, from_list, from_name, without_level))
  programme <- coalesce(first_pages, preface)

  # The level, if it is still missing. "Masteroppgave i norskdidaktikk 1.-7.
  # trinn" counts only for a thesis known to be teacher education: NTNU's
  # two-year masters have the same names. Some MGLU students write "fem år på
  # lektorutdanningen" in the preface, so there the subject's level counts more.
  level <- programme_from_keywords(first_page, c(
    "MGLU 1-7" = paste0("(?i)didaktikk[ ,(-]{1,3}", one_to_seven),
    "MGLU 5-10" = paste0("(?i)didaktikk[ ,(-]{1,3}", five_to_ten)
  )) |>
    coalesce(preface)
  needs_level <- programme %in% unknown_programme | is.na(first_pages) & (!is.na(preface) | teacher_ed)
  if_else(needs_level & level %in% c("MGLU 1-7", "MGLU 5-10"), level, programme)
}

# The programme of the first listed name that stands in the text, in small or
# capital letters. listed: tibble(name, programme).
no_listed_names <- tibble::tibble(name = character(), programme = character())

programme_from_listed_name <- function(text, listed) {
  hits <- map2(listed$name, listed$programme, \(name, programme) {
    if_else(str_detect(str_to_lower(text), fixed(str_to_lower(name))), programme, NA_character_)
  })
  reduce(hits, coalesce, .init = rep(NA_character_, length(text)))
}

# "1-7", "1.-7.", "1. – 7."
one_to_seven <- "1\\.?\\s*[-–]\\s*7"
five_to_ten <- "5\\.?\\s*[-–]\\s*10"

# A preface that says the author ends five years of teacher education: "fem år
# på lærerutdanningen", "femårige masterstudium ved grunnskolelærerutdanningen
# 5-10". "fem år" must stand close before the education, because later pages
# mention teacher education for many reasons. Kindergarten and subject teacher
# education ("barnehagelærerutdanning", "faglærerutdanning") do not count.
# For lektor education it is enough that the author writes of it as their own:
# "levert inn under Lektorprogrammet", "mine medstudenter på lektorstudiet".
programme_from_preface <- function(text) {
  five_years <- "(?i)(?<![a-zæøå0-9])((fem|5)[ -]?(\\w+,? ){0,4}år(ene|ig|ige)?|five[ -](\\w+ )?years?) [^.!?]{0,45}?(?<![a-zæøå])"
  glu <- "grunnsk[ou]lel(æ|ae)r[ea]r?(utdann|stud)\\w* (for )?(trinn )?"
  own <- "(?i)(takk|medstud|avslut|slutt|marker|levert|gjennomfør|startet|begynte|\\bmin\\b|\\bmi\\b|mine|mitt|vår|tiden|tida|del av|submitted|thank)[^.!?]{0,120}(på|ved|under|fra|i|av|from|at|of|programme) "
  programme_from_keywords(str_squish(str_replace_all(text, "\\f", " ")), c(
    "Lektor 8-13" = paste0(five_years, "lektor(utdann|program|stud)|", own, "lektor(programm?et|studiet|utdann?ing(en|a))"),
    "MGLU 1-7" = paste0(five_years, glu, one_to_seven),
    "MGLU 5-10" = paste0(five_years, glu, five_to_ten),
    "unknown" = paste0(five_years, "(grunnsk[ou]le)?l(æ|ae)r[ea]r?(utdann|stud)")
  ))
}

# Codes of teacher education without digits ("MLREAL", "LMLIMAS"), in capitals.
# Only these codes are searched for, since any word in capitals looks like one.
programme_from_letter_codes <- function(text, keys) {
  codes <- keys |>
    filter(!str_detect(key, "\\d"), str_length(key) >= 5, programme != other_programme) |>
    distinct(key, .keep_all = TRUE)
  if (nrow(codes) == 0) return(rep(NA_character_, length(text)))
  programme_from_keywords(text, set_names(paste0("(?<![\\w-])", codes$key, "(?![\\w-])"), codes$programme))
}

# The name of the thesis course: "Masteroppgave i KRLE Veileder: ..." or
# "Norskdidaktikk 30 studiepoeng". The longest course name the text begins with
# is looked up in names for the nearest year; NA if it is not there, or is also
# the name of a course outside teacher education. "Kroppsøving og idrettsfag" is
# not "kroppsøving".
programme_from_thesis_name <- function(text, year, names) {
  text <- norm_thesis_name(text)
  written <- coalesce(
    str_match(text, "master(?:grads)?(?:oppg[aå]v\\w+|spesialisering) i (.{3,90})")[, 2],
    str_match(text, "([a-zæøå]+(?:- og [a-zæøå]+)?didaktikk) (?:30|60) ")[, 2]
  )
  year <- nearest_year(year, unique(names$year))
  map2_chr(written, year, \(w, y) {
    if (is.na(w) || is.na(y)) return(NA_character_)
    hit <- names |>
      filter(year == y, str_starts(w, fixed(name)), !str_detect(str_sub(w, str_length(name) + 1), "^([a-zæøå-]| og )")) |>
      slice_max(str_length(name), n = 1)
    if (nrow(hit) == 0) NA_character_ else na_if(hit$programme, other_programme)
  })
}
