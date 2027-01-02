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
# (data-raw/nva_frontpage_units.csv: institution_short, unit, from_year, courses;
# an empty unit is the whole institution, "194.67.80" also covers the units below
# it; an empty from_year is 2022). A row with courses ("NOLISP350;RELV350") reads
# only the theses with these course codes, and reads them although DBH has the
# courses under another programme: at UiB lektor students write in the ordinary
# master's courses. They are read also when the code gives the level: at UiO students
# of the two-year master with PPU hand in under HIS4095L, a code of the lektor programme.
# classified comes from classify_nva() without front pages.
frontpage_candidates <- function(classified, units) {
  units <- units |> mutate(from_year = coalesce(as.integer(from_year), 2022L))
  affiliations <- coalesce(classified$creator_affiliations, "")
  in_units <- function(units) {
    pmap_lgl(list(classified$institution_short, classified$year, affiliations), \(i, year, affiliations) {
      unit <- units$unit[units$institution_short == i & units$from_year <= year]
      any(is.na(unit)) || any(str_detect(paste0("||", affiliations), fixed(paste0("||", unit, "."))))
    })
  }
  listed_courses <- units |> filter(!is.na(courses)) |> tidyr::separate_longer_delim(courses, ";")
  in_course <- pmap_lgl(list(classified$institution_short, classified$year, classified$course), \(i, year, course) {
    course %in% listed_courses$courses[listed_courses$institution_short == i & listed_courses$from_year <= year]
  })
  has_level <- \(x) x %in% programme_labels
  level_known <- has_level(classified$signal_course) | has_level(classified$signal_files) |
    has_level(classified$signal_tags) | has_level(classified$signal_description) |
    has_level(classified$signal_brage)
  classified |>
    filter(in_course | in_units(filter(units, is.na(courses))) & !course_other & !level_known, year >= 2022, has_open_pdf(files), is.na(embargo_date(abstract)))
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
# institution's rows in data-raw/nva_frontpage_names.csv. In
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
#      two-year master may tell of an earlier teacher education. A preface that ends
#      further education for teachers counts in the same way;
#   5. on the first page: the name of a thesis course that only teacher
#      education has ("Masteroppgave i KRLE" at NTNU);
#   6. on the first page: primary teacher education without a level ("unknown");
#   7. a preface that says the author ends five years of teacher education, or
#      belongs to the lektor programme;
#   8. on any of the pages: a name listed with pages = "all", such as the heading
#      "Relevans for lektoryrket", a section that lektor students must write.
# If that gives "unknown", the preface or the subject can add the level.
# Later pages often only talk about a programme, so 3 to 6 are not read
# there. A subject that two-year masters use too ("Masteroppgave i
# norskdidaktikk" at NTNU) or a department is not enough. "Master med integrert
# praktisk-pedagogisk utdanning" is a two-year programme and counts as nothing.
programme_from_frontpage <- function(text, year, keys, names = no_thesis_names, teacher_ed = FALSE, listed = no_listed_names) {
  text <- clean_text(text)
  listed <- bind_rows(no_listed_names, listed) # so that all columns are there
  first_page <- str_squish(str_extract(text, "^[^\\f]*"))
  title_pages <- pages_with_programme(text, always = 1)
  start_pages <- pages_with_programme(text, always = 1:2)

  glu <- "(g?r?unnsk[ou]le(l(æ|ae)r[ea]r?)?\\w*|(?<![A-Za-z])M?A?GLU|primary (school |and lower secondary )?(school )?teacher education|(masteroppg\\w+|master) i l(æ|ae)r[ea]rutdanning)[^0-9]{0,30}"
  teacher_education <- "teacher education,? ?(for )?(years? |grades? |levels? )?\\[?(?!1-7 ?/)" # "Teacher Education 1-7": the level must follow at once. "[1-7/ 5-10]" is UiS's form, not filled in
  level_patterns <- c(
    "MGLU 1-7" = paste0("(?i)(", glu, "|", teacher_education, ")", one_to_seven, "|(?<![A-Za-z])M1GLU"),
    "MGLU 5-10" = paste0("(?i)(", glu, "|", teacher_education, ")", five_to_ten, "|(?<![A-Za-z])M5GLU")
  )
  with_level <- programme_from_keywords(start_pages, level_patterns)

  words <- str_replace_all(start_pages, "[:/\"–]|\\.{2,}|\\.(?=\\s|$)", " ") # "AVH5055: Masteroppgave", "LER-3903."
  # "SDID 4009" is SDID4009 and "EN 503" is EN-503
  words <- str_replace_all(words, "\\b([A-ZÆØÅ]{2,6})-? (\\d{3,4}\\S*)", "\\1\\2 \\1-\\2")
  from_code <- coalesce(
    programme_from_codes_in_text(words, year, keys),
    programme_from_letter_codes(str_squish(text), keys)
  )
  # "Lektor" as a word of its own, close after "Masteroppgave i" or "Studieprogram:".
  # No colon between them, so that "Veileder: lektor A" does not count.
  lektor_as_programme <- paste0(
    "((master|hoved)oppg\\w+ i|thesis in|(studieprogram|study program)[^:]{0,20}:)",
    "[^:]{0,45}(?<![\\w-])lektor(?![\\w-])"
  )
  lektor <- programme_from_keywords(title_pages, c(
    "Lektor 8-13" = paste0(
      "(?i)lektor ?(program|utd?ann?ing|degree)|for lektorstudent|(integrated|advanced) teacher (education|training|programme?)",
      "|secondary teacher (training|programme?)|lecturer education|lector program|with teacher education|", lektor_as_programme
    ),
    "LUPE" = "(?i)l(æ|ae)r[ea]?r?utdann?ing i praktiske og estetiske fag"
  ))
  from_list <- programme_from_listed_name(title_pages, year, filter(listed, !pages %in% "all"))
  two_year <- (from_list %in% other_programme | is_further_education(text)) &
    is.na(programme_from_keywords(title_pages, level_patterns))
  from_name <- programme_from_thesis_name(first_page, year, names)
  without_level <- programme_from_keywords(title_pages, c(
    "unknown" = "(?i)(?<!(institutt|avdeling|fakultet|seksjon) for )grunnsk[ou]lel(æ|ae)r[ea]rutdanning|(?<![A-Za-z])M?A?GLU(?![A-Za-z])"
  ))

  first_pages <- if_else(
    two_year, other_programme,
    coalesce(with_level, from_code, lektor, from_list, from_name, without_level)
  )
  # The preface matters only where the first pages give no programme (it is slow to search)
  preface <- rep(NA_character_, length(text))
  ask_preface <- is.na(first_pages) | first_pages %in% unknown_programme
  preface[ask_preface] <- programme_from_preface(text[ask_preface])
  from_all_pages <- programme_from_listed_name(
    str_squish(str_replace_all(text, "\\f", " ")), year, filter(listed, pages %in% "all")
  )
  programme <- coalesce(first_pages, preface, from_all_pages)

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

# The text of the PDF, made easier to search: letters in one form (some PDFs have
# "å" as two characters, or codes in mathematical italics), one kind of hyphen,
# words divided at the end of a line put together, and without the semester that
# UiS's form puts in the middle of the programme ("Advanced teacher Spring term,
# 2022 education for levels 8-13").
clean_text <- function(text) {
  text |>
    stringi::stri_trans_nfkc() |>
    str_replace_all("[−‐‑]", "-") |>
    str_replace_all("(?<=[a-zæøå])-[ \\n]++(?!(og|eller|and|or)\\b)(?=[a-zæøå])", "") |>
    str_replace_all("(?i)(the )?((vår|høst)semesteret|(spring|autumn|fall) (term|semester)),?\\s+20\\d\\d", " ")
}

# The first pages where the programme can stand, in one line: the pages in
# `always`, and those of the next pages up to the fourth that are title pages too
# (a cover of the student's own often comes before the university's form). They
# are known by a field such as "Study programme:" or "Supervisor:".
pages_with_programme <- function(text, always) {
  field <- "(?i)(studieprogram|study program|submission date|innlevert|veileder|supervisor|emnekode|course code)[^:.\\n]{0,30}:|\\n *(masteroppg[aå]ve i|master.s thesis in) "
  map_chr(str_split(text, "\\f"), \(pages) {
    pages <- head(pages, 4)
    str_squish(paste(pages[seq_along(pages) %in% always | str_detect(pages, field)], collapse = " "))
  })
}

# Does the preface say that the author ends further education for teachers
# ("avslutningen på vår videreutdanning")? UiT's MA for practising teachers has the
# same thesis courses as the five-year programme. "Noen år med pause fra
# videreutdanning" does not count, nor does "å videreutdanne lærere".
is_further_education <- function(text) {
  str_squish(str_replace_all(text, "\\f", " ")) |>
    str_detect(paste0(
      "(?i)(slut[tn]|punktum|år med)((?!pause)[^.!?]){0,60}(?<!pedagogisk )(videre ?utdann(ing|else)|lærerspesialistutdann)"
    )) |>
    coalesce(FALSE)
}

# The programme of the first listed name that stands in the text, in small or
# capital letters. listed: the columns of data-raw/nva_frontpage_names.csv. A row
# with credits counts only if the text gives that number of credits too ("Credits:
# 30", "30 studiepoeng"), and a row with to_year only up to that year: at UiO a
# thesis of 30 credits in biosciences is written only in the lektor programme.
no_listed_names <- tibble::tibble(
  name = character(), programme = character(), pages = character(), credits = character(), to_year = character()
)

programme_from_listed_name <- function(text, year, listed) {
  hits <- pmap(select(listed, all_of(names(no_listed_names))), \(name, programme, pages, credits, to_year) {
    # at the start of a word, so that "PRANO" is not found in "The Sopranos"
    hit <- str_detect(str_to_lower(text), paste0("(?<![a-zæøå])", str_escape(str_to_lower(name))))
    if (!is.na(credits)) {
      hit <- hit & str_detect(text, paste0("(?i)(?<!\\d)", credits, " ?(studiepoeng|sp\\b|ects|credits?)|credits: ?", credits, "(?!\\d)"))
    }
    if (!is.na(to_year)) hit <- hit & year <= as.integer(to_year)
    if_else(hit, programme, NA_character_)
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
# Without "fem år" it is enough that the thesis ends primary teacher education
# now: "markerer slutten på grunnskolelærerutdanningen", "avslutter mitt studieløp
# som grunnskolelærer 1-7", but not "da jeg avsluttet ..." (an earlier degree).
# For lektor education it is enough that the author writes of it as their own:
# "levert inn under Lektorprogrammet", "mine medstudenter på lektorstudiet",
# "min tid som lektorstudent", "som lektorstudent er jeg", "som en kommende lektor",
# "a Master's degree in Natural Science with Teacher Education" (NTNU).
# The five years and the teacher education can stand in two sentences next to each
# other, but only if the author ends the time as a teacher student: "slutten på min
# tid som lærerstudent. De fem årene ...". A student who thanks "lektorstudentene" is
# not always one of them, so that is not enough.
programme_from_preface <- function(text) {
  five_years <- "(?i)(?<![a-zæøå0-9])((fem|5)[ -]?(\\w+,? ){0,4}(studie)?år(ene|ig|ige|s)?|(five|5)[ -](\\w+ )?years?) [^.!?]{0,45}?(?<![a-zæøå])"
  glu <- "(grunnsk[ou]le(l(æ|ae)r[ea]r?)?(utdann|stud)\\w*|M?A?GLU) (for )?(trinn )?"
  ends <- "(?i)(avslutter|avsluttende|avsluttande|slutten|fullfører|siste arbeid)[^.!?]{0,90} (på|ved|i|av|for|som|til|dette|jeg|eg|vi) (master i )?"
  primary_teacher <- "grunnsk[ou]le(l(æ|ae)r[ea]r?(utdann\\w*|stud\\w*|e)?|utdann\\w*) (for |fra )?(trinn )?"
  own <- "(?i)(takk|medstud|avslut|slutt|marker|levert|gjennomfør|startet|begynte|\\bmin\\b|\\bmi\\b|mine|mitt|vår|tiden|tida|del av|submitted|thank)[^.!?]{0,120}(på|ved|under|fra|i|av|from|at|of|programme) "
  written_for <- "(skrevet|skriven|masteroppg[aå]ve?n?) (på|for|under|ved|som en del av) "
  english <- "(natural sciences?|social sciences?|language studies) (with|for) teach(er|ing) education"
  lektor_to_be <- "som (en |ein )?(snart )?(kommende|fr[ae]mtidig|ferdigutdann\\w+|nyutdann\\w+) lektor(er)?(?![a-zæøå])"
  any_five_years <- "(?<![a-zæøå0-9])((fem|5)[ -]?(\\w+,? ){0,7}(studie)?år(ene|ig|ige|a|s)?|(five|5) (\\w+ )?years)(?![a-zæøå])"
  ends_teacher_student <- paste0(
    "(?<![a-zæøå])(slutt(en)?|avslutning(en|a)?|punktum|ferdig|kapittele?t|tida?e?n?|culmination|end) [^.!?]{0,60}",
    "(?<![a-zæøå])(som l(æ|ae)r[ea]rstudent(er)?|l(æ|ae)r[ea]rstudiet|(?<!institutt for )l(æ|ae)r[ea]r ?utdann(ing(en|a)?|elsen?)|teacher student|teacher education)(?![a-zæøå])"
  )
  programme_from_keywords(str_squish(str_replace_all(text, "\\f", " ")), c(
    "Lektor 8-13" = paste0(
      five_years, "lektor(utdann|program|stud|løp| i )|",
      own, "lektor(programm?et|studiet|utdann?ing(en|a))|",
      written_for, "lektorutdann?ing(en|a)?|",
      "(\\b(jeg|eg|min|mi|mine|mitt|våre|vårt|år)\\b|slutten på|tiden)[^.!?]{0,30} som lektorstudent|",
      "som lektorstudent[^.!?]{0,80} (jeg|eg|vi)\\b|", lektor_to_be, "|", english
    ),
    "MGLU 1-7" = paste0(five_years, glu, one_to_seven, "|", ends, primary_teacher, one_to_seven),
    "MGLU 5-10" = paste0(five_years, glu, five_to_ten, "|", ends, primary_teacher, five_to_ten),
    "unknown" = paste0(
      five_years, "((grunnsk[ou]le)?l(æ|ae)r[ea]r?(utdann|stud|skole)|grunnsk[ou]leutdann|M?A?GLU(?![A-Za-z]))|", ends, "grunnsk[ou]le(l(æ|ae)r[ea]r?|utdann)|",
      ends_teacher_student, ".{0,300}?", any_five_years, "|", any_five_years, ".{0,300}?", ends_teacher_student
    )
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

# The included theses (rows of data/nva_masters.RDS) that only a Brage collection or
# their exam says are teacher education, and that have an open PDF. Nothing in
# the thesis itself has been asked, so data-raw/check_two_year_masters.R reads
# their front pages.
two_year_candidates <- function(masters) {
  masters |> filter(evidence %in% c("brage", "exam", "brage+exam"), has_pdf)
}

# What on the front page points to a programme other than five-year teacher
# education: a short quote for a person to judge, or NA. text, year and keys as in
# programme_from_frontpage(), which is asked first: only a thesis whose front page
# names no five-year programme is worth judging. Most certain first:
#   1. the field that gives the programme ("Studieprogram: Master i design, kunst
#      og håndverk"), or a master's named on the title pages or in the preface
#      ("Erfaringsbasert master i ...", "masterstudiet i tilpasset opplæring");
#   2. a course or programme code that DBH has under another programme
#      ("60MASTON").
# It never removes a thesis: lektor students also write in courses that DBH has
# under other programmes.
other_programme_quote <- function(text, year, keys) {
  text <- clean_text(text)
  title_pages <- pages_with_programme(text, always = 1:2)
  whole <- str_squish(str_replace_all(text, "\\f", " "))
  field <- str_extract(title_pages, "(?i)(studieprogram|study program(me)?|program(me)?|studium|studie)(navn)? ?: ?.{3,80}")
  # "master i" with the name after it, but not "masteroppgave i", which gives only a subject
  masters_name <- "(?i)([\\w-]+ )?(?<![a-zæøå])(master|masterstudi(e|et|um)|mastergrad(en|sstudi\\w+)?|masterprogram(met)?) i(n|nnen|nnenfor)? [^.:]{3,60}"
  name <- coalesce(
    str_extract(title_pages, masters_name),
    str_extract(whole, "(?i)(erfaringsbasert|profesjonsrettet|toårig|2-årig) master.{0,60}"),
    str_extract(whole, paste0("(?i)(avslut|slutt|punktum|marker|fullfør)[^.!?]{0,60}", str_remove(masters_name, fixed("(?i)"))))
  )
  code <- other_codes_in_text(title_pages, year, keys)
  parts <- list(field, name, if_else(is.na(code), NA_character_, paste("code", code)))
  quote <- pmap_chr(parts, \(...) paste(na.omit(c(...)), collapse = " // "))
  na_if(quote, "")
}

# The codes in a text that DBH has under another programme than teacher education,
# joined with ", "; NA without any. A code has letters and at least two digits.
other_codes_in_text <- function(text, year, keys) {
  tokens <- str_extract_all(text, "(?<![\\w-])(?=[\\w-]*\\d\\d)(?=[\\w-]*[A-Za-zÆØÅæøå]{2})[\\wÆØÅæøå][\\wÆØÅæøå-]{4,14}(?![\\w-])")
  found <- tibble::tibble(row = rep(seq_along(text), lengths(tokens)), code = unlist(tokens)) |>
    distinct() |>
    filter(programme_from_code(code, year[row], keys) %in% other_programme) |>
    summarise(codes = paste(code, collapse = ", "), .by = row)
  found$codes[match(seq_along(text), found$row)]
}
