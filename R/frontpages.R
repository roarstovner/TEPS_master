# The front page of a thesis PDF often names the programme ("Masteroppgave i
# GLU 5-10 med fordypning i matematikk", "Lektorprogram i KRLE") or the course.
# Here: read the first pages from NVA, and find the programme in their text.
# data-raw/nva_frontpages.R uses these and writes data/nva_frontpages.csv,
# which signal_frontpage() (R/signals.R) reads. methods.qmd, "Identifying the
# theses in NVA".

# The text of the first two pages of the thesis PDF of one NVA record. The PDF
# is deleted at once. Returns one row: nva_id, file, text, status ("ok",
# "no pdf" or "error: ...").
read_frontpage <- function(id, pages = 2) {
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
# other signals, with an open PDF, and from a unit in units
# (data-raw/nva_frontpage_units.csv: institution_short, unit; an empty unit is
# the whole institution, "194.67.80" also covers the units below it).
# classified comes from classify_nva() without front pages.
frontpage_candidates <- function(classified, units) {
  in_units <- map2_lgl(classified$institution_short, coalesce(classified$creator_affiliations, ""), \(i, affiliations) {
    unit <- units$unit[units$institution_short == i]
    any(is.na(unit)) || any(str_detect(paste0("||", affiliations), fixed(paste0("||", unit, "."))))
  })
  classified |>
    filter(in_units, !teacher_ed, year >= 2022, has_open_pdf(files), is.na(embargo_date(abstract)))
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

# The programme a front page names, or NA. text is the first two pages, with a
# form feed between them; year and keys are for the course codes (R/dbh_codes.R).
# In this order:
#   1. a course code of teacher education ("AVH5055", "2MASTER17");
#   2. primary teacher education with a level ("Grunnskolelærerutdanning
#      5.-10. trinn", "GLU 1-7");
#   3. on the first page only: lektor education, then primary teacher
#      education without a level ("unknown").
# The second page is often a preface that only talks about a programme, so
# names without a level are not read there. A subject ("Masteroppgave i
# matematikkdidaktikk 1-7") or a department is not enough: two-year masters
# carry the same names.
programme_from_frontpage <- function(text, year, keys) {
  words <- str_replace_all(text, "[\\f:/\"]|\\.(?=\\s|$)", " ") # "AVH5055: Masteroppgave", "LER-3903."
  from_code <- programme_from_codes_in_text(words, year, keys)
  first_page <- str_squish(str_extract(text, "^[^\\f]*"))
  both_pages <- str_squish(str_replace_all(text, "\\f", " "))

  name <- "(?i)(grunnsk[ou]lel(æ|ae)r[ea]r?\\w*|(?<![A-Za-z])M?A?GLU|primary (school |and lower secondary )?(school )?teacher education|(masteroppg\\w+|master) i l(æ|ae)r[ea]rutdanning)[^0-9]{0,30}"
  with_level <- programme_from_keywords(both_pages, c(
    "MGLU 1-7" = paste0(name, "1\\.?\\s*[-–]\\s*7"),
    "MGLU 5-10" = paste0(name, "5\\.?\\s*[-–]\\s*10")
  ))
  lektor <- programme_from_keywords(first_page, c(
    "Lektor 8-13" = "(?i)lektor(program|utdann?ing)|for lektorstudent|integrated teacher (education|training|programme?)"
  ))
  without_level <- programme_from_keywords(first_page, c(
    "unknown" = "(?i)(?<!(institutt|avdeling|fakultet|seksjon) for )grunnsk[ou]lel(æ|ae)r[ea]rutdanning|(?<![A-Za-z])M?A?GLU(?![A-Za-z])"
  ))
  coalesce(from_code, with_level, lektor, without_level)
}
