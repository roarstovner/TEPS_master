# The seven signals that a record is a teacher-education thesis: course code,
# file names, tags, description, Brage handle, front page and exam flow. methods.qmd, "Identifying the
# theses in NVA". R/classify.R runs them and combines their answers.
#
# Each signal_*() function looks at one kind of evidence and returns one value
# per record: a programme label, several joined with "|", "unknown" (teacher
# education, programme unknown), or NA (no evidence). See R/programmes.R.

# Apply f(x, year, keys) within each institution; one value per element of x.
# keys is the list of DBH key tables by institution_short.
per_institution <- function(x, institution, year, keys, f) {
  out <- rep(NA_character_, length(x))
  for (i in unique(institution)) {
    rows <- which(institution == i)
    out[rows] <- f(x[rows], year[rows], keys[[i]] %||% no_keys)
  }
  out
}


# Brage: the handle of the NVA record is in data/brage_programmes.csv (from
# the Brage exports, see data-raw/brage_programmes.R). A Brage record with no
# programme is teacher education, programme unknown.
signal_brage <- function(nva, brage) {
  brage <- brage |>
    transmute(handle_id = handle, programme = coalesce(programme, unknown_programme))

  # Some records have several handles. NA must never match NA: that gave
  # false hits before.
  found <- tibble::tibble(
    nva_id = nva$nva_id,
    handle_id = str_extract_all(nva$handle, "\\d+/\\d+")
  ) |>
    tidyr::unnest_longer(handle_id) |>
    inner_join(brage, by = "handle_id", na_matches = "never", relationship = "many-to-many") |>
    summarise(programme = combine_programmes(programme), .by = nva_id)

  found$programme[match(nva$nva_id, found$nva_id)]
}


# Front page: the programme named on the first pages of the thesis PDF. They
# are read beforehand for theses no other signal finds, in the units listed in
# data-raw/nva_frontpage_units.csv; frontpages is data/nva_frontpages.csv
# (nva_id, programme; no programme = read, but teacher education is not named;
# "other" = it names a two-year master),
# from data-raw/nva_frontpages.R. The rule is
# programme_from_frontpage() in R/frontpages.R.
signal_frontpage <- function(nva, frontpages) {
  frontpages$programme[match(nva$nva_id, frontpages$nva_id)]
}


# Course code NVA gives for the thesis, looked up in DBH, then in the alias
# table (codes that are not DBH codes). Returns "other" for a known code that
# is not teacher education, NA for an unknown code or none.
signal_course <- function(nva, keys, aliases) {
  from_dbh <- per_institution(nva$course, nva$institution_short, nva$year, keys, programme_from_code)
  alias <- aliases$programme[match(
    paste(nva$institution_short, norm_code(nva$course)),
    paste(aliases$institution_short, norm_code(aliases$code))
  )]
  coalesce(alias, from_dbh)
}


# Programme names or keywords in a text. patterns: regex named by the label it
# stands for. Several labels are joined with "|".
programme_from_keywords <- function(text, patterns) {
  hits <- imap(patterns, \(pattern, label) if_else(str_detect(text, pattern), label, NA_character_))
  found <- pmap_chr(hits, \(...) combine_programmes(c(...)))
  na_if(found, "")
}

# Codes in a text (file names, tags): split into tokens that look like course
# codes (letters and digits) and look them up like a course code. Several
# programmes are joined with "|"; codes of other programmes are ignored.
programme_from_codes_in_text <- function(text, year, keys, min_len = 4) {
  tokens <- str_split(text, "[\\s_,;()<>|]+|\\.(?=pdf|PDF|docx?)")
  tokens <- tibble::tibble(row = rep(seq_along(text), lengths(tokens)), token = unlist(tokens)) |>
    filter(
      str_length(token) >= min_len, str_detect(token, "[A-Za-z]"), str_detect(token, "\\d"),
      !str_detect(token, "(?i)^(no\\.|dublin|wiseflow|inspera)")
    )
  # Also the code at the start of a token: "UTLED4090-25V", "SDID4009-Masteroppgave"
  lead <- tokens |>
    mutate(token = str_extract(token, "^[A-Za-zÆØÅæøå]{2,}-?\\d{2,}[A-Za-z]?(?=$|[-])")) |>
    filter(!is.na(token))
  # and a code after a hyphen: "MA-thesis--2022--EDID4009", "Masteroppgave-HIS4095L-vedlegg"
  after_hyphen <- tokens |>
    mutate(token = str_match(token, "-([A-Za-zÆØÅæøå]{2,}\\d{3,}[A-Za-z]?)(?=$|-)")[, 2]) |>
    filter(!is.na(token))

  found <- bind_rows(tokens, lead, after_hyphen) |>
    mutate(programme = coalesce(
      programme_from_code(token, year[row], keys),
      # semester in the code: "UTLED4090-25V"
      programme_from_code(str_remove(token, "(?i)-\\d\\d[VH]$"), year[row], keys)
    )) |>
    filter(!is.na(programme), programme != other_programme) |>
    summarise(programme = combine_programmes(programme), .by = row)

  found$programme[match(seq_along(text), found$row)]
}

# File names: course codes, else words such as "MGLU 1-7", "lektor" or "GLU"
# (programme unknown).
signal_files <- function(nva, keys) {
  from_code <- per_institution(nva$file_names, nva$institution_short, nva$year, keys, programme_from_codes_in_text)
  from_words <- programme_from_keywords(nva$file_names, c(
    "MGLU 1-7" = "(?i)\\bM?GLU\\s?1-7",
    "MGLU 5-10" = "(?i)\\bM?GLU\\s?5-10",
    "Lektor 8-13" = "(?i)lektor",
    "unknown" = "(?<![A-Za-z])M?GLU(?![A-Za-z])"
  ))
  coalesce(from_code, from_words)
}

# Tags: course codes (NTNU and UiT tag theses with them), else programme names
# ("Lektorutdanning i realfag for trinn 8-13, ...").
signal_tags <- function(nva, keys) {
  # "GEO 3900" is written as "GEO3900" in the keys. The tags stay apart, so that
  # UiT's "HIS-3980||070" (course and exam number) is not read as "HIS-3980070".
  tags <- str_remove_all(nva$tags, " (?=\\d)")
  from_code <- per_institution(tags, nva$institution_short, nva$year, keys, \(x, y, k) programme_from_codes_in_text(x, y, k, min_len = 3))
  from_words <- programme_from_keywords(nva$tags, c(
    "MGLU 1-7" = "(?i)grunnskolel(æ|ae)rer\\w*\\s*(utdanning)?\\D{0,15}1\\.?\\s*[-–]\\s*7",
    "MGLU 5-10" = "(?i)grunnskolel(æ|ae)rer\\w*\\s*(utdanning)?\\D{0,15}5\\.?\\s*[-–]\\s*10",
    "Lektor 8-13" = "(?i)lektor\\s*(utdanning|program)|masteroppg\\w+ i lektor"
  ))
  coalesce(from_code, from_words)
}

# Description: a free text the library or the student wrote about the thesis,
# often with the programme ("Master i grunnskolelærerutdanning 5. - 10. trinn,
# engelsk. Høgskulen på Vestlandet", "Masteroppgave for lektorutdanning i
# samfunnsfag"). Only the name of the programme counts, not a faculty
# ("Fakultet for lærerutdanning, kultur og idrett").
signal_description <- function(nva) {
  glu <- "(?i)(grunnsk[ou]lel(æ|ae)r\\w*|(?<![A-Za-z])M?A?GLU)"
  programme_from_keywords(nva$description, c(
    "MGLU 1-7" = paste0(glu, "\\D{0,15}", one_to_seven),
    "MGLU 5-10" = paste0(glu, "\\D{0,15}", five_to_ten),
    # "lektor" as a word of its own, so that "førstelektor i norsk" does not count
    "Lektor 8-13" = "(?i)^master[^:.]{0,30}(?<![\\w-])lektor(utdann?ing\\w*|program\\w*)? i ",
    "unknown" = "(?i)^master\\w* i grunnsk[ou]lel(æ|ae)r"
  ))
}


# Exam flow: records that were handed in in the same Wiseflow/Inspera flow
# belong to the same programme. The flow gets the most common answer of the
# other signals (`direct`) among its records; on a tie, a known programme
# before "unknown", then the first in alphabetical order. If less than 90 % of
# the records with a known programme agree, the exam is a mixed one and the
# answer is "unknown".
# Some exams hold two-year masters too. So the flow counts only if at least
# 90 % of the records we know something about are teacher education. The others
# are those with the course code of another programme, or whose front page names
# a two-year master (both in `other`), and those whose front page was read without finding teacher education (`not_named`).
# The records in `other` never get an answer.
# If a record in the exam has the course code of teacher education (`coded`), 80 %
# is enough when the rest are only front pages that do not name it (a blank page,
# only a title): one such page in an exam of seven would otherwise be too many.
signal_exam <- function(nva, direct, other, not_named = FALSE, coded = FALSE) {
  most_common <- function(x) {
    x <- x[!is.na(x)]
    if (length(x) == 0) return(NA_character_)
    n <- table(x)
    answers <- names(n)
    answer <- answers[order(-n, answers == unknown_programme, answers)][1]
    known <- n[answers != unknown_programme]
    if (answer != unknown_programme && n[[answer]] / sum(known) < 0.9) unknown_programme else answer
  }
  flows <- tibble::tibble(
    nva[c("institution_short", "flow")], direct, other, coded,
    share = exam_share(nva, direct, other, not_named)
  ) |>
    filter(!is.na(flow)) |>
    summarise(
      n_teacher_ed = sum(!is.na(direct)), n_other = sum(other), share = first(share),
      enough = if (any(coded)) 0.8 else 0.9,
      programme = most_common(direct),
      .by = c(institution_short, flow)
    ) |>
    filter(n_teacher_ed > 0, n_teacher_ed / (n_teacher_ed + n_other) >= 0.9, share >= enough)

  programme <- flows$programme[match(
    paste(nva$institution_short, nva$flow),
    paste(flows$institution_short, flows$flow)
  )]
  if_else(other, NA_character_, programme)
}

# The share of teacher education in the exam of each record, among the records we
# know something about (see signal_exam()). NA without an exam, or if nothing is
# known. nva_exam_check() uses it to list the exams that were close to the limit.
exam_share <- function(nva, direct, other, not_named = FALSE) {
  tibble::tibble(nva[c("institution_short", "flow")], teacher_ed = !is.na(direct), known = teacher_ed | other | not_named) |>
    mutate(share = if_else(is.na(flow) | !any(known), NA_real_, sum(teacher_ed) / sum(known)), .by = c(institution_short, flow)) |>
    pull(share)
}

# Was the thesis handed in in an exam of two-year masters? TRUE if at least five
# front pages in the exam name a two-year master (frontpage_other) and no record
# in it has a code, file name, tag or front page of teacher education
# (five_year). Brage does not count against it: OsloMet's collection for 2024
# holds two-year masters too, and some of them have no PDF to read.
two_year_exam <- function(nva, frontpage_other, five_year) {
  exam <- if_else(is.na(nva$flow), NA_character_, paste(nva$institution_short, nva$flow))
  named <- table(exam[frontpage_other])
  exam %in% setdiff(names(named)[named >= 5], exam[five_year])
}
