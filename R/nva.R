# Functions for finding five-year teacher-education master's theses in NVA
# (harvest, DBH course lookup, classification).

# DBH studiumkode -> teacher-education label
teacher_ed_studium <- c(
  "IMALU1-7" = "MGLU 1-7",
  "IMALU5-10" = "MGLU 5-10",
  "INTMASTER" = "Lektor 8-13",
  "LUPE" = "LUPE"
)

# Codes are compared without spaces and in upper case.
norm_code <- function(x) toupper(gsub("[[:space:]]", "", x))

# Teacher education whose level is not known (a Brage collection without
# level, nla's "GLU", the word "GLU" in a file name).
glu_unknown <- "GLU"

# Join the labels of several types ("A|B" in, "A|B" out), "" if there are
# none. "GLU" is dropped when a concrete level is present.
collapse_types <- function(x) {
  x <- unique(unlist(strsplit(x[!is.na(x) & x != ""], "|", fixed = TRUE)))
  if (length(x) > 1) x <- setdiff(x, glu_unknown)
  paste(sort(x), collapse = "|")
}


# The year in `available` closest to each element of `year` (the earlier one
# on a tie); NA if there is none.
nearest_year <- function(year, available) {
  if (length(available) == 0) return(rep(NA_integer_, length(year)))
  available <- sort(available)
  vapply(year, \(y) if (is.na(y)) NA_integer_ else available[which.min(abs(available - y))], 1L)
}

# Course and programme codes of one DBH year: tibble(key, GLU, thesis), GLU
# being a teacher-ed label (several joined with "|") or "" for a known code
# that is not teacher education. thesis is TRUE for a master's thesis course
# in a teacher-ed programme: table 208 flags it with `Oppgave (ny fra h2012)`
# == 2 (the third-year bachelor thesis has 1; the level column cannot tell
# them apart, since all courses of years 4 and 5 are "higher degree").
# courses is DBH table 208, programmes table 347, both already limited to the
# year and the institution.
dbh_keys_one_year <- function(courses, programmes) {
  prog_types <- programmes |>
    mutate(type = unname(teacher_ed_studium[Studiumkode])) |>
    group_by(prog_code = Studieprogramkode) |>
    summarise(GLU = collapse_types(type), .groups = "drop")

  # A course counts as teacher education only if every programme it belongs
  # to (in this year) is. Programmes missing from table 347 count as not
  # teacher education.
  course_types <- courses |>
    distinct(course = Emnekode, prog_code = Studieprogramkode, thesis = `Oppgave (ny fra h2012)` == 2) |>
    left_join(prog_types, by = "prog_code") |>
    mutate(GLU = coalesce(GLU, ""), thesis = thesis & GLU != "") |>
    # Drop the trailing version (-1, -2, or a letter as in NTNU's MGLU5204-A)
    # so that all versions share a key.
    mutate(key = norm_code(str_remove(course, "(-\\d{1,2}|-[A-Z]| \\d{3})$"))) |>
    group_by(key) |>
    summarise(
      GLU = if (all(GLU != "")) collapse_types(GLU) else "",
      thesis = any(thesis) && all(GLU != ""),
      .groups = "drop"
    )

  bind_rows(
    course_types,
    prog_types |> transmute(key = norm_code(prog_code), GLU, thesis = FALSE)
  ) |>
    distinct(key, .keep_all = TRUE) # a course key wins over a programme key
}

# Lookup of course and programme codes for one institution's DBH codes
# (several for merged institutions), one set of keys per year in `years`:
# tibble(key, year, GLU, thesis). A code is judged by the programmes it belongs to in
# that year, because a course can move between programmes (UiT's LER-3901
# sat under a two-year master until 2021; NMBU's M30-LUN under the five-year
# lektor programme until 2025, then under the two-year M-PPU too). A year
# without rows in both tables gets the keys of the nearest year that has them
# (programme codes rarely change).
dbh_teacher_ed_codes <- function(dbh_codes, courses, programmes, years) {
  courses <- filter(courses, Institusjonskode %in% dbh_codes)
  programmes <- filter(programmes, Institusjonskode %in% dbh_codes)

  source_year <- nearest_year(years, intersect(courses$Årstall, programmes$Årstall))
  keys <- map(unique(na.omit(source_year)), \(y) {
    dbh_keys_one_year(filter(courses, Årstall == y), filter(programmes, Årstall == y)) |>
      mutate(source_year = y)
  }) |> list_rbind()

  if (nrow(keys) == 0) return(no_keys)
  tibble::tibble(year = years, source_year) |>
    inner_join(keys, by = "source_year", relationship = "many-to-many") |>
    select(key, year, GLU, thesis)
}


# Look up the codes NVA gives for theses of the given years: exact key first
# (MGLU1-7, MGLU5-10 and MA-506 are real codes), then without a version suffix
# (-1 ... -99 or -A ... -Z). No prefix or substring matching. The keys of the
# year closest to the thesis year are used. Returns NA if the code is unknown.
glu_from_code <- function(code, year, keys) {
  year <- nearest_year(year, unique(keys$year))
  lookup <- function(code) tibble::tibble(key = code, year) |> left_join(keys, by = c("key", "year")) |> pull(GLU)
  code <- norm_code(code)
  coalesce(lookup(code), lookup(str_remove(code, "-([0-9]{1,2}|[A-Z])$")))
}


# ---- NVA records -----------------------------------------------------------

`%||%` <- function(a, b) if (is.null(a)) b else a

# Nested getter that works whatever the type at each level.
nva_get <- function(x, ...) {
  for (k in c(...)) {
    if (!is.list(x) || is.null(x[[k]])) return(NULL)
    x <- x[[k]]
  }
  x
}

# Several values in one string; NA if there are none.
nva_collapse <- function(x) {
  if (is.null(x) || length(x) == 0) NA_character_ else paste(unlist(x), collapse = "||")
}

# Reduce one raw NVA search hit to one tibble row with the fields useful for
# identifying theses. Several values are joined with "||".
nva_slim_record <- function(r) {
  ed <- r$entityDescription
  ref <- ed$reference
  pc <- ref$publicationContext
  pi <- ref$publicationInstance
  ids <- r$additionalIdentifiers %||% list()
  id_vals <- vapply(ids, \(i) as.character(i$value %||% NA), "")
  id_src <- vapply(ids, \(i) as.character(i$sourceName %||% NA), "")
  id_type <- vapply(ids, \(i) as.character(i$type %||% NA), "")
  contr <- ed$contributors %||% list()
  affiliations_of <- function(cs) {
    unique(unlist(lapply(cs, \(c) lapply(c$affiliations %||% list(), \(a) {
      label <- nva_get(a, "labels", "nb") %||% nva_get(a, "labels", "en") %||% ""
      paste0(sub(".*/", "", a$id %||% ""), "=", label)
    }))))
  }
  creators <- Filter(\(c) identical(nva_get(c, "role", "type"), "Creator"), contr)
  arts <- r$associatedArtifacts %||% list()

  tibble::tibble(
    nva_id = r$identifier %||% NA_character_,
    instance = pi$type %||% NA_character_,
    owner = nva_get(r, "resourceOwner", "owner") %||% NA_character_,
    handle = nva_collapse(id_vals[id_type == "HandleIdentifier"]),
    exam_id = nva_collapse(id_vals[grepl("wiseflow|inspera|:", id_vals) & id_type != "HandleIdentifier"]),
    other_ids = nva_collapse(paste0(id_src, ":", id_type, ":", id_vals)),
    course = nva_get(pc, "course", "code") %||% NA_character_,
    series = nva_get(pc, "series", "title") %||% NA_character_,
    publisher = nva_get(pc, "publisher", "name") %||% NA_character_,
    publisher_id = nva_get(pc, "publisher", "identifier") %||% NA_character_,
    description = ed$description %||% NA_character_,
    npi = nva_collapse(ed$npiSubjectHeading),
    submitted = paste(unlist(pi$submittedDate[c("year", "month", "day")]), collapse = "-"),
    status = r$status %||% NA_character_,
    year = as.integer(ed$publicationDate$year %||% NA),
    title = ed$mainTitle %||% NA_character_,
    alt_titles = nva_collapse(ed$alternativeTitles),
    abstract = ed$abstract %||% NA_character_,
    alt_abstracts = nva_collapse(ed$alternativeAbstracts),
    language = sub(".*/", "", ed$language %||% NA_character_),
    tags = nva_collapse(ed$tags),
    authors = nva_collapse(vapply(creators, \(c) nva_get(c, "identity", "name") %||% NA_character_, "")),
    contributors = nva_collapse(vapply(contr, \(c) paste0(c$identity$name %||% "", " [", c$role$type %||% "", "]"), "")),
    affiliations = nva_collapse(affiliations_of(contr)),
    creator_affiliations = nva_collapse(affiliations_of(creators)),
    files = nva_collapse(vapply(arts, \(a) paste0(a$name %||% a$type %||% "", " <", a$type %||% "", ">"), "")),
    created = r$createdDate %||% NA_character_,
    top_orgs = nva_collapse(vapply(r$topLevelOrganizations %||% list(), \(o) sub(".*/", "", o$id), ""))
  )
}

# Slim the raw hits of a search made with raw = TRUE.
nva_slim <- function(x) bind_rows(lapply(x$raw, nva_slim_record))


# One search for an instance type (DegreeMaster or DegreeBachelor), split by
# publication year when it is too large (NVA caps a search at 10 000 hits).
# ... are filters for nva::nva_publication_search(). Returns NULL if there are
# no hits.
nva_search <- function(instance_type, ..., since = 2021, max_hits = 9000) {
  total <- attr(
    nva::nva_publication_search(instance_type = instance_type, ..., publication_year_since = since, limit = 1),
    "total"
  )
  if (is.null(total) || total == 0) return(NULL)

  if (total <= max_hits) {
    x <- nva::nva_publication_search(
      instance_type = instance_type, ..., publication_year_since = since,
      sort = "created_date", limit = Inf, raw = TRUE
    )
    return(nva_slim(x))
  }

  years <- since:(as.integer(format(Sys.Date(), "%Y")) + 1)
  lapply(years, \(y) nva_search_year(instance_type, ..., year = y)) |> bind_rows()
}

nva_search_year <- function(instance_type, ..., year) {
  x <- nva::nva_publication_search(
    instance_type = instance_type, ..., publication_year = year,
    sort = "created_date", limit = Inf, raw = TRUE
  )
  out <- nva_slim(x)
  rm(x)
  gc(verbose = FALSE) # raw hits are large
  out
}


# Harvest all records of one instance type ("DegreeMaster" or
# "DegreeBachelor") published from `since` for one row of
# data-raw/nva_institutions.csv. A record is included if its publisher is one
# of the institution's publishers OR a contributor is affiliated with the
# institution (topLevelOrganization). Publisher matters because imported
# records (e.g. HVL) have no affiliation. Records found both ways are kept once.
nva_harvest <- function(inst_row, since = 2021, instance_type = "DegreeMaster") {
  publishers <- strsplit(inst_row$publisher_ids, ";")[[1]]
  publishers <- publishers[!is.na(publishers) & publishers != ""]

  by_publisher <- lapply(publishers, \(p) nva_search(instance_type, publisher = p, since = since))
  by_org <- nva_search(instance_type, top_level_organization = inst_row$cristin_org, since = since)

  # The empty first element keeps the columns when there are no hits.
  bind_rows(c(list(nva_slim_record(list())[0, ]), by_publisher, list(by_org))) |>
    distinct(nva_id, .keep_all = TRUE)
}


# ---- Classification -----------------------------------------------------------
# Each glu_*() function looks at one kind of evidence and returns one value per
# record: a teacher-ed label ("MGLU 1-7", "MGLU 5-10", "Lektor 8-13", "LUPE"),
# several joined with "|", "GLU" (teacher education, level unknown), or NA
# (no evidence).

teacher_ed_levels <- unname(teacher_ed_studium)

no_keys <- tibble::tibble(key = character(), year = integer(), GLU = character(), thesis = logical())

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


# One row per NVA record, with the helper columns the signals use. A record
# found under several institutions (co-affiliation) goes to the institution
# that published it, otherwise to the first one in the table.
nva_prepare <- function(nva, institutions) {
  publisher_owner <- institutions |>
    tidyr::separate_longer_delim(publisher_ids, ";") |>
    filter(!is.na(publisher_ids), publisher_ids != "") |>
    distinct(publisher_id = toupper(publisher_ids), publisher_institution = institution_short)

  nva |>
    left_join(publisher_owner, by = "publisher_id") |>
    arrange(nva_id, desc(coalesce(publisher_institution == institution_short, FALSE))) |>
    distinct(nva_id, .keep_all = TRUE) |>
    mutate(
      # A group exam (Wiseflow/Inspera) is the same flow for all its records.
      flow = coalesce(
        str_match(exam_id, "(?:wiseflow|inspera):(\\d+):")[, 2],
        str_match(files, "(?:wiseflow|inspera):(\\d+):")[, 2]
      ),
      file_names = str_remove_all(files, "dublin_core\\.xml <HiddenFile>|<[A-Za-z]+File>|\\|\\|")
    ) |>
    select(-publisher_institution)
}


# The label of a masters.RDS level: lektor is "MGLU 8-13" there; no level
# means teacher education, level unknown.
brage_level <- function(GLU) {
  case_when(GLU == "MGLU 8-13" ~ "Lektor 8-13", is.na(GLU) ~ glu_unknown, .default = GLU)
}

# Brage: the handle of the NVA record is in data/masters.RDS (the Brage
# exports). A Brage record with no level is teacher education, level unknown.
glu_brage <- function(nva, masters) {
  brage <- masters |>
    transmute(handle_id = str_extract(url, "\\d+/\\d+$"), glu = brage_level(GLU)) |>
    filter(!is.na(handle_id))

  # Some records have several handles. NA must never match NA: that gave
  # false hits before.
  found <- tibble::tibble(
    nva_id = nva$nva_id,
    handle_id = str_extract_all(nva$handle, "\\d+/\\d+")
  ) |>
    tidyr::unnest_longer(handle_id) |>
    inner_join(brage, by = "handle_id", na_matches = "never", relationship = "many-to-many") |>
    summarise(glu = collapse_types(glu), .by = nva_id)

  found$glu[match(nva$nva_id, found$nva_id)]
}


# Course code NVA gives for the thesis, looked up in DBH, then in the alias
# table (codes that are not DBH codes). Returns "" for a known code that is not
# teacher education, NA for an unknown code or none.
glu_course <- function(nva, keys, aliases) {
  from_dbh <- per_institution(nva$course, nva$institution_short, nva$year, keys, glu_from_code)
  alias <- aliases$programme[match(
    paste(nva$institution_short, norm_code(nva$course)),
    paste(aliases$institution_short, norm_code(aliases$code))
  )]
  coalesce(alias, from_dbh)
}


# Programme names or keywords in a text. patterns: regex named by the label it
# stands for. Several labels are joined with "|".
glu_from_keywords <- function(text, patterns) {
  hits <- imap(patterns, \(pattern, label) if_else(str_detect(text, pattern), label, NA_character_))
  found <- pmap_chr(hits, \(...) collapse_types(c(...)))
  na_if(found, "")
}

# Codes in a text (file names, tags): split into tokens that look like course
# codes (letters and digits) and look them up like a course code. Several
# types are joined with "|"; codes that are not teacher education are ignored.
glu_from_codes_in_text <- function(text, year, keys, min_len = 4) {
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

  found <- bind_rows(tokens, lead) |>
    mutate(glu = coalesce(
      glu_from_code(token, year[row], keys),
      # semester in the code: "UTLED4090-25V"
      glu_from_code(str_remove(token, "(?i)-\\d\\d[VH]$"), year[row], keys)
    )) |>
    filter(!is.na(glu), glu != "") |>
    summarise(glu = collapse_types(glu), .by = row)

  found$glu[match(seq_along(text), found$row)]
}

# File names: course codes, else words such as "MGLU 1-7", "GLU" or "lektor".
glu_files <- function(nva, keys) {
  from_code <- per_institution(nva$file_names, nva$institution_short, nva$year, keys, glu_from_codes_in_text)
  from_words <- glu_from_keywords(nva$file_names, c(
    "MGLU 1-7" = "(?i)\\bM?GLU\\s?1-7",
    "MGLU 5-10" = "(?i)\\bM?GLU\\s?5-10",
    "Lektor 8-13" = "(?i)lektor",
    "GLU" = "(?<![A-Za-z])M?GLU(?![A-Za-z])"
  ))
  coalesce(from_code, from_words)
}

# Tags: course codes (NTNU and UiT tag theses with them), else programme names
# ("Lektorutdanning i realfag for trinn 8-13, ...").
glu_tags <- function(nva, keys) {
  # "GEO 3900" is written as "GEO3900" in the keys
  tags <- str_remove_all(str_replace_all(nva$tags, "\\|\\|", " "), " (?=\\d)")
  from_code <- per_institution(tags, nva$institution_short, nva$year, keys, \(x, y, k) glu_from_codes_in_text(x, y, k, min_len = 3))
  from_words <- glu_from_keywords(nva$tags, c(
    "MGLU 1-7" = "(?i)grunnskolel(æ|ae)rer\\w*\\s*(utdanning)?\\D{0,15}1\\.?\\s*[-–]\\s*7",
    "MGLU 5-10" = "(?i)grunnskolel(æ|ae)rer\\w*\\s*(utdanning)?\\D{0,15}5\\.?\\s*[-–]\\s*10",
    "Lektor 8-13" = "(?i)lektor\\s*(utdanning|program)|masteroppg\\w+ i lektor"
  ))
  coalesce(from_code, from_words)
}


# Exam flow: records that were handed in in the same Wiseflow/Inspera flow
# belong to the same programme. The flow gets the most common type found for
# its records by `direct` (the other signals combined). It is applied only if
# the identified teacher-ed records outnumber the records with a known
# non-teacher-ed course code (the flow then is mostly teacher education), and
# never to a record whose own course code is not teacher education.
glu_exam <- function(nva, direct, course_other) {
  most_common <- function(x) {
    x <- x[!is.na(x)]
    if (length(x)) names(sort(table(x), decreasing = TRUE))[1] else NA_character_
  }
  flows <- tibble::tibble(nva[c("institution_short", "flow")], direct, course_other) |>
    filter(!is.na(flow)) |>
    summarise(
      n_teacher_ed = sum(!is.na(direct)), n_other = sum(course_other),
      glu = most_common(direct),
      .by = c(institution_short, flow)
    ) |>
    filter(n_teacher_ed > n_other)

  glu <- flows$glu[match(
    paste(nva$institution_short, nva$flow),
    paste(flows$institution_short, flows$flow)
  )]
  if_else(course_other, NA_character_, glu)
}


# Run all signals and combine them. Adds the columns glu_course, glu_brage,
# glu_files, glu_tags, glu_exam, teacher_ed (any signal), programme (one
# concrete level, NA = teacher ed with unknown level) and evidence (the
# signals that hit, joined with "+"). nva comes from nva_prepare().
#
# Some master's theses are registered as DegreeBachelor in NVA, but the
# bachelor records also hold the third-year bachelor theses of the same
# programmes. A bachelor record therefore counts only on strong evidence: the
# Brage signal, or a course code that is a master's thesis course in a
# teacher-ed programme that year. File names, keywords and the exam flow
# are not used for it.
classify_nva <- function(nva, keys, aliases, masters) {
  bachelor <- nva$instance %in% "DegreeBachelor"
  course <- glu_course(nva, keys, aliases)
  thesis_keys <- map(keys, \(k) filter(k, thesis))
  thesis_course <- glu_course(nva, thesis_keys, aliases[0, ])
  course_other <- course %in% "" & !bachelor # a known code of another programme
  nva$glu_course <- na_if(if_else(bachelor, thesis_course, course), "")
  nva$glu_brage <- glu_brage(nva, masters)
  nva$glu_files <- if_else(bachelor, NA_character_, glu_files(nva, keys))
  nva$glu_tags <- if_else(bachelor, NA_character_, glu_tags(nva, keys))
  direct <- coalesce(nva$glu_course, nva$glu_brage, nva$glu_files, nva$glu_tags)
  # Bachelor records neither feed nor receive the exam flow: a flow is mostly
  # bachelor or master's theses of one course, and the few bachelor records
  # that pass could lift whole flows of master's theses.
  nva$glu_exam <- glu_exam(nva, if_else(bachelor, NA_character_, direct), course_other)
  nva$glu_exam[bachelor] <- NA_character_

  # The order is the priority of the signals for the level. A code in the
  # record beats the Brage collection, which can mix levels (UiT's 10037/8170
  # holds 1-7 theses with LER-3908).
  signals <- nva[c("glu_course", "glu_files", "glu_tags", "glu_brage", "glu_exam")]
  names(signals) <- sub("glu_", "", names(signals))
  as_level <- function(x) if_else(x %in% teacher_ed_levels, x, NA_character_) # "A|B" and "GLU" are not
  nva$programme <- reduce(map(signals, as_level), coalesce)
  hit <- map(signals, \(x) !is.na(x))
  nva$teacher_ed <- reduce(hit, `|`)
  nva$evidence <- pmap_chr(hit, \(...) paste(names(which(c(...))), collapse = "+")) |> na_if("")
  nva
}


# ---- Deduplication ------------------------------------------------------------

# Lower case, punctuation removed, one space between words.
normalise_title <- function(x) str_squish(str_to_lower(str_replace_all(x, "[^[:alnum:] ]", " ")))

# Titles that many unrelated theses share ("Masteroppgave kliniske kasus",
# "Klinisk masteroppgave i odontologi") or that are no title. Such records
# are never merged.
is_placeholder_title <- function(normalised) {
  is.na(normalised) | normalised == "" |
    str_detect(normalised, "^(ingen|uten) tittel$|^untitled$|^no title$") |
    (str_detect(normalised, "^(klinisk )?masteroppg") & str_count(normalised, " ") < 5)
}

# One person, whether written "Ola Nordmann" or "Nordmann, Ola".
author_key <- function(names) {
  words <- str_split(str_to_lower(str_replace_all(names, "[^[:alnum:] ,]", "")), "[ ,]+")
  map_chr(words, \(w) paste(sort(w[w != ""]), collapse = " "))
}

# Authors of several records ("A||B") as one list without repeated persons.
union_authors <- function(authors) {
  authors <- unlist(strsplit(authors[!is.na(authors)], "||", fixed = TRUE))
  paste(authors[!duplicated(author_key(authors))], collapse = "||")
}

# The student-thesis integration makes one NVA record per student for a group
# thesis, all with the same title. Merge records with the same institution,
# year, instance type and normalised title into one (a bachelor thesis must
# not add its authors to a master's thesis with the same title): all authors, n_authors recomputed, and
# the other fields from the first record (teacher-ed records first, then the
# oldest). Placeholder titles never merge.
nva_deduplicate <- function(nva) {
  nva <- nva |>
    mutate(
      title_key = normalise_title(title),
      group = if_else(
        is_placeholder_title(title_key), nva_id,
        paste(institution_short, year, instance, title_key)
      )
    ) |>
    arrange(!teacher_ed, created)

  authors <- nva |>
    filter(!is.na(authors)) |>
    summarise(authors = union_authors(authors), .by = group)

  nva |>
    distinct(group, .keep_all = TRUE) |>
    select(-authors) |>
    left_join(authors, by = "group") |>
    mutate(n_authors = if_else(is.na(authors), NA_integer_, str_count(authors, fixed("||")) + 1L)) |>
    select(-title_key, -group)
}


# ---- Output -----------------------------------------------------------------------

# Columns of data/nva_masters.RDS and their types. There is no pdf_url: NVA
# only hands out signed file links that expire within minutes.
nva_masters_columns <- c(
  id = "character", institution = "character", year = "integer",
  programme = "character", title = "character", title_alt = "character",
  abstract = "character", abstract_alt = "character", language = "character",
  authors = "character", n_authors = "integer", url = "character",
  handle = "character", course = "character", evidence = "character",
  nva_type = "character"
)

# The teacher-ed theses of a classified, deduplicated nva, in the columns of
# nva_masters_columns. programme is NA when the level is not known. nva_type
# is the instance type in NVA: DegreeMaster, or DegreeBachelor for a master's
# thesis registered as a bachelor's.
# handle is "11250/3155233" (several joined with "||"); url is NVA's landing page.
nva_masters_table <- function(nva) {
  nva |>
    filter(teacher_ed) |>
    transmute(
      id = nva_id,
      institution = institution_short,
      year,
      programme,
      title,
      title_alt = alt_titles,
      abstract,
      abstract_alt = alt_abstracts,
      language,
      authors,
      n_authors,
      url = paste0("https://nva.sikt.no/registration/", nva_id),
      handle = map_chr(str_extract_all(handle, "\\d+/\\d+"), \(h) if (length(h)) paste(h, collapse = "||") else NA_character_),
      course,
      evidence,
      nva_type = instance
    ) |>
    arrange(institution, year, id)
}

# Stop if x is not a valid nva_masters table.
validate_nva_masters <- function(x) {
  stopifnot(identical(names(x), names(nva_masters_columns)))
  types <- vapply(x, \(col) class(col)[1], "")
  wrong <- names(types)[types != nva_masters_columns]
  if (length(wrong)) stop("Wrong type: ", paste(wrong, collapse = ", "))
  if (anyDuplicated(x$id)) stop("Duplicate ids")
  if (anyNA(x$id) || anyNA(x$institution) || anyNA(x$year) || anyNA(x$title)) {
    stop("Missing id, institution, year or title")
  }
  if (!all(x$programme %in% c(teacher_ed_levels, NA))) stop("Unknown programme")
  if (anyNA(x$evidence)) stop("A record without evidence is not teacher education")
  if (!all(x$nva_type %in% c("DegreeMaster", "DegreeBachelor"))) stop("Unknown nva_type")
  # a bachelor record needs the Brage signal or a thesis course code
  weak <- x$nva_type == "DegreeBachelor" & !str_detect(x$evidence, "^(course|brage|course\\+brage)$")
  if (any(weak)) stop("DegreeBachelor records with evidence other than course or Brage")
  invisible(x)
}


# ---- Coverage -----------------------------------------------------------------------

# Theses and authors in nva_masters per institution and year, against the
# graduates of the five-year programmes in DBH table 104. coverage is below 1
# when not every thesis is published, and can exceed 1 when a thesis is
# published the year after the degree (or a non-five-year thesis is included).
nva_coverage <- function(nva_masters, dbh104, institutions, years = 2022:2026) {
  institution_of_code <- institutions |>
    tidyr::separate_longer_delim(dbh_codes, ";") |>
    distinct(Institusjonskode = dbh_codes, institution = institution_short)

  graduates <- dbh104 |>
    filter(Studiumkode %in% names(teacher_ed_studium), Årstall %in% years) |>
    inner_join(institution_of_code, by = "Institusjonskode") |>
    mutate(year = Årstall) |>
    summarise(graduates = sum(`Antall totalt`), .by = c(institution, year))

  theses <- nva_masters |>
    filter(year %in% years) |>
    # a record without authors is still a thesis with (at least) one author
    summarise(theses = n(), authors = sum(coalesce(n_authors, 1L)), .by = c(institution, year))

  full_join(theses, graduates, by = c("institution", "year")) |>
    mutate(across(c(theses, authors, graduates), \(x) coalesce(x, 0L))) |>
    mutate(coverage = if_else(graduates > 0, round(authors / graduates, 2), NA_real_)) |>
    arrange(institution, year)
}

# How well the pipeline finds the Brage theses without using Brage. nva_no_brage
# is classify_nva() run with an empty masters table, before deduplication;
# masters is data/masters.RDS. Per institution and year (of the Brage thesis):
# brage = theses in masters, in_nva = with a handle in NVA, found = of those,
# classified as teacher education, same_level = of those, with the same level
# (a Brage thesis without level fits any level).
nva_brage_agreement <- function(nva_no_brage, masters, years = 2022:2024) {
  in_nva <- tibble::tibble(
    handle_id = str_extract_all(nva_no_brage$handle, "\\d+/\\d+"),
    teacher_ed = nva_no_brage$teacher_ed,
    programme = nva_no_brage$programme
  ) |>
    tidyr::unnest_longer(handle_id) |>
    distinct(handle_id, .keep_all = TRUE)

  masters |>
    filter(year %in% years) |>
    transmute(institution = institution_short, year, handle_id = str_extract(url, "\\d+/\\d+$"), level = brage_level(GLU)) |>
    left_join(in_nva, by = "handle_id", na_matches = "never") |>
    summarise(
      brage = n(),
      in_nva = sum(!is.na(teacher_ed)),
      found = sum(teacher_ed, na.rm = TRUE),
      same_level = sum(teacher_ed & (level == glu_unknown | coalesce(level == programme, FALSE)), na.rm = TRUE),
      .by = c(institution, year)
    ) |>
    mutate(share_found = round(found / in_nva, 2), share_same_level = round(same_level / in_nva, 2)) |>
    arrange(institution, year)
}
