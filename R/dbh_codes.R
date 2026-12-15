# Which course and programme codes are five-year teacher education, from DBH
# tables 208 (courses and the programmes they belong to) and 347 (programmes
# and their studiumkode), and the lookup of a code a thesis carries.
# methods.qmd, "Identifying the theses in NVA", the course signal.
#
# The lookup is a table of keys, tibble(key, year, programme): key is a
# normalised course or programme code, programme a programme label (several
# joined with "|") or "other" (R/programmes.R).

# Codes are compared without spaces and in upper case.
norm_code <- function(x) toupper(gsub("[[:space:]]", "", x))

# The key of a DBH course: without the trailing version (-1, -2, or a letter as
# in NTNU's MGLU5204-A), so that all versions share a key.
course_key <- function(x) norm_code(str_remove(x, "(-\\d{1,2}|-[A-Z]| \\d{3})$"))

no_keys <- tibble::tibble(key = character(), year = integer(), programme = character())


# The year in `available` closest to each element of `year` (the earlier one
# on a tie); NA if there is none.
nearest_year <- function(year, available) {
  if (length(available) == 0) return(rep(NA_integer_, length(year)))
  available <- sort(available)
  vapply(year, \(y) if (is.na(y)) NA_integer_ else available[which.min(abs(available - y))], 1L)
}

# The keys of one DBH year: tibble(key, programme). dbh_courses is table 208,
# dbh_programmes table 347, both already limited to the year and the
# institution.
dbh_keys_one_year <- function(dbh_courses, dbh_programmes) {
  programme_codes <- dbh_programmes |>
    mutate(programme = unname(programme_of_studium[Studiumkode])) |>
    group_by(prog_code = Studieprogramkode) |>
    summarise(programme = combine_programmes(programme), .groups = "drop") |>
    mutate(programme = if_else(programme == "", other_programme, programme))

  # A course counts as teacher education only if every programme it belongs
  # to (in this year) is. Programmes missing from table 347 count as not
  # teacher education.
  course_codes <- dbh_courses |>
    distinct(course = Emnekode, prog_code = Studieprogramkode) |>
    left_join(programme_codes, by = "prog_code") |>
    mutate(programme = coalesce(programme, other_programme)) |>
    mutate(key = course_key(course)) |>
    group_by(key) |>
    summarise(
      programme = if (all(programme != other_programme)) combine_programmes(programme) else other_programme,
      .groups = "drop"
    )

  bind_rows(
    course_codes,
    programme_codes |> transmute(key = norm_code(prog_code), programme)
  ) |>
    distinct(key, .keep_all = TRUE) # a course key wins over a programme key
}

# The keys of one institution's DBH codes (several for merged institutions),
# one set per year in `years`. A code is judged by the programmes it belongs
# to in that year, because a course can move between programmes (UiT's
# LER-3901 sat under a two-year master until 2021; NMBU's M30-LUN under the
# five-year lektor programme until 2025, then under the two-year M-PPU too).
# A year without rows in both tables gets the keys of the nearest year that
# has them (programme codes rarely change).
dbh_keys <- function(dbh_codes, dbh_courses, dbh_programmes, years) {
  dbh_courses <- filter(dbh_courses, Institusjonskode %in% dbh_codes)
  dbh_programmes <- filter(dbh_programmes, Institusjonskode %in% dbh_codes)

  source_year <- nearest_year(years, intersect(dbh_courses$Årstall, dbh_programmes$Årstall))
  keys <- map(unique(na.omit(source_year)), \(y) {
    dbh_keys_one_year(filter(dbh_courses, Årstall == y), filter(dbh_programmes, Årstall == y)) |>
      mutate(source_year = y)
  }) |> list_rbind()

  if (nrow(keys) == 0) return(no_keys)
  tibble::tibble(year = years, source_year) |>
    inner_join(keys, by = "source_year", relationship = "many-to-many") |>
    select(key, year, programme)
}


# Some thesis courses are used by both MGLU 1-7 and 5-10, but DBH has them under
# one of them. They are listed in data-raw/nva_shared_courses.csv
# (institution_short, code, from_year, to_year; an empty to_year is "until
# further notice"). Their keys get "unknown": teacher education, level not known.
# keys is the list by institution_short.
mark_shared_courses <- function(keys, shared) {
  shared <- shared |>
    mutate(from_year = as.integer(from_year), to_year = coalesce(as.integer(to_year), 9999L))
  imap(keys, \(k, short) {
    s <- filter(shared, institution_short == short)
    is_shared <- map2_lgl(k$key, k$year, \(key, year) any(s$code == key & s$from_year <= year & year <= s$to_year))
    mutate(k, programme = if_else(is_shared & programme != other_programme, unknown_programme, programme))
  })
}

# The names of the thesis courses of one institution: tibble(name, year,
# programme), in the years of keys. A name that both teacher education and
# another programme use is "other"; one that several teacher-education courses
# use is their programmes joined with "|". keys gives the programme of each course.
no_thesis_names <- tibble::tibble(name = character(), year = integer(), programme = character())

dbh_thesis_names <- function(dbh_codes, dbh_courses, keys) {
  dbh_courses |>
    filter(Institusjonskode %in% dbh_codes, str_detect(Emnenavn, "(?i)^master(grads)?oppg")) |>
    distinct(year = Årstall, key = course_key(Emnekode), Emnenavn) |>
    # A name that itself says "lektor" or "grunnskolelærer" says nothing about
    # the subject alone: "Masteroppgave i kjemi, Lektorprogrammet".
    filter(!str_detect(Emnenavn, "(?i)lektor|grunnsk")) |>
    mutate(name = norm_thesis_name(Emnenavn) |>
      str_remove("^master(grads)?oppg\\w+ i ") |>
      str_remove("(,|:| -| \\().*$")) |>
    filter(str_length(name) >= 3) |>
    inner_join(keys, by = c("key", "year")) |>
    summarise(
      programme = case_when(
        any(programme == other_programme) ~ other_programme,
        any(programme == unknown_programme) ~ unknown_programme,
        .default = combine_programmes(programme)
      ),
      .by = c(name, year)
    )
}

# Course names are compared in lower case, with one kind of hyphen, and with
# "naturfagenes didaktikk" and "samfunnsfagsdidaktikk" as "...fagdidaktikk".
norm_thesis_name <- function(x) {
  str_to_lower(str_squish(x)) |>
    str_replace_all("[–—]", "-") |>
    str_replace_all("fag(s|enes )didaktikk", "fagdidaktikk")
}


# The keys of every institution, a list by institution_short. dir holds the
# DBH extracts (dbh_208.rds, dbh_347.rds), shared the shared courses.
dbh_keys_by_institution <- function(institutions, dir, years, shared) {
  dbh_courses <- readRDS(file.path(dir, "dbh_208.rds"))
  dbh_programmes <- readRDS(file.path(dir, "dbh_347.rds"))
  institutions |>
    split(~institution_short) |>
    map(\(i) dbh_keys(str_split_1(i$dbh_codes, ";"), dbh_courses, dbh_programmes, years)) |>
    mark_shared_courses(shared)
}

# The same for the names of the thesis courses. keys is the list from
# dbh_keys_by_institution().
dbh_thesis_names_by_institution <- function(institutions, dir, keys) {
  dbh_courses <- readRDS(file.path(dir, "dbh_208.rds"))
  institutions |>
    split(~institution_short) |>
    imap(\(i, short) dbh_thesis_names(str_split_1(i$dbh_codes, ";"), dbh_courses, keys[[short]]))
}


# Look up the codes NVA gives for theses of the given years: exact key first
# (MGLU1-7, MGLU5-10 and MA-506 are real codes), then without a version suffix
# (-1 ... -99 or -A ... -Z). No prefix or substring matching. The keys of the
# year closest to the thesis year are used. Returns a programme, "other", or
# NA if the code is unknown.
programme_from_code <- function(code, year, keys) {
  year <- nearest_year(year, unique(keys$year))
  lookup <- function(code) {
    tibble::tibble(key = code, year) |>
      left_join(keys, by = c("key", "year")) |>
      pull(programme)
  }
  code <- norm_code(code)
  coalesce(lookup(code), lookup(str_remove(code, "-([0-9]{1,2}|[A-Z])$")))
}
