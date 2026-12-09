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

# Join the labels of several types, "" if there are none.
collapse_types <- function(x) paste(sort(unique(x[!is.na(x) & x != ""])), collapse = "|")


# Lookup of course and programme codes for one institution's DBH codes
# (several for merged institutions). courses is DBH table 208, programmes
# table 347. Returns tibble(key, GLU): GLU is a teacher-ed label (several
# joined with "|"), or "" for a known DBH code that is not teacher education.
dbh_teacher_ed_codes <- function(dbh_codes, courses, programmes) {

  prog_types <- programmes |>
    filter(Institusjonskode %in% dbh_codes) |>
    mutate(type = unname(teacher_ed_studium[Studiumkode])) |>
    group_by(prog_code = Studieprogramkode) |>
    summarise(GLU = collapse_types(type), .groups = "drop")

  # A course counts as teacher education only if every programme it belongs
  # to is. Programmes missing from table 347 count as not teacher education.
  course_types <- courses |>
    filter(Institusjonskode %in% dbh_codes) |>
    distinct(course = Emnekode, prog_code = Studieprogramkode) |>
    left_join(prog_types, by = "prog_code") |>
    mutate(GLU = coalesce(GLU, "")) |>
    # Drop the trailing version (-1, -2, or a letter as in NTNU's MGLU5204-A)
    # so that all versions share a key.
    mutate(key = norm_code(str_remove(course, "(-\\d{1,2}|-[A-Z]| \\d{3})$"))) |>
    group_by(key) |>
    summarise(
      GLU = if (all(GLU != "")) collapse_types(unlist(strsplit(GLU, "|", fixed = TRUE))) else "",
      .groups = "drop"
    )

  bind_rows(
    course_types,
    prog_types |> transmute(key = norm_code(prog_code), GLU)
  ) |>
    distinct(key, .keep_all = TRUE) # a course key wins over a programme key
}


# Look up a code NVA gives for a thesis: exact key first (MGLU1-7, MGLU5-10
# and MA-506 are real codes), then without a version suffix
# (-1 ... -99 or -A ... -Z). No prefix or
# substring matching. Returns NA if the code is unknown.
glu_from_code <- function(code, keys) {
  code <- norm_code(code)
  exact <- keys$GLU[match(code, keys$key)]
  stripped <- keys$GLU[match(str_remove(code, "-([0-9]{1,2}|[A-Z])$"), keys$key)]
  coalesce(exact, stripped)
}
