# The finished table, data/nva_masters.RDS, and its checks. methods.qmd,
# "Output".

# Columns of data/nva_masters.RDS and their types. There is no pdf_url: NVA
# only hands out signed file links that expire within minutes.
nva_masters_columns <- c(
  id = "character", institution = "character", year = "integer",
  programme = "character", title = "character", title_alt = "character",
  abstract = "character", abstract_alt = "character", language = "character",
  authors = "character", n_authors = "integer", supervisors = "character", department = "character",
  keywords = "character", url = "character",
  handle = "character", course = "character", evidence = "character"
)

# The names of the contributors with one role, from NVA's "Name [Role]"
# strings joined with "||"; NA if there are none.
contributors_with_role <- function(contributors, role) {
  map_chr(str_split(contributors, fixed("||")), \(parts) {
    hit <- parts[!is.na(parts) & str_detect(parts, fixed(paste0(" [", role, "]")))]
    if (length(hit)) paste(str_remove(hit, " \\[[^]]*\\]$"), collapse = "||") else NA_character_
  })
}

# The unit names of "code=Name" strings joined with "||": the code is dropped
# and each name kept once. NA if there are none.
unit_names <- function(affiliations) {
  map_chr(str_split(affiliations, fixed("||")), \(parts) {
    names <- unique(str_trim(str_remove(parts, "^[^=]*=")))
    names <- names[!is.na(names) & names != ""]
    if (length(names)) paste(names, collapse = "||") else NA_character_
  })
}

# The keywords (NVA tags) without empty strings and repeats, joined with "||".
clean_keywords <- function(tags) map_chr(tags, union_values)

# The teacher-ed theses of a classified, deduplicated nva, in the columns of
# nva_masters_columns. programme is NA when the level is not known.
# supervisors are the contributors with role Supervisor, department the unit
# names of the authors' affiliations (without code), keywords the NVA tags.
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
      supervisors = contributors_with_role(contributors, "Supervisor"),
      department = unit_names(creator_affiliations),
      keywords = clean_keywords(tags),
      url = paste0("https://nva.sikt.no/registration/", nva_id),
      handle = map_chr(str_extract_all(handle, "\\d+/\\d+"), \(h) if (length(h)) paste(h, collapse = "||") else NA_character_),
      course,
      evidence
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
  if (!all(x$programme %in% c(programme_labels, NA))) stop("Unknown programme")
  if (anyNA(x$evidence)) stop("A record without evidence is not teacher education")
  invisible(x)
}
