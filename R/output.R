# The finished table, data/nva_masters.RDS, and its checks. methods.qmd,
# "Output".

# Columns of data/nva_masters.RDS and their types. There is no pdf_url: NVA
# only hands out signed file links that expire within minutes. has_pdf says
# whether the PDF can be read on the thesis's page in NVA (url).
nva_masters_columns <- c(
  id = "character", institution = "character", year = "integer",
  programme = "character", title = "character", title_alt = "character",
  abstract = "character", abstract_alt = "character", embargo = "Date", language = "character",
  authors = "character", n_authors = "integer", supervisors = "character", department = "character",
  keywords = "character", url = "character", has_pdf = "logical",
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

# Some names of units have broken characters in NVA ("Fakultet for lï¿½rerutdanning",
# "grunnskolelÃ¦rerutdanning"). Such a name is replaced by the most common whole
# name of the unit with the same code; without one it is left as it is.
# affiliations are "code=Name" strings joined with "||", for all records.
repair_unit_names <- function(affiliations) {
  parts <- str_split(affiliations, fixed("||"))
  broken <- \(x) str_detect(x, "\uFFFD|ï¿½|Ã")
  code <- \(x) str_extract(x, "^[^=]*")
  whole <- tibble::tibble(unit = unlist(parts)) |>
    filter(!is.na(unit), !broken(unit)) |>
    count(unit, sort = TRUE) |>
    distinct(code = code(unit), .keep_all = TRUE)
  map_chr(parts, \(x) {
    if (!any(broken(x), na.rm = TRUE)) return(paste(x, collapse = "||"))
    paste(if_else(broken(x), coalesce(whole$unit[match(code(x), whole$code)], x), x), collapse = "||")
  }) |>
    replace(is.na(affiliations), NA_character_)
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

# Embargoed theses carry a notice in NVA instead of an abstract, such as
# "--- Sammendrag vil publiseres: 2030-05-15" or "--- Abstract and files will
# be published: 2027-05-15". Returns the date in the notice, else NA.
embargo_date <- function(text) {
  date <- str_match(text, "^\\s*-*\\s*(?:Sammendrag|Abstract)[^:]{0,40}(?:publiseres|published):\\s*(\\d{4}-\\d{2}-\\d{2})")[, 2]
  as.Date(date, format = "%Y-%m-%d")
}

# The abstract, or NA when NVA only has an embargo notice in its place.
without_embargo_notice <- function(text) if_else(is.na(embargo_date(text)), text, NA_character_)

# TRUE if the record has an open PDF. files is NVA's "name <type>" strings
# joined with "||"; other types than OpenFile are hidden, internal or not yet
# approved files.
has_open_pdf <- function(files) str_detect(coalesce(files, ""), "(?i)\\.pdf <OpenFile>")

# The teacher-ed theses of a classified, deduplicated nva, in the columns of
# nva_masters_columns. programme is NA when the level is not known.
# supervisors are the contributors with role Supervisor, department the unit
# names of the authors' affiliations (without code), keywords the NVA tags.
# An embargo notice is not an abstract: its date goes to embargo instead.
# handle is "11250/3155233" (several joined with "||"); url is NVA's landing page.
nva_masters_table <- function(nva) {
  nva |>
    mutate(creator_affiliations = repair_unit_names(creator_affiliations)) |>
    filter(teacher_ed) |>
    transmute(
      id = nva_id,
      institution = institution_short,
      year,
      programme,
      title,
      title_alt = alt_titles,
      embargo = coalesce(embargo_date(abstract), embargo_date(alt_abstracts)),
      abstract = without_embargo_notice(abstract),
      abstract_alt = without_embargo_notice(alt_abstracts),
      language,
      authors,
      n_authors,
      supervisors = contributors_with_role(contributors, "Supervisor"),
      department = unit_names(creator_affiliations),
      keywords = clean_keywords(tags),
      url = paste0("https://nva.sikt.no/registration/", nva_id),
      has_pdf = has_open_pdf(files) & is.na(embargo), # an embargoed PDF is registered, but locked
      handle = map_chr(str_extract_all(handle, "\\d+/\\d+"), \(h) if (length(h)) paste(h, collapse = "||") else NA_character_),
      course,
      evidence
    ) |>
    select(all_of(names(nva_masters_columns))) |>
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
