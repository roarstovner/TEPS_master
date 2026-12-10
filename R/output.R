# The finished table, data/nva_masters.RDS, and its checks. methods.qmd,
# "Output".

# Columns of data/nva_masters.RDS and their types. There is no pdf_url: NVA
# only hands out signed file links that expire within minutes.
nva_masters_columns <- c(
  id = "character", institution = "character", year = "integer",
  programme = "character", title = "character", title_alt = "character",
  abstract = "character", abstract_alt = "character", language = "character",
  authors = "character", n_authors = "integer", url = "character",
  handle = "character", course = "character", evidence = "character"
)

# The teacher-ed theses of a classified, deduplicated nva, in the columns of
# nva_masters_columns. programme is NA when the level is not known.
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
  if (!all(x$programme %in% c(teacher_ed_levels, NA))) stop("Unknown programme")
  if (anyNA(x$evidence)) stop("A record without evidence is not teacher education")
  invisible(x)
}
