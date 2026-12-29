# Harvest master's theses (DegreeMaster records) from NVA's API and reduce
# each record to one row with the fields used to identify the theses.
# methods.qmd, "Sources".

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
    nva_id = r$identifier,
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


# One DegreeMaster search, split by publication year when it is too large
# (NVA caps a search at 10 000 hits). ... are filters for
# nva::nva_publication_search(). Returns NULL if there are no hits.
nva_search_masters <- function(..., since = 2021, max_hits = 9000) {
  total <- attr(
    nva::nva_publication_search(instance_type = "DegreeMaster", ..., publication_year_since = since, limit = 1),
    "total"
  )
  if (is.null(total) || total == 0) return(NULL)

  if (total <= max_hits) {
    x <- nva::nva_publication_search(
      instance_type = "DegreeMaster", ..., publication_year_since = since,
      sort = "created_date", limit = Inf, raw = TRUE
    )
    return(nva_slim(x))
  }

  years <- since:(as.integer(format(Sys.Date(), "%Y")) + 1)
  lapply(years, \(y) nva_search_masters_year(..., year = y)) |> bind_rows()
}

nva_search_masters_year <- function(..., year) {
  x <- nva::nva_publication_search(
    instance_type = "DegreeMaster", ..., publication_year = year,
    sort = "created_date", limit = Inf, raw = TRUE
  )
  out <- nva_slim(x)
  rm(x)
  gc(verbose = FALSE) # raw hits are large
  out
}


# Harvest all DegreeMaster records published from `since` for one row of
# data-raw/nva_institutions.csv. A record is included if its publisher is one
# of the institution's publishers OR a contributor is affiliated with the
# institution (topLevelOrganization). Publisher matters because imported
# records (e.g. HVL) have no affiliation. Records found both ways are kept once.
nva_harvest <- function(inst_row, since = 2021) {
  publishers <- strsplit(inst_row$publisher_ids, ";")[[1]]
  publishers <- publishers[!is.na(publishers) & publishers != ""]

  by_publisher <- lapply(publishers, \(p) nva_search_masters(publisher = p, since = since))
  by_org <- nva_search_masters(top_level_organization = inst_row$cristin_org, since = since)

  hits <- bind_rows(c(by_publisher, list(by_org)))
  if (nrow(hits) == 0) return(tibble::tibble(nva_id = character())) # Steiner has no theses since 2021
  distinct(hits, nva_id, .keep_all = TRUE)
}

# The harvests of all institutions in one table, with institution_short. Each
# institution is a file in dir; one without a file is harvested now.
nva_read_or_harvest <- function(institutions, dir) {
  institutions |>
    split(~institution_short) |>
    map(\(inst_row) {
      file <- file.path(dir, paste0(inst_row$institution_short, ".rds"))
      if (!file.exists(file)) saveRDS(nva_harvest(inst_row), file)
      readRDS(file) |> mutate(institution_short = inst_row$institution_short, .before = 1)
    }) |>
    list_rbind()
}
