# Merge the records of a group thesis (one NVA record per student) into one.
# methods.qmd, "Group theses".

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

# Several "A||B" strings as one string with every value once; NA if there
# are none. Used for supervisors, units and keywords of a group thesis.
union_values <- function(x) {
  values <- unlist(strsplit(x[!is.na(x)], "||", fixed = TRUE))
  values <- unique(values[values != ""])
  if (length(values)) paste(values, collapse = "||") else NA_character_
}

# The student-thesis integration makes one NVA record per student for a group
# thesis, all with the same title. Merge records with the same institution,
# year and normalised title into one: all authors, n_authors recomputed, and
# supervisors (contributors), units and keywords joined without repeats, the
# other fields from the first record (teacher-ed records first, then those with a
# known programme, so that a copy cannot take the level away, then the oldest).
# Placeholder titles never merge.
nva_deduplicate <- function(nva) {
  nva <- nva |>
    mutate(
      title_key = normalise_title(title),
      group = if_else(
        is_placeholder_title(title_key), nva_id,
        paste(institution_short, year, title_key)
      )
    ) |>
    arrange(!teacher_ed, !programme %in% programme_labels, created)

  authors <- nva |>
    filter(!is.na(authors)) |>
    summarise(authors = union_authors(authors), .by = group)

  # Contributors, creator affiliations and tags of all records of the group.
  joined <- nva |>
    summarise(across(any_of(c("contributors", "creator_affiliations", "tags")), union_values), .by = group)

  nva |>
    distinct(group, .keep_all = TRUE) |>
    select(-authors, -any_of(names(joined)[-1])) |>
    left_join(joined, by = "group") |>
    left_join(authors, by = "group") |>
    mutate(n_authors = if_else(is.na(authors), NA_integer_, str_count(authors, fixed("||")) + 1L)) |>
    select(-title_key, -group)
}
