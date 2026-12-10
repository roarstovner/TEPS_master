# Quality checks written to data/nva_coverage.csv: theses found against DBH
# graduates, and how many Brage theses are found without the Brage signal.
# methods.qmd, "Coverage".

# Theses and authors in nva_masters per institution and year, against the
# graduates of the five-year programmes in DBH table 104. coverage is below 1
# when not every thesis is published, and can exceed 1 when a thesis is
# published the year after the degree (or a non-five-year thesis is included).
nva_coverage <- function(nva_masters, dbh104, institutions, years = 2022:2026) {
  institution_of_code <- institutions |>
    tidyr::separate_longer_delim(dbh_codes, ";") |>
    distinct(Institusjonskode = dbh_codes, institution = institution_short)

  graduates <- dbh104 |>
    filter(Studiumkode %in% names(programme_of_studium), Årstall %in% years) |>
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
# is classify_nva() run with an empty Brage table, before deduplication;
# brage is data/brage_programmes.csv. Per institution and year (of the Brage
# thesis): brage = theses in it, in_nva = with a handle in NVA, found = of those,
# classified as teacher education, same_level = of those, with the same level
# (a Brage thesis without level fits any level).
nva_brage_agreement <- function(nva_no_brage, brage, years = 2022:2024) {
  in_nva <- tibble::tibble(
    handle_id = str_extract_all(nva_no_brage$handle, "\\d+/\\d+"),
    teacher_ed = nva_no_brage$teacher_ed,
    programme = nva_no_brage$programme
  ) |>
    tidyr::unnest_longer(handle_id) |>
    distinct(handle_id, .keep_all = TRUE)

  brage |>
    filter(year %in% years) |>
    transmute(institution, year, handle_id = handle, level = coalesce(programme, unknown_programme)) |>
    left_join(in_nva, by = "handle_id", na_matches = "never") |>
    summarise(
      brage = n(),
      in_nva = sum(!is.na(teacher_ed)),
      found = sum(teacher_ed, na.rm = TRUE),
      same_level = sum(teacher_ed & (level == unknown_programme | coalesce(level == programme, FALSE)), na.rm = TRUE),
      .by = c(institution, year)
    ) |>
    mutate(share_found = round(found / in_nva, 2), share_same_level = round(same_level / in_nva, 2)) |>
    arrange(institution, year)
}
