# Quality checks written to data/nva_coverage.csv: theses found against DBH
# graduates, and how many Brage theses are found without the Brage signal.
# methods.qmd, "Coverage".

# Theses and authors in nva_masters per institution and year, against the
# graduates of the five-year programmes in DBH table 104. coverage is below 1
# when not every thesis is published, and can exceed 1 when a thesis is
# published the year after the degree (or a non-five-year thesis is included).
nva_coverage <- function(nva_masters, dbh104, institutions, years) {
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

# Is the level right? Authors of the theses at MGLU 1-7 and 5-10 per institution
# and year, against the graduates of the two programmes (DBH table 104).
# suspicious: the theses are split so differently from the graduates that chance
# is an unlikely reason (binomial test, p < 0.001). Often a thesis course both
# levels use, which DBH has under one of them (data-raw/nva_shared_courses.csv).
nva_level_check <- function(nva_masters, dbh104, institutions, years) {
  one_to_seven <- \(programme, n) sum(n[programme %in% "MGLU 1-7"])
  five_to_ten <- \(programme, n) sum(n[programme %in% "MGLU 5-10"])
  institution_of_code <- institutions |>
    tidyr::separate_longer_delim(dbh_codes, ";") |>
    distinct(Institusjonskode = dbh_codes, institution = institution_short)

  graduates <- dbh104 |>
    inner_join(institution_of_code, by = "Institusjonskode") |>
    mutate(programme = programme_of_studium[Studiumkode], year = Årstall) |>
    summarise(
      graduates_1_7 = one_to_seven(programme, `Antall totalt`), graduates_5_10 = five_to_ten(programme, `Antall totalt`),
      .by = c(institution, year)
    )
  nva_masters |>
    filter(year %in% years) |>
    mutate(n = coalesce(n_authors, 1L)) |>
    summarise(theses_1_7 = one_to_seven(programme, n), theses_5_10 = five_to_ten(programme, n), .by = c(institution, year)) |>
    filter(theses_1_7 + theses_5_10 > 0) |>
    inner_join(filter(graduates, graduates_1_7 > 0, graduates_5_10 > 0), by = c("institution", "year")) |>
    mutate(suspicious = pmap_lgl(
      list(theses_1_7, theses_5_10, graduates_1_7 / (graduates_1_7 + graduates_5_10)),
      \(a, b, share) binom.test(a, a + b, share)$p.value < 0.001
    )) |>
    arrange(institution, year)
}

# Theses to look at by hand: those identified by their exam alone, where less than
# 90 % of what we know about the exam is teacher education. signal_exam() accepts
# such an exam (down to 80 %) if a thesis in it has a teacher-education code. The
# limit was set from 13 exams (methods.qmd, 2026-12-26), so a new exam near it can
# be a mixed one. classified is classify_nva()'s table. The newest year comes first.
nva_exam_check <- function(classified, from_year = 2022) {
  classified |>
    filter(year >= from_year, evidence %in% "exam", exam_share < 0.9) |>
    transmute(
      institution = institution_short, year, exam = flow, share = round(exam_share, 2),
      programme, title = str_squish(title), url = paste0("https://nva.sikt.no/registration/", nva_id)
    ) |>
    arrange(desc(year), institution, exam, title)
}
