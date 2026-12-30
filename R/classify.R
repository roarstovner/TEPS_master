# Prepare the harvested records, run the signals (R/signals.R) and combine
# their answers into teacher_ed, programme and evidence. methods.qmd,
# "Identifying the theses in NVA".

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


# Run all signals and combine them. Adds the columns course_other (a
# known code of another programme), signal_course, signal_brage,
# signal_files, signal_tags, signal_description, signal_frontpage, signal_exam, exam_share, teacher_ed (any
# signal), programme (one programme label; NA = teacher education, programme
# unknown) and evidence (the signals that hit, joined with "+"). nva comes from
# nva_prepare(). A front page that names a two-year master ("other") outweighs
# every other signal: the thesis is not teacher education. So does an exam where
# the front pages name only two-year masters, see two_year_exam().
# held_back: NVA ids for which the exam does not count, because nobody has looked at
# them yet (data-raw/nva_exam_held_back.csv).
classify_nva <- function(nva, keys, aliases, brage, frontpages, held_back = character()) {
  course <- signal_course(nva, keys, aliases)
  course_other <- course %in% other_programme # a known code of another programme
  nva$course_other <- course_other
  nva$signal_course <- na_if(course, other_programme)
  nva$signal_brage <- signal_brage(nva, brage)
  nva$signal_files <- signal_files(nva, keys)
  nva$signal_tags <- signal_tags(nva, keys)
  nva$signal_description <- signal_description(nva)
  frontpage <- signal_frontpage(nva, frontpages)
  nva$signal_frontpage <- na_if(frontpage, other_programme)
  frontpage_other <- frontpage %in% other_programme # names a two-year master
  five_year <- !is.na(coalesce(nva$signal_course, nva$signal_files, nva$signal_tags, nva$signal_description, nva$signal_frontpage))
  two_year <- frontpage_other | two_year_exam(nva, frontpage_other, five_year)
  direct <- coalesce(nva$signal_course, nva$signal_brage, nva$signal_files, nva$signal_tags, nva$signal_description, nva$signal_frontpage)
  direct[two_year] <- NA
  not_named <- nva$nva_id %in% frontpages$nva_id[is.na(frontpages$programme)] # front page read, no teacher education
  nva$signal_exam <- signal_exam(nva, direct, course_other | two_year, not_named, coded = !is.na(nva$signal_course))
  nva$signal_exam[nva$nva_id %in% held_back] <- NA
  nva$exam_share <- exam_share(nva, direct, course_other | two_year, not_named) # for nva_exam_check()

  # The order is the priority of the signals for the programme. A code in the
  # record beats the Brage collection, which can mix levels (UiT's 10037/8170
  # holds 1-7 theses with LER-3908).
  signals <- nva[c("signal_course", "signal_files", "signal_tags", "signal_description", "signal_brage", "signal_frontpage", "signal_exam")]
  names(signals) <- sub("signal_", "", names(signals))
  one_programme <- function(x) if_else(x %in% programme_labels, x, NA_character_) # not "A|B" or "unknown"
  signals[two_year, ] <- NA
  nva$programme <- reduce(map(signals, one_programme), coalesce)
  hit <- map(signals, \(x) !is.na(x))
  nva$teacher_ed <- reduce(hit, `|`)
  nva$evidence <- pmap_chr(hit, \(...) paste(names(which(c(...))), collapse = "+")) |> na_if("")
  nva
}
