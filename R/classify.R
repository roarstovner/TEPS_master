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


# Run all signals and combine them. Adds the columns glu_course, glu_brage,
# glu_files, glu_tags, glu_exam, teacher_ed (any signal), programme (one
# concrete level, NA = teacher ed with unknown level) and evidence (the
# signals that hit, joined with "+"). nva comes from nva_prepare().
classify_nva <- function(nva, keys, aliases, brage) {
  course <- glu_course(nva, keys, aliases)
  course_other <- course %in% "" # a known code of another programme
  nva$glu_course <- na_if(course, "")
  nva$glu_brage <- glu_brage(nva, brage)
  nva$glu_files <- glu_files(nva, keys)
  nva$glu_tags <- glu_tags(nva, keys)
  direct <- coalesce(nva$glu_course, nva$glu_brage, nva$glu_files, nva$glu_tags)
  nva$glu_exam <- glu_exam(nva, direct, course_other)

  # The order is the priority of the signals for the level. A code in the
  # record beats the Brage collection, which can mix levels (UiT's 10037/8170
  # holds 1-7 theses with LER-3908).
  signals <- nva[c("glu_course", "glu_files", "glu_tags", "glu_brage", "glu_exam")]
  names(signals) <- sub("glu_", "", names(signals))
  as_level <- function(x) if_else(x %in% teacher_ed_levels, x, NA_character_) # "A|B" and "GLU" are not
  nva$programme <- reduce(map(signals, as_level), coalesce)
  hit <- map(signals, \(x) !is.na(x))
  nva$teacher_ed <- reduce(hit, `|`)
  nva$evidence <- pmap_chr(hit, \(...) paste(names(which(c(...))), collapse = "+")) |> na_if("")
  nva
}
