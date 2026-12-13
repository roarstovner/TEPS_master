# Helpers for data-raw/browser_data.R, which turns data/nva_masters.RDS into
# the files of the theses browser (app/DESIGN.md, "Data files").

# The programme the browser shows: "unknown" when the level is not known.
browser_programme <- function(programme) if_else(is.na(programme), "unknown", programme)

# The language the browser shows: nob, nno or eng; every other language, and a
# missing one, is "other".
browser_language <- function(language) if_else(language %in% c("nob", "nno", "eng"), language, "other")

# The keywords the browser shows: the authors' own words only. Drops subject
# codes from the Norwegian classification (VDP::…) and course codes such as
# LER-3903 or KH501, which some institutions put among the keywords.
browser_keywords <- function(keywords) {
  map_chr(keywords, function(k) {
    if (is.na(k)) return(NA_character_)
    words <- str_split_1(k, fixed("||"))
    words <- words[!str_detect(words, "::") &
                   !str_detect(words, "^[A-ZÆØÅ]{2,}-?[0-9]{3,}[A-Z0-9-]*$")]
    if (length(words) == 0) NA_character_ else str_c(words, collapse = "||")
  })
}

# Embargoed theses carry a notice in NVA instead of an abstract, such as
# "--- Sammendrag vil publiseres: 2030-05-15" or "--- Abstract and files will
# be published: 2027-05-15". Returns the date in the notice, else NA.
embargo_date <- function(text) {
  str_match(text, "^\\s*-*\\s*(?:Sammendrag|Abstract)[^:]{0,40}(?:publiseres|published):\\s*(\\d{4}-\\d{2}-\\d{2})")[, 2]
}

# The abstract the browser shows and searches: NA when empty or only an
# embargo notice, so a notice is neither searched nor placed on the map.
browser_abstract <- function(text) {
  if_else(has_text(text) & is.na(embargo_date(text)), text, NA_character_)
}

# TRUE when a text has any content (not NA, not empty, not only spaces).
has_text <- function(x) !is.na(x) & str_trim(x) != ""

# The signals a thesis was found by, as the plain Norwegian words of the
# browser. Order is the order of the signals in the classification.
browser_signals <- tibble::tribble(
  ~code,    ~label,
  "course", "Emnekode",
  "exam",   "Eksamen",
  "brage",  "Brage-samling",
  "tags",   "Emneord",
  "files",  "Filnavn"
)

# The programmes in the order of the browser's filter, with Norwegian labels.
browser_programmes <- tibble::tribble(
  ~code,         ~label,
  "MGLU 1-7",    "MGLU 1-7",
  "MGLU 5-10",   "MGLU 5-10",
  "Lektor 8-13", "Lektor 8-13",
  "unknown",     "Ukjent program"
)

# Full names of the institutions (data-raw/nva_institutions.csv has only the
# short display labels).
browser_institution_names <- c(
  hiof = "Høgskolen i Østfold", hivolda = "Høgskulen i Volda", hvl = "Høgskulen på Vestlandet",
  inn = "Universitetet i Innlandet", mf = "MF vitenskapelig høyskole",
  nih = "Norges idrettshøgskole", nla = "NLA Høgskolen", nmbu = "Norges miljø- og biovitenskapelige universitet",
  nmh = "Norges musikkhøgskole", nord = "Nord universitet", ntnu = "Norges teknisk-naturvitenskapelige universitet",
  oslomet = "OsloMet – storbyuniversitetet", samas = "Sámi allaskuvla", steiner = "Rudolf Steinerhøyskolen",
  uia = "Universitetet i Agder", uib = "Universitetet i Bergen", uio = "Universitetet i Oslo",
  uis = "Universitetet i Stavanger", uit = "UiT Norges arktiske universitet",
  usn = "Universitetet i Sørøst-Norge"
)

# The columns of theses.parquet from the finished table. Integers are int32
# (R integers), all text UTF-8. Sorted by id so that a rerun gives the same file.
browser_theses <- function(x) {
  x |>
    transmute(
      id, institution, year,
      programme = browser_programme(programme),
      title, title_alt,
      language = browser_language(language),
      authors, n_authors, supervisors, department,
      keywords = browser_keywords(keywords),
      url, handle, course,
      signals = evidence,
      has_abstract = !is.na(browser_abstract(abstract)),
      embargo = coalesce(embargo_date(abstract), embargo_date(abstract_alt))
    ) |>
    arrange(id)
}

# The columns of texts.parquet: the abstracts, loaded in the background.
browser_texts <- function(x) {
  x |>
    transmute(id, abstract = browser_abstract(abstract), abstract_alt = browser_abstract(abstract_alt)) |>
    arrange(id)
}

# The first 7 hex characters of an md5 of the files together: it changes
# when the data change.
data_hash <- function(files) {
  together <- tempfile()
  on.exit(unlink(together))
  writeBin(unlist(lapply(files, \(f) readBin(f, "raw", file.size(f)))), together)
  substr(unname(tools::md5sum(together)), 1, 7)
}
