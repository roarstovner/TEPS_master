# The programmes the dataset covers, and the words the code uses for them.
#
# Every signal (R/signals.R) answers with one value per record:
#   - a programme label, such as "MGLU 1-7";
#   - several labels joined with "|", such as "MGLU 1-7|MGLU 5-10";
#   - "unknown": teacher education, but the programme is not known;
#   - NA: no evidence.
# The DBH lookup (R/dbh_codes.R) can also answer "other": a code DBH knows,
# but of a programme that is not five-year teacher education.

# DBH studiumkode -> programme label
programme_of_studium <- c(
  "IMALU1-7" = "MGLU 1-7",
  "IMALU5-10" = "MGLU 5-10",
  "INTMASTER" = "Lektor 8-13",
  "LUPE" = "LUPE"
)

programme_labels <- unname(programme_of_studium)

# Teacher education whose programme is not known (a Brage collection without
# level, nla's course code "GLU", the word "GLU" in a file name).
unknown_programme <- "unknown"

# A code of a programme that is not five-year teacher education.
other_programme <- "other"

# Join the answers of several sources into one ("A|B" in, "A|B" out), "" if
# there are none. "unknown" is dropped when a programme is known.
combine_programmes <- function(x) {
  x <- unique(unlist(strsplit(x[!is.na(x) & x != ""], "|", fixed = TRUE)))
  if (length(x) > 1) x <- setdiff(x, unknown_programme)
  paste(sort(x), collapse = "|")
}
