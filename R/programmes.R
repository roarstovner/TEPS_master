# The programmes the dataset covers, and how evidence for them is written.
#
# Every signal (R/signals.R) answers with one value per record: one of the
# programme labels below, several joined with "|" ("MGLU 1-7|MGLU 5-10"),
# "GLU" (teacher education, level unknown), or NA (no evidence).

# DBH studiumkode -> teacher-education label
teacher_ed_studium <- c(
  "IMALU1-7" = "MGLU 1-7",
  "IMALU5-10" = "MGLU 5-10",
  "INTMASTER" = "Lektor 8-13",
  "LUPE" = "LUPE"
)

teacher_ed_levels <- unname(teacher_ed_studium)

# Teacher education whose level is not known (a Brage collection without
# level, nla's "GLU", the word "GLU" in a file name).
glu_unknown <- "GLU"

# Join the labels of several types ("A|B" in, "A|B" out), "" if there are
# none. "GLU" is dropped when a concrete level is present.
collapse_types <- function(x) {
  x <- unique(unlist(strsplit(x[!is.na(x) & x != ""], "|", fixed = TRUE)))
  if (length(x) > 1) x <- setdiff(x, glu_unknown)
  paste(sort(x), collapse = "|")
}
