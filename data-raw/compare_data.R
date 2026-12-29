# What changed in the dataset? Compares data/nva_masters.RDS with the version last
# committed in git: the theses that are new, those that are gone, and those with
# another programme. Run it after the pipeline, before committing (README, "Yearly
# update"). It changes nothing.

library(dplyr)
library(stringr)

old_file <- tempfile(fileext = ".RDS")
system2("git", c("show", "HEAD:data/nva_masters.RDS"), stdout = old_file)
old <- readRDS(old_file)
new <- readRDS("data/nva_masters.RDS")

# One line per thesis, grouped by institution and year
show <- function(theses) {
  if (nrow(theses) == 0) return(cat("  none\n"))
  theses <- arrange(theses, institution, year)
  cat(paste0(
    "  ", theses$institution, " ", theses$year, " [", coalesce(theses$programme, "level unknown"), ", from ", theses$evidence, "] ",
    str_trunc(str_squish(theses$title), 90), "\n    ", theses$url, "\n"
  ), sep = "")
}

cat("Theses:", nrow(old), "->", nrow(new), "\n")
cat("\nNew:\n")
show(anti_join(new, old, by = "id"))
cat("\nGone (a group thesis can get the id of another of its records; look for the title under New):\n")
show(anti_join(old, new, by = "id"))
cat("\nAnother programme than before (the new one is shown):\n")
before <- old$programme[match(new$id, old$id)]
show(filter(new, id %in% old$id, coalesce(programme, "") != coalesce(before, "")))
