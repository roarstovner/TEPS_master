# CLAUDE.md

Rules for changing this project, for people and AI assistants alike.
`README.md` describes how the code is organised; `methods.qmd` describes
the method and logs the decisions behind the data.

- **Write for a researcher, not a programmer.** Plain R with the
  tidyverse, one file per pipeline step in `R/`, short functions with a
  comment saying what they do and why. No R package, `targets` or CI: the
  project is small and run a few times a year.
- **Use the project's words** (README, "Words"): programme, signal,
  `"unknown"`, `"other"`, key. Do not use "GLU" as a code word.
- **A refactor must not change the data.** Rerun
  `Rscript data-raw/nva_masters.R` (about a minute from cache) and check
  that `git status data/` shows no change.
- **A change to a rule:** change or add an example in `tests/testthat/`,
  run the tests, rerun the pipeline, give the numbers before and after
  (per institution and year, from `data/nva_coverage.csv`), and record the
  decision in the decision log of `methods.qmd` (newest last). Update the
  numbers that `methods.qmd` quotes.
- **Run the tests:** `Rscript -e 'testthat::test_dir("tests/testthat")'`.
- **Raw data stay out of git:** the NVA harvests (`data/nva/`) and DBH
  extracts (`data/dbh/`) are archived with the published dataset instead.
- **The browser is the one non-R part.** `app/browser/` is a static Svelte +
  Vite app; its rules are in `app/browser/README.md`. After a change there run
  `npm test` and `npm run smoke` (in `app/browser`). Its data come from
  `data-raw/browser_data.R` and `npm run embed`. `npm run deploy` publishes
  the site on the public repository, so only the owner runs it.
